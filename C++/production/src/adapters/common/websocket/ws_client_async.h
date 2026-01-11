#pragma once
#include <array>
#include <atomic>
#include <cstdint>
#include <functional>
#include <memory>
#include <mutex>
#include <string>
#include <string_view>
#include <vector>
#include <deque>
#include <boost/beast/core.hpp>
#include <boost/beast/websocket.hpp>
#include <boost/beast/ssl.hpp>
#include <boost/asio/connect.hpp>
#include <boost/asio/ip/tcp.hpp>
#include <boost/asio/strand.hpp>
#include <boost/asio/steady_timer.hpp>
#include "ws_constants.h"
#include "core/config/params.h"

// Async WebSocket client with optimizations:
// 1. Non-blocking async I/O (no 5s timeout blocking)
// 2. Zero-copy message callback using string_view
// 3. Separate ping timer (doesn't block read loop)
// 4. Strand for thread safety
class WsClientAsync : public std::enable_shared_from_this<WsClientAsync>
{
public:
    // Zero-copy callback - receives string_view into internal buffer
    // IMPORTANT: string_view is only valid during callback!
    using MessageCb = std::function<void(std::string_view)>;
    using ErrorCb = std::function<void(std::string_view)>;

    WsClientAsync(boost::asio::io_context& ioc,
                  const std::string& url,
                  MessageCb on_msg,
                  ErrorCb on_err);
    ~WsClientAsync();

    // Start async connection (non-blocking)
    void start();
    // Stop and close connection
    void stop();

    // Set subscription messages (sent on connect and every reconnect)
    // Thread-safe: protected by payload_mutex_
    void set_write_payload(const std::string& msg) {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        write_payloads_.clear();
        write_payloads_.push_back(msg);
    }
    void add_write_payload(const std::string& msg) {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        write_payloads_.push_back(msg);
    }

    // Enable auto ping with given interval (seconds). 0 disables.
    void set_ping_interval(int seconds) { ping_interval_sec_ = seconds; }

    // Delay between SUBSCRIBE messages (ms). 0 disables delay.
    void set_sub_delay_ms(int ms) { sub_delay_ms_ = ms < 0 ? 0 : ms; }

    // Optional app-level ping message (sent on same interval as WS ping)
    using AppPingCb = std::function<std::string()>;
    void set_app_ping_payload(const std::string& msg) {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        app_ping_payload_ = msg;
        app_ping_cb_ = nullptr;
    }
    void set_app_ping_builder(AppPingCb cb) {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        app_ping_cb_ = std::move(cb);
        app_ping_payload_.clear();
    }

    // Limit retries; 0 => infinite
    void set_max_retries(int n) { max_retries_ = n; }

    void set_backoff_bounds_ms(int min_ms, int max_ms) {
        backoff_min_ms_ = min_ms;
        backoff_max_ms_ = max_ms;
    }

    // Optional: drop messages larger than this many bytes (0 = unlimited)
    void set_max_message_bytes(size_t bytes) { max_message_bytes_ = bytes; }

    // Enable permessage-deflate compression (reduces bandwidth ~70%, adds CPU cost)
    // Default: disabled for HFT (CPU latency > bandwidth savings on fast connections)
    // Recommended for: Coinbase, OKX (per their documentation)
    void set_compression_enabled(bool enabled) { compression_enabled_ = enabled; }

    // Optional: set venue id for diagnostics
    void set_venue_id(int id) { venue_id_ = id; }
    int venue_id() const { return venue_id_; }

    // Optional: callback when connection (including handshake) is established
    using ConnectCb = std::function<void()>;
    void set_on_connect(ConnectCb cb) { on_connect_cb_ = std::move(cb); }

    // Last observed pong RTT (ms). 0 if none yet.
    uint64_t last_pong_rtt_ms() const {
        return last_pong_rtt_ms_.load(std::memory_order_relaxed);
    }

    // Check if running
    bool is_running() const {
        return running_.load(std::memory_order_relaxed);
    }

    // Send a message on the WebSocket (thread-safe, async)
    // Returns true if message was queued for sending
    // Takes by value to enable move semantics from rvalue callers
    bool send(std::string msg);

    // Send with callback when complete
    using SendCb = std::function<void(bool success)>;
    void send_async(std::string msg, SendCb on_done = nullptr);

    // Send string_view using pooled buffer (avoids std::string allocation)
    // Falls back to std::string path if too large or pool exhausted.
    bool send_view(std::string_view msg, SendCb on_done = nullptr);

private:
    using WriteCb = std::function<void(boost::beast::error_code)>;
    struct WriteReq {
        WriteCb cb;
        std::string msg;
        uint16_t pool_slot{0};
        uint16_t pool_len{0};
        bool from_pool{false};
    };

    void do_send(const std::string& msg, SendCb on_done);
    void enqueue_write_pool(uint16_t slot, uint16_t len, WriteCb cb);
    void clear_write_queue();
    int acquire_pool_slot() noexcept;
    void release_pool_slot(uint16_t slot) noexcept;
    void do_resolve();
    void on_resolve(boost::beast::error_code ec,
                    boost::asio::ip::tcp::resolver::results_type results);
    void do_connect(boost::asio::ip::tcp::resolver::results_type results);
    void on_connect(boost::beast::error_code ec,
                    boost::asio::ip::tcp::resolver::results_type::endpoint_type ep);
    void do_ssl_handshake();
    void on_ssl_handshake(boost::beast::error_code ec);
    void do_ws_handshake();
    void on_ws_handshake(boost::beast::error_code ec);
    void send_subscriptions();
    void send_next_subscription();
    void on_subscription_sent(boost::beast::error_code ec);
    void on_sub_delay(boost::beast::error_code ec);
    void do_read();
    void on_read(boost::beast::error_code ec, std::size_t bytes_transferred);
    void start_ping_timer();
    void on_ping_timer(boost::beast::error_code ec);
    void do_close();
    void handle_error(const std::string& context, boost::beast::error_code ec);
    void schedule_reconnect();
    void enqueue_write(const std::string& msg, WriteCb cb);
    void start_next_write();
    void on_write_complete(boost::beast::error_code ec);

    boost::asio::io_context& ioc_;
    boost::asio::strand<boost::asio::io_context::executor_type> strand_;
    boost::asio::ip::tcp::resolver resolver_;
    boost::asio::ssl::context ssl_ctx_;
    boost::asio::steady_timer ping_timer_;
    boost::asio::steady_timer reconnect_timer_;
    boost::asio::steady_timer sub_delay_timer_;  // Delay between SUBSCRIBE messages (rate limit compliance)

    // WebSocket stream (SSL or plain) - use variant or two pointers
    std::unique_ptr<boost::beast::websocket::stream<
        boost::beast::ssl_stream<boost::beast::tcp_stream>>> ws_ssl_;
    std::unique_ptr<boost::beast::websocket::stream<
        boost::beast::tcp_stream>> ws_plain_;

    boost::beast::flat_buffer buffer_;

    std::string url_;
    std::string host_;
    std::string port_;
    std::string target_;
    bool use_ssl_{false};
    int venue_id_{-1};

    MessageCb on_msg_;
    ErrorCb on_err_;
    ConnectCb on_connect_cb_;  // Called when connection + handshake complete
    mutable std::mutex payload_mutex_;  // Protects write_payloads_
    std::vector<std::string> write_payloads_;
    std::string app_ping_payload_;
    AppPingCb app_ping_cb_;
    std::vector<std::string> pending_subs_;  // Copy of payloads for async sending
    size_t sub_send_idx_{0};                 // Current subscription being sent
    std::deque<WriteReq> write_queue_;
    bool write_in_flight_{false};
    bool in_flight_from_pool_{false};
    uint16_t in_flight_pool_slot_{0};

    std::atomic<bool> running_{false};
    int ping_interval_sec_{0};
    int max_retries_{0};
    int backoff_min_ms_{ws::INITIAL_BACKOFF_MS};
    int backoff_max_ms_{ws::MAX_BACKOFF_MS};
    size_t max_message_bytes_{0};
    int sub_delay_ms_{params::network::SUB_DELAY_MS};  // Delay between SUBSCRIBE messages
    int retry_count_{0};
    bool compression_enabled_{false};  // permessage-deflate (disabled by default for HFT)

    std::atomic<uint64_t> last_ping_ms_{0};
    std::atomic<uint64_t> last_pong_rtt_ms_{0};

    // Per-connection read counter for diagnostics
    std::atomic<uint64_t> read_count_{0};

    static constexpr size_t kSendPoolSlots = params::buffers::WS_SEND_POOL_SLOTS;
    static constexpr size_t kSendPoolBufSize = params::buffers::WS_OUTPUT_BUFFER_SIZE;
    static_assert(kSendPoolSlots > 0 && kSendPoolSlots <= 64, "send pool slots must be 1..64");

    struct alignas(params::tuning::CACHE_LINE) SendPoolSlot {
        char data[kSendPoolBufSize];
    };

    std::array<SendPoolSlot, kSendPoolSlots> send_pool_{};
    std::atomic<uint64_t> send_pool_free_mask_{0};
};
