#pragma once

#include <array>
#include <atomic>
#include <cstdint>
#include <cstring>
#include <functional>
#include <memory>
#include <mutex>
#include <string>
#include <string_view>
#include <thread>
#include <vector>
#include <deque>

namespace boost { namespace asio { class io_context; } }
struct us_socket_t;

// Async WebSocket client backed by µSockets (uNetworking/uSockets).
class WsClientAsync : public std::enable_shared_from_this<WsClientAsync>
{
public:
    using MessageCb = std::function<void(std::string_view)>;
    using MessageCbEx = std::function<void(std::string_view, uint8_t opcode)>;
    using ErrorCb = std::function<void(std::string_view)>;
    using SendCb = std::function<void(bool success)>;
    using AppPingCb = std::function<std::string()>;
    using ConnectCb = std::function<void()>;
    using RotateCb = std::function<void()>;
    using HeartbeatCb = std::function<void(uint64_t now_ns)>;

    WsClientAsync(boost::asio::io_context& ioc,
                  const std::string& url,
                  MessageCb on_msg,
                  ErrorCb on_err);
    ~WsClientAsync();

    void start();
    void stop();

    void set_write_payload(const std::string& msg) {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        write_payloads_.clear();
        write_payloads_.push_back(msg);
    }
    void add_write_payload(const std::string& msg) {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        write_payloads_.push_back(msg);
    }

    void set_ping_interval(int seconds) { ping_interval_sec_ = seconds; }
    void set_sub_delay_ms(int ms) { sub_delay_ms_ = ms < 0 ? 0 : ms; }
    void set_max_retries(int n) { max_retries_ = n; }
    void set_backoff_bounds_ms(int min_ms, int max_ms) {
        backoff_min_ms_ = min_ms;
        backoff_max_ms_ = max_ms;
    }
    void set_max_message_bytes(size_t bytes) { max_message_bytes_ = bytes; }
    void set_compression_enabled(bool enabled) { compression_enabled_ = enabled; }
    void set_max_write_queue_bytes(size_t bytes) { max_write_queue_bytes_ = bytes; }
    void set_venue_id(int id) { venue_id_ = id; }
    int venue_id() const { return venue_id_; }
    void set_on_connect(ConnectCb cb) { on_connect_cb_ = std::move(cb); }
    void set_message_callback(MessageCbEx cb) { on_msg_ex_ = std::move(cb); }
    void set_on_rotate(RotateCb cb) { on_rotate_cb_ = std::move(cb); }
    void set_rotation_interval_ms(int64_t ms) { rotation_interval_ms_ = ms < 0 ? 0 : ms; }
    void set_on_heartbeat(HeartbeatCb cb) { on_heartbeat_cb_ = std::move(cb); }
    void set_heartbeat_interval_ms(int ms) { heartbeat_interval_ms_ = ms < 0 ? 0 : ms; }

    void set_handshake_headers(const std::vector<std::string>& headers) {
        std::lock_guard<std::mutex> lock(handshake_mutex_);
        handshake_headers_ = headers;
    }
    void add_handshake_header(const std::string& header) {
        if (header.empty()) return;
        std::lock_guard<std::mutex> lock(handshake_mutex_);
        handshake_headers_.push_back(header);
    }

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

    uint64_t last_pong_rtt_ms() const {
        return last_pong_rtt_ms_.load(std::memory_order_relaxed);
    }
    uint64_t last_rx_ns() const {
        return last_rx_ns_.load(std::memory_order_relaxed);
    }
    bool is_running() const {
        return running_.load(std::memory_order_relaxed);
    }

    bool send(std::string msg);
    void send_async(std::string msg, SendCb on_done = nullptr);
    bool send_view(std::string_view msg, SendCb on_done = nullptr);
    bool send_text(const char* data, size_t len, SendCb on_done = nullptr);
    bool send_binary(std::string msg);
    void send_binary_async(std::string msg, SendCb on_done = nullptr);
    bool send_binary_view(std::string_view msg, SendCb on_done = nullptr);
    bool send_binary(const char* data, size_t len, SendCb on_done = nullptr);

private:
    static constexpr size_t kInlinePayloadBytes = 512;

    struct WriteReq {
        std::array<char, kInlinePayloadBytes> inline_buf{};
        std::string heap;
        size_t len{0};
        SendCb cb;
        uint8_t opcode{0x1};
        bool heap_used{false};

        std::string_view payload() const {
            if (heap_used) return std::string_view(heap.data(), heap.size());
            return std::string_view(inline_buf.data(), len);
        }

        size_t size() const {
            return heap_used ? heap.size() : len;
        }

        void set_payload(std::string&& msg) {
            heap = std::move(msg);
            heap_used = true;
            len = heap.size();
        }

        void set_payload(std::string_view msg) {
            set_payload(msg.data(), msg.size());
        }

        void set_payload(const char* data, size_t size) {
            if (size <= inline_buf.size()) {
                if (size > 0) {
                    std::memcpy(inline_buf.data(), data, size);
                }
                len = size;
                heap_used = false;
                heap.clear();
                return;
            }
            heap.assign(data, size);
            heap_used = true;
            len = heap.size();
        }
    };

    void run_loop();
    void schedule_connect();
    void connect_now();
    void handle_connected();
    void handle_closed();
    void handle_error(const std::string& context, int code);
    void schedule_reconnect();
    void start_ping_timer();
    void start_rotation_timer();
    void start_heartbeat_timer();
    void send_ping();
    void send_app_ping();
    void send_subscriptions();
    void send_next_subscription();
    void enqueue_send(std::string msg, SendCb cb, uint8_t opcode);
    void enqueue_send_data(const char* data, size_t len, SendCb cb, uint8_t opcode);
    void flush_send_queue();
    bool write_frame(const char* data, size_t len, uint8_t opcode, bool compress);
    bool write_handshake();
    void on_writable();
    void on_data(const char* data, size_t len);
    void parse_frames();
    void dispatch_message(std::string_view msg, uint8_t opcode, uint64_t rx_tsc);
    bool parse_handshake(size_t* consumed);
    bool parse_http_response(const char* data, size_t len, size_t* header_len);
    void reset_parser_state();
    bool inflate_message(const char* data, size_t len, std::string_view& out);
    bool deflate_message(const char* data, size_t len, std::string_view& out);

    static us_socket_t* on_open_plain(us_socket_t* s, int is_client, char* ip, int ip_length);
    static us_socket_t* on_open_ssl(us_socket_t* s, int is_client, char* ip, int ip_length);
    static us_socket_t* on_data_plain(us_socket_t* s, char* data, int length);
    static us_socket_t* on_data_ssl(us_socket_t* s, char* data, int length);
    static us_socket_t* on_writable_plain(us_socket_t* s);
    static us_socket_t* on_writable_ssl(us_socket_t* s);
    static us_socket_t* on_close_plain(us_socket_t* s, int code, void* reason);
    static us_socket_t* on_close_ssl(us_socket_t* s, int code, void* reason);
    static us_socket_t* on_connect_error_plain(us_socket_t* s, int code);
    static us_socket_t* on_connect_error_ssl(us_socket_t* s, int code);

    boost::asio::io_context& ioc_;
    std::thread loop_thread_;

    std::atomic<bool> running_{false};
    std::atomic<uint64_t> last_pong_rtt_ms_{0};
    std::atomic<uint64_t> last_ping_ms_{0};

    std::mutex payload_mutex_;
    std::vector<std::string> write_payloads_;
    std::string app_ping_payload_;
    AppPingCb app_ping_cb_;
    std::vector<std::string> pending_subs_;
    size_t sub_send_idx_{0};

    std::mutex write_mutex_;
    std::deque<WriteReq> write_queue_;
    WriteReq in_flight_;
    size_t in_flight_offset_{0};
    bool write_in_flight_{false};

    std::mutex handshake_mutex_;
    std::vector<std::string> handshake_headers_;

    std::string url_;
    std::string host_;
    std::string port_;
    std::string target_;
    bool use_ssl_{false};
    int venue_id_{-1};

    int ping_interval_sec_{0};
    int sub_delay_ms_{0};
    int max_retries_{0};
    int backoff_min_ms_{0};
    int backoff_max_ms_{0};
    size_t max_message_bytes_{0};
    bool compression_enabled_{false};
    size_t max_write_queue_bytes_{0};
    size_t queued_bytes_{0};
    int retry_count_{0};

    int64_t rotation_interval_ms_{0};
    std::atomic<uint64_t> last_rx_ns_{0};

    // uSockets state (opaque pointers stored as void*)
    void* loop_{nullptr};
    void* context_{nullptr};
    void* socket_{nullptr};
    void* ping_timer_{nullptr};
    void* reconnect_timer_{nullptr};
    void* sub_delay_timer_{nullptr};
    void* rotation_timer_{nullptr};
    void* heartbeat_timer_{nullptr};

    bool connected_{false};
    bool handshake_done_{false};
    bool handshake_debug_logged_{false};

    std::string sec_ws_key_;
    std::string expected_accept_;
    bool permessage_deflate_{false};
    bool server_no_context_{true};
    bool client_no_context_{true};

    std::vector<char> rx_buf_;
    size_t rx_read_{0};
    size_t rx_write_{0};
    std::vector<char> frag_buf_;
    bool frag_active_{false};
    bool frag_compressed_{false};
    uint8_t frag_opcode_{0};
    uint64_t rx_chunk_tsc_{0};
    uint64_t pending_frame_rx_tsc_{0};
    bool pending_frame_rx_valid_{false};
    uint64_t frag_rx_tsc_{0};
    std::string handshake_buf_;
    std::string handshake_out_;
    size_t handshake_out_offset_{0};
    bool handshake_out_pending_{false};

    std::vector<char> tx_buf_;
    std::vector<char> compress_buf_;

    // zlib state stored as raw pointer to avoid including zlib in header
    void* inflate_state_{nullptr};
    void* deflate_state_{nullptr};

    ConnectCb on_connect_cb_;
    RotateCb on_rotate_cb_;
    HeartbeatCb on_heartbeat_cb_;
    MessageCb on_msg_;
    MessageCbEx on_msg_ex_;
    ErrorCb on_err_;

    int heartbeat_interval_ms_{1000};
};
