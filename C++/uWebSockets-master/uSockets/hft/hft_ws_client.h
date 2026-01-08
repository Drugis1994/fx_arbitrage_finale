#pragma once

#include <atomic>
#include <cstdint>
#include <cstdio>
#include <deque>
#include <functional>
#include <memory>
#include <mutex>
#include <string>
#include <string_view>
#include <vector>

#include "hft_loop.h"

extern "C" {
struct us_loop_t;
struct us_socket_context_t;
struct us_socket_t;
}

namespace usockets_hft {

class HftWsClient : public std::enable_shared_from_this<HftWsClient> {
public:
    using MessageCb = std::function<void(std::string_view)>;
    using ErrorCb = std::function<void(std::string_view)>;
    using ConnectCb = std::function<void()>;
    using SendCb = std::function<void(bool success)>;

    HftWsClient(Loop& loop,
                const std::string& url,
                MessageCb on_msg,
                ErrorCb on_err);
    ~HftWsClient();

    void start();
    void stop();
    void restart();

    void set_write_payload(const std::string& msg);
    void add_write_payload(const std::string& msg);

    void set_ping_interval(int seconds) { ping_interval_sec_ = seconds; }
    void set_sub_delay_ms(int ms) { sub_delay_ms_ = ms < 0 ? 0 : ms; }

    using AppPingCb = std::function<std::string()>;
    void set_app_ping_payload(const std::string& msg);
    void set_app_ping_builder(AppPingCb cb);

    void set_max_retries(int n) { max_retries_ = n; }
    void set_backoff_bounds_ms(int min_ms, int max_ms) {
        backoff_min_ms_ = min_ms;
        backoff_max_ms_ = max_ms;
    }

    void set_max_message_bytes(size_t bytes) { max_message_bytes_ = bytes; }
    void set_compression_enabled(bool enabled) { compression_enabled_ = enabled; }

    void set_origin_header(const std::string& origin) { origin_header_ = origin; }
    void set_host_header(const std::string& host) { host_header_override_ = host; }

    void set_venue_id(int id) { venue_id_ = id; }
    int venue_id() const { return venue_id_; }

    void set_debug_frames(int max_frames);
    void set_debug_subscribe(bool enable);

    void set_on_connect(ConnectCb cb) { on_connect_cb_ = std::move(cb); }

    uint64_t last_pong_rtt_ms() const {
        return last_pong_rtt_ms_.load(std::memory_order_relaxed);
    }

    bool is_running() const { return running_.load(std::memory_order_relaxed); }

    bool send(std::string msg);
    void send_async(std::string msg, SendCb on_done = nullptr);

private:
    using WriteCb = std::function<void(bool success)>;

    struct WriteReq {
        std::string frame;
        WriteCb cb;
        size_t offset{0};
    };

    struct CaptureState {
        bool enabled{false};
        bool use_cycles{false};
        bool done{false};
        uint64_t duration_ns{0};
        uint64_t end_cycles{0};
        uint64_t end_ns{0};
        uint64_t bytes_written{0};
        uint64_t max_bytes{0};
        uint64_t start_cycles{0};
        std::string dir;
        std::string path;
        std::FILE* fp{nullptr};
        std::vector<char> io_buf;
    };

    void do_resolve();
    void do_connect();
    void send_handshake();
    void handle_handshake_data(std::string_view data);

    void send_subscriptions();
    void send_next_subscription();
    void on_subscription_sent(bool success);
    void on_sub_delay();

    void parse_frames();
    bool handle_data_frame(uint8_t opcode, bool fin, const char* payload, size_t len);

    void start_ping_timer();
    void on_ping_timer();

    void handle_error_message(std::string_view msg);
    void schedule_reconnect();

    void enqueue_frame(std::string frame, WriteCb cb);
    void start_next_write();
    void send_current_write();
    void complete_write(bool success);
    size_t pending_write_bytes_unsafe() const;

    void close_socket(bool suppress_error);
    void cleanup_closed_sockets();

    void capture_payload(std::string_view payload);
    void capture_close();

    template <int SSL>
    static us_socket_t* on_open(us_socket_t* s, int is_client, char* ip, int ip_length);
    template <int SSL>
    static us_socket_t* on_data(us_socket_t* s, char* data, int length);
    template <int SSL>
    static us_socket_t* on_writable(us_socket_t* s);
    template <int SSL>
    static us_socket_t* on_close(us_socket_t* s, int code, void* reason);
    template <int SSL>
    static us_socket_t* on_end(us_socket_t* s);
    template <int SSL>
    static us_socket_t* on_connect_error(us_socket_t* s, int code);

    void handle_open(us_socket_t* s);
    void handle_data(us_socket_t* s, std::string_view data);
    void handle_writable(us_socket_t* s);
    void handle_close(us_socket_t* s);
    void handle_end(us_socket_t* s);
    void handle_connect_error(us_socket_t* s, int code);

    void ensure_context();

    Loop& loop_;
    LoopTimer ping_timer_;
    LoopTimer reconnect_timer_;
    LoopTimer sub_delay_timer_;
    LoopTimer connect_timer_;

    us_loop_t* loop_native_{nullptr};
    us_socket_context_t* socket_ctx_{nullptr};
    us_socket_t* socket_{nullptr};

    std::vector<char> rx_buf_;
    size_t rx_start_{0};
    std::string fragment_buf_;
    bool fragment_in_progress_{false};
    uint8_t fragment_opcode_{0};

    std::string handshake_buf_;
    std::string handshake_request_;
    size_t handshake_write_offset_{0};
    bool handshake_write_pending_{false};
    std::string sec_key_;
    std::string expected_accept_;

    std::string url_;
    std::string host_;
    std::string port_;
    std::string target_;
    std::string connect_host_;
    int connect_port_{0};
    bool use_ssl_{false};
    int venue_id_{-1};

    MessageCb on_msg_;
    ErrorCb on_err_;
    ConnectCb on_connect_cb_;

    mutable std::mutex payload_mutex_;
    std::vector<std::string> write_payloads_;
    std::string app_ping_payload_;
    AppPingCb app_ping_cb_;
    std::vector<std::string> pending_subs_;
    size_t sub_send_idx_{0};
    std::deque<WriteReq> write_queue_;
    bool write_in_flight_{false};

    std::atomic<bool> running_{false};
    int ping_interval_sec_{0};
    int max_retries_{0};
    int backoff_min_ms_{0};
    int backoff_max_ms_{0};
    size_t max_message_bytes_{0};
    int sub_delay_ms_{0};
    int retry_count_{0};
    int last_handshake_status_{0};
    std::atomic<bool> handshake_in_flight_{false};
    std::atomic<bool> connected_{false};
    std::atomic<bool> restart_requested_{false};
    bool compression_enabled_{false};
    std::string origin_header_;
    std::string host_header_override_;
    std::atomic<uint64_t> last_ping_ms_{0};
    std::atomic<uint64_t> last_pong_rtt_ms_{0};
    std::atomic<uint64_t> read_count_{0};
    std::atomic<bool> suppress_on_close_error_{false};

    bool debug_subscribe_{false};
    int debug_frames_left_{0};
    int debug_frames_total_{0};
    size_t last_sub_idx_{0};
    std::string last_sub_payload_;

    CaptureState capture_;
};

} // namespace usockets_hft
