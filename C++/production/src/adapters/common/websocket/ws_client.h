#pragma once
#include <string>
#include <functional>
#include <atomic>
#include <mutex>
#include <optional>
#include <boost/beast/core.hpp>
#include <boost/beast/websocket.hpp>
#include <boost/beast/ssl.hpp>
#include <boost/asio/connect.hpp>
#include <boost/asio/ip/tcp.hpp>
#include "ws_constants.h"

class WsClient
{
public:
    using MessageCb = std::function<void(const std::string &)>;
    using ErrorCb = std::function<void(const std::string &)>;

    WsClient(const std::string &url, MessageCb on_msg, ErrorCb on_err);
    ~WsClient();

    // Blocking run loop; returns 0 on clean exit.
    int run();
    void stop();

    // Set subscription messages (sent on connect and every reconnect). Non-thread-safe; set before run.
    void set_write_payload(const std::string &msg)
    {
        write_payloads_.clear();
        write_payloads_.push_back(msg);
    }
    void add_write_payload(const std::string &msg) { write_payloads_.push_back(msg); }
    // Enable auto ping/pong with given interval (seconds). 0 disables.
    void set_ping_interval(int seconds) { ping_interval_sec_ = seconds; }
    // Limit retries; 0 => infinite
    void set_max_retries(int n) { max_retries_ = n; }
    void set_backoff_bounds_ms(int min_ms, int max_ms)
    {
        backoff_min_ms_ = min_ms;
        backoff_max_ms_ = max_ms;
    }
    // Optional: drop messages larger than this many bytes (0 = unlimited).
    void set_max_message_bytes(size_t bytes) { max_message_bytes_ = bytes; }
    // Optional: request cancel from another thread
    void request_cancel() { stop(); }
    // Last observed pong RTT (ms). 0 if none yet.
    uint64_t last_pong_rtt_ms() const { return last_pong_rtt_ms_.load(std::memory_order_relaxed); }

private:
    std::string url_;
    MessageCb on_msg_;
    ErrorCb on_err_;
    std::atomic<bool> running_{false};
    std::mutex cancel_mtx_;
    std::function<void()> cancel_fn_;
    std::string host_;
    std::string port_;
    std::string target_;
    std::vector<std::string> write_payloads_;
    bool use_ssl_{false};
    int ping_interval_sec_{0};
    int max_retries_{0}; // 0 => infinite
    int backoff_min_ms_{ws::INITIAL_BACKOFF_MS};
    int backoff_max_ms_{ws::MAX_BACKOFF_MS};
    size_t max_message_bytes_{0};
    std::atomic<uint64_t> last_ping_ms_{0};
    std::atomic<uint64_t> last_pong_rtt_ms_{0};

    // DNS caching: avoid resolver.resolve() on every reconnect
    std::vector<boost::asio::ip::tcp::endpoint> cached_endpoints_;
    bool endpoints_resolved_{false};
};
