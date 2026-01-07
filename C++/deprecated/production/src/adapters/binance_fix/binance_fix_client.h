// binance_fix_client.h - Async TLS client for Binance FIX API
// Uses boost::asio for async I/O with SSL/TLS
#pragma once

#include "binance_fix_types.h"
#include "binance_fix_msg.h"
#include "auth/ed25519_sign.h"
#include "utils/logger.h"
#include "utils/ticks.h"

#include <boost/asio.hpp>
#include <boost/asio/ssl.hpp>
#include <boost/asio/steady_timer.hpp>
#include <boost/asio/strand.hpp>
#include <functional>
#include <memory>
#include <string>
#include <deque>
#include <atomic>
#include <mutex>
#include <shared_mutex>
#include <unordered_map>

namespace binance_fix {

// =============================================================================
// Connection Endpoints
// =============================================================================

struct FixEndpoint {
    const char* host;
    const char* port;
};

constexpr FixEndpoint ENDPOINT_ORDER_ENTRY = {"fix-oe.binance.com", "9000"};
constexpr FixEndpoint ENDPOINT_DROP_COPY   = {"fix-dc.binance.com", "9000"};
constexpr FixEndpoint ENDPOINT_MARKET_DATA = {"fix-md.binance.com", "9000"};

// Testnet
constexpr FixEndpoint ENDPOINT_ORDER_ENTRY_TESTNET = {"fix-oe.testnet.binance.vision", "9000"};

// =============================================================================
// Callbacks
// =============================================================================

using OnConnectCb = std::function<void(bool success)>;
using OnMessageCb = std::function<void(const FixMessage&)>;
using OnDisconnectCb = std::function<void(const std::string& reason)>;

// =============================================================================
// Pending Order Tracking
// =============================================================================

struct PendingOrder {
    std::string cl_ord_id;
    uint64_t sent_ts_cycles = 0;
    std::function<void(const FixMessage&)> callback;
};

// =============================================================================
// BinanceFixClient - Async FIX client with TLS
// =============================================================================

class BinanceFixClient : public std::enable_shared_from_this<BinanceFixClient> {
public:
    BinanceFixClient(boost::asio::io_context& io,
                     const std::string& api_key,
                     const std::string& ed25519_private_key,
                     const std::string& sender_comp_id = "BNFIX01",  // 1-8 chars per Binance spec
                     const FixEndpoint& endpoint = ENDPOINT_ORDER_ENTRY)
        : io_(io)
        , ssl_ctx_(boost::asio::ssl::context::tlsv12_client)
        , socket_(io_, ssl_ctx_)
        , heartbeat_timer_(io_)
        , send_strand_(boost::asio::make_strand(io_))  // Strand for lock-free send serialization
        , endpoint_(endpoint)
        , api_key_(api_key)
        , signer_(ed25519_private_key)
        , sender_comp_id_(sender_comp_id)  // Must be 1-8 chars: ^[a-zA-Z0-9-_]{1,8}$
    {
        ssl_ctx_.set_default_verify_paths();
        ssl_ctx_.set_verify_mode(boost::asio::ssl::verify_peer);
    }

    ~BinanceFixClient() {
        disconnect();
    }

    // Non-copyable, non-movable
    BinanceFixClient(const BinanceFixClient&) = delete;
    BinanceFixClient& operator=(const BinanceFixClient&) = delete;

    // === Connection ===

    void connect(OnConnectCb on_connect) {
        if (connected_.load()) {
            if (on_connect) on_connect(true);
            return;
        }

        on_connect_ = std::move(on_connect);

        // Resolve hostname
        boost::asio::ip::tcp::resolver resolver(io_);
        auto endpoints = resolver.resolve(endpoint_.host, endpoint_.port);

        // Connect
        boost::asio::async_connect(
            socket_.lowest_layer(),
            endpoints,
            [this, self = shared_from_this()](const boost::system::error_code& ec,
                                               const boost::asio::ip::tcp::endpoint&) {
                if (ec) {
                    log_error("fix", "connect_failed", "TCP connect failed: %s", ec.message().c_str());
                    if (on_connect_) on_connect_(false);
                    return;
                }

                // TCP connected, now do TLS handshake
                do_tls_handshake();
            });
    }

    void disconnect() {
        if (!connected_.exchange(false)) return;

        boost::system::error_code ec;

        // Send logout
        send_logout("Client disconnect");

        heartbeat_timer_.cancel();
        socket_.lowest_layer().cancel(ec);
        socket_.shutdown(ec);
        socket_.lowest_layer().close(ec);

        if (on_disconnect_) {
            on_disconnect_("Disconnected");
        }
    }

    bool is_connected() const { return connected_.load(); }

    // === Callbacks ===

    void set_on_message(OnMessageCb cb) { on_message_ = std::move(cb); }
    void set_on_disconnect(OnDisconnectCb cb) { on_disconnect_ = std::move(cb); }

    // === Order Entry ===

    // Send market order, returns client order ID
    std::string send_market_order(const std::string& symbol, char side, double qty,
                                  std::function<void(const FixMessage&)> on_fill = nullptr) {
        std::string cl_ord_id = generate_cl_ord_id();
        uint32_t seq = next_seq_num();

        std::string msg = build_new_order_single(
            sender_comp_id_, seq, cl_ord_id, symbol, side, ordtype::Market, qty);

        if (on_fill) {
            std::unique_lock lock(pending_mutex_);
            pending_orders_[cl_ord_id] = PendingOrder{cl_ord_id, ticks_now_cycles(), std::move(on_fill)};
        }

        send_message(msg);
        stats_.orders_sent++;
        return cl_ord_id;
    }

    // Send limit order
    std::string send_limit_order(const std::string& symbol, char side, double qty, double price,
                                 char time_in_force = tif::GTC,
                                 std::function<void(const FixMessage&)> on_fill = nullptr) {
        std::string cl_ord_id = generate_cl_ord_id();
        uint32_t seq = next_seq_num();

        std::string msg = build_new_order_single(
            sender_comp_id_, seq, cl_ord_id, symbol, side, ordtype::Limit, qty, price, time_in_force);

        if (on_fill) {
            std::unique_lock lock(pending_mutex_);
            pending_orders_[cl_ord_id] = PendingOrder{cl_ord_id, ticks_now_cycles(), std::move(on_fill)};
        }

        send_message(msg);
        stats_.orders_sent++;
        return cl_ord_id;
    }

    // Send IOC order
    std::string send_ioc_order(const std::string& symbol, char side, double qty, double price,
                               std::function<void(const FixMessage&)> on_fill = nullptr) {
        return send_limit_order(symbol, side, qty, price, tif::IOC, std::move(on_fill));
    }

    // Send FOK order
    std::string send_fok_order(const std::string& symbol, char side, double qty, double price,
                               std::function<void(const FixMessage&)> on_fill = nullptr) {
        return send_limit_order(symbol, side, qty, price, tif::FOK, std::move(on_fill));
    }

    // Cancel order
    void cancel_order(const std::string& orig_cl_ord_id, const std::string& symbol, char side) {
        std::string cl_ord_id = generate_cl_ord_id();
        uint32_t seq = next_seq_num();

        std::string msg = build_order_cancel(
            sender_comp_id_, seq, cl_ord_id, orig_cl_ord_id, symbol, side);

        send_message(msg);
    }

    // === Stats ===

    const FixSessionStats& stats() const { return stats_; }

    void reset_stats() {
        stats_ = FixSessionStats{};
    }

private:
    // === TLS Handshake ===

    void do_tls_handshake() {
        socket_.async_handshake(
            boost::asio::ssl::stream_base::client,
            [this, self = shared_from_this()](const boost::system::error_code& ec) {
                if (ec) {
                    log_error("fix", "tls_failed", "TLS handshake failed: %s", ec.message().c_str());
                    if (on_connect_) on_connect_(false);
                    return;
                }

                // TLS established, send FIX Logon
                do_fix_logon();
            });
    }

    // === FIX Logon ===

    void do_fix_logon() {
        seq_num_out_ = 1;
        seq_num_in_ = 0;

        // Build logon signature payload
        std::string sending_time = utc_timestamp();
        FixMsgBuilder builder;
        std::string payload = builder.get_logon_payload("A", sender_comp_id_, seq_num_out_, sending_time);

        // Sign with Ed25519
        std::string signature = signer_.sign(payload);
        if (signature.empty()) {
            log_error("fix", "sign_failed", "Ed25519 signature failed");
            if (on_connect_) on_connect_(false);
            return;
        }

        // Build and send logon message
        std::string logon_msg = build_logon(sender_comp_id_, api_key_, signature, seq_num_out_);
        seq_num_out_++;

        send_message(logon_msg);

        // Start reading responses
        start_read();
    }

    // === Message Sending ===
    // Optimized 2024-12-31: Uses strand for lock-free serialization instead of mutex.
    // All send_queue_ access is serialized through send_strand_, eliminating lock contention.

    void send_message(const std::string& msg) {
        stats_.messages_sent++;

        // Post to strand - serializes all queue access without mutex
        boost::asio::post(send_strand_, [this, self = shared_from_this(), msg]() {
            bool was_empty = send_queue_.empty();
            send_queue_.push_back(msg);
            if (was_empty) {
                do_send_impl();
            }
        });
    }

    // Internal: called only from strand context
    void do_send_impl() {
        if (send_queue_.empty()) return;

        boost::asio::async_write(
            socket_,
            boost::asio::buffer(send_queue_.front()),
            boost::asio::bind_executor(send_strand_,
                [this, self = shared_from_this()](const boost::system::error_code& ec, size_t) {
                    if (ec) {
                        log_error("fix", "send_failed", "Send failed: %s", ec.message().c_str());
                        handle_disconnect(ec.message());
                        return;
                    }

                    send_queue_.pop_front();
                    if (!send_queue_.empty()) {
                        do_send_impl();
                    }
                }));
    }

    // === Message Reading ===

    void start_read() {
        boost::asio::async_read_until(
            socket_,
            read_buffer_,
            std::string(1, SOH) + "10=",  // Read until checksum tag
            [this, self = shared_from_this()](const boost::system::error_code& ec, size_t /*bytes*/) {
                if (ec) {
                    if (ec != boost::asio::error::operation_aborted) {
                        log_error("fix", "read_failed", "Read failed: %s", ec.message().c_str());
                        handle_disconnect(ec.message());
                    }
                    return;
                }

                // Read remaining checksum (3 digits + SOH)
                boost::asio::async_read(
                    socket_,
                    read_buffer_,
                    boost::asio::transfer_exactly(4),
                    [this, self](const boost::system::error_code& ec2, size_t) {
                        if (ec2) {
                            handle_disconnect(ec2.message());
                            return;
                        }

                        // Extract complete message
                        std::string msg(boost::asio::buffers_begin(read_buffer_.data()),
                                        boost::asio::buffers_end(read_buffer_.data()));
                        read_buffer_.consume(read_buffer_.size());

                        handle_message(msg);
                        start_read();  // Continue reading
                    });
            });
    }

    // === Message Handling ===

    void handle_message(const std::string& raw_msg) {
        stats_.messages_recv++;

        FixMessage msg;
        if (!parser_.parse(raw_msg, msg)) {
            log_warn("fix", "parse_failed", "Failed to parse FIX message");
            return;
        }

        seq_num_in_ = msg.msg_seq_num;

        switch (msg.msg_type[0]) {
            case msgtype::Logon:
                handle_logon(msg);
                break;

            case msgtype::Logout:
                handle_logout(msg);
                break;

            case msgtype::Heartbeat:
                stats_.heartbeats++;
                break;

            case msgtype::TestRequest:
                handle_test_request(msg);
                break;

            case msgtype::ExecutionReport:
                handle_execution_report(msg);
                break;

            case msgtype::OrderCancelReject:
                handle_cancel_reject(msg);
                break;

            case msgtype::Reject:
                log_warn("fix", "session_reject", "Session reject: %.*s",
                         static_cast<int>(msg.text.size()), msg.text.data());
                break;

            default:
                // Forward to user callback
                if (on_message_) {
                    on_message_(msg);
                }
                break;
        }
    }

    void handle_logon(const FixMessage& msg) {
        (void)msg;
        connected_.store(true);
        log_info("fix", "logon", "FIX session established");

        // Start heartbeat timer
        start_heartbeat_timer();

        if (on_connect_) {
            on_connect_(true);
            on_connect_ = nullptr;
        }
    }

    void handle_logout(const FixMessage& msg) {
        log_info("fix", "logout", "Server logout: %.*s",
                 static_cast<int>(msg.text.size()), msg.text.data());
        handle_disconnect("Server logout");
    }

    void handle_test_request(const FixMessage& msg) {
        // Respond with heartbeat containing TestReqID
        std::string test_req_id(msg.text);  // TestReqID is in Text field
        std::string hb = build_heartbeat(sender_comp_id_, next_seq_num(), test_req_id);
        send_message(hb);
    }

    void handle_execution_report(const FixMessage& msg) {
        if (msg.is_fill()) {
            stats_.orders_filled++;
        }

        // Check for pending order callback
        std::function<void(const FixMessage&)> callback;
        {
            std::unique_lock lock(pending_mutex_);
            auto it = pending_orders_.find(std::string(msg.cl_ord_id));
            if (it != pending_orders_.end()) {
                callback = std::move(it->second.callback);
                if (msg.is_terminal()) {
                    pending_orders_.erase(it);
                }
            }
        }

        if (callback) {
            callback(msg);
        }

        // Also forward to general message callback
        if (on_message_) {
            on_message_(msg);
        }
    }

    void handle_cancel_reject(const FixMessage& msg) {
        log_warn("fix", "cancel_reject", "Cancel rejected: %.*s (order=%.*s)",
                 static_cast<int>(msg.text.size()), msg.text.data(),
                 static_cast<int>(msg.cl_ord_id.size()), msg.cl_ord_id.data());

        if (on_message_) {
            on_message_(msg);
        }
    }

    void handle_disconnect(const std::string& reason) {
        if (!connected_.exchange(false)) return;

        heartbeat_timer_.cancel();
        stats_.reconnects++;

        if (on_disconnect_) {
            on_disconnect_(reason);
        }
    }

    // === Heartbeat ===

    void start_heartbeat_timer() {
        heartbeat_timer_.expires_after(std::chrono::seconds(heartbeat_interval_));
        heartbeat_timer_.async_wait([this, self = shared_from_this()](const boost::system::error_code& ec) {
            if (ec) return;

            if (connected_.load()) {
                send_heartbeat();
                start_heartbeat_timer();
            }
        });
    }

    void send_heartbeat() {
        std::string hb = build_heartbeat(sender_comp_id_, next_seq_num());
        send_message(hb);
    }

    void send_logout(const std::string& text) {
        std::string msg = build_logout(sender_comp_id_, next_seq_num(), text);
        send_message(msg);
    }

    // === Utilities ===

    uint32_t next_seq_num() {
        return seq_num_out_++;
    }

    std::string generate_cl_ord_id() {
        auto now = std::chrono::system_clock::now();
        auto epoch_ns = std::chrono::duration_cast<std::chrono::nanoseconds>(
            now.time_since_epoch()).count();
        return std::to_string(epoch_ns);
    }

private:
    boost::asio::io_context& io_;
    boost::asio::ssl::context ssl_ctx_;
    boost::asio::ssl::stream<boost::asio::ip::tcp::socket> socket_;
    boost::asio::steady_timer heartbeat_timer_;
    boost::asio::strand<boost::asio::io_context::executor_type> send_strand_;  // Lock-free send serialization
    boost::asio::streambuf read_buffer_;

    FixEndpoint endpoint_;
    std::string api_key_;
    auth::Ed25519Signer signer_;
    std::string sender_comp_id_;

    std::atomic<bool> connected_{false};
    std::atomic<uint32_t> seq_num_out_{1};
    uint32_t seq_num_in_{0};
    int heartbeat_interval_ = params::venues::binance::FIX_HEARTBEAT_SEC;

    // Callbacks
    OnConnectCb on_connect_;
    OnMessageCb on_message_;
    OnDisconnectCb on_disconnect_;

    // Send queue (accessed only through send_strand_)
    std::deque<std::string> send_queue_;

    // Pending orders (shared_mutex for read-heavy access pattern)
    mutable std::shared_mutex pending_mutex_;
    std::unordered_map<std::string, PendingOrder> pending_orders_;

    // Parser
    FixMsgParser parser_;

    // Stats
    FixSessionStats stats_;
};

} // namespace binance_fix
