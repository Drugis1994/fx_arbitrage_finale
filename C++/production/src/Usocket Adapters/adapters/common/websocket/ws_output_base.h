#pragma once
/**
 * ws_output_base.h - CRTP Base for Order Execution Output Handlers
 *
 * Split from ws_base.h for modularity.
 *
 * Usage:
 *   class BinanceWsOutput : public WsOutputBase<BinanceWsOutput> { ... };
 *
 * Thread model:
 * - place_*() thread-safe, responses on io_context thread
 */

#include "websocket/ws_types.h"
#include "core/config/params.h"

#include <boost/asio/io_context.hpp>
#include <boost/asio/executor_work_guard.hpp>
#include <array>
#include <atomic>
#include <charconv>
#include <cstring>
#include <limits>
#include <memory>
#include <string>
#include <thread>

namespace adapter {

// =============================================================================
// WsOutputBase - CRTP Base for Order Execution Output Handlers
// =============================================================================
/**
 * Base class for venue-specific order execution WebSocket handlers.
 *
 * Derived class must implement:
 *   - bool connect_impl()
 *   - void disconnect_impl()
 *   - std::string place_market_order_impl(const char* symbol, const char* side, double qty, OrderCallback cb)
 *   - std::string place_limit_order_impl(const char* symbol, const char* side, double qty, double price, const char* tif, OrderCallback cb)
 *   - std::string cancel_order_impl(const char* symbol, const char* order_id, OrderCallback cb)
 *   - void parse_response_impl(std::string_view msg)
 */
template <typename Derived>
class WsOutputBase {
public:
    WsOutputBase() = default;

    virtual ~WsOutputBase() {
        stop();
    }

    // Non-copyable, non-movable
    WsOutputBase(const WsOutputBase&) = delete;
    WsOutputBase& operator=(const WsOutputBase&) = delete;
    WsOutputBase(WsOutputBase&&) = delete;
    WsOutputBase& operator=(WsOutputBase&&) = delete;

    // ---------------------------------------------------------------------------
    // Configuration (call before start)
    // ---------------------------------------------------------------------------
    void set_config(const WsOutputConfig& cfg) { config_ = cfg; }
    void set_venue_id(int id) { config_.venue_id = id; }
    int venue_id() const { return config_.venue_id; }

    void set_credentials(const std::string& key, const std::string& secret,
                         const std::string& passphrase = "") {
        config_.api_key = key;
        config_.api_secret = secret;
        config_.passphrase = passphrase;
    }

    // ---------------------------------------------------------------------------
    // Callbacks
    // ---------------------------------------------------------------------------
    void on_error(ErrorCallback cb)     { cb_error_ = std::move(cb); }
    void on_connect(ConnectCallback cb) { cb_connect_ = std::move(cb); }

    // ---------------------------------------------------------------------------
    // Lifecycle
    // ---------------------------------------------------------------------------
    void start() {
        if (running_.load(std::memory_order_relaxed)) return;

        if (config_.use_dedicated_thread) {
            // Create dedicated io_context + thread for order traffic
            ioc_ = std::make_unique<boost::asio::io_context>();
            work_ = std::make_unique<boost::asio::executor_work_guard<
                boost::asio::io_context::executor_type>>(ioc_->get_executor());

            io_thread_ = std::thread([this]() {
                ioc_->run();
            });
        }

        running_.store(true, std::memory_order_relaxed);

        // Let derived class establish connection
        static_cast<Derived*>(this)->connect_impl();
    }

    void stop() {
        if (!running_.load(std::memory_order_relaxed)) return;

        running_.store(false, std::memory_order_relaxed);
        conn_stats_.on_disconnect();

        // Let derived class cleanup
        static_cast<Derived*>(this)->disconnect_impl();

        if (config_.use_dedicated_thread) {
            if (work_) work_.reset();
            if (ioc_) ioc_->stop();
            if (io_thread_.joinable()) io_thread_.join();
            ioc_.reset();
        }
    }

    bool is_connected() const {
        return conn_stats_.connected.load(std::memory_order_relaxed);
    }

    bool is_running() const {
        return running_.load(std::memory_order_relaxed);
    }

    // ---------------------------------------------------------------------------
    // Order Operations (thread-safe)
    // ---------------------------------------------------------------------------
    std::string place_market_order(const char* symbol, const char* side,
                                   double qty, OrderCallback cb) {
        order_stats_.on_sent();
        return static_cast<Derived*>(this)->place_market_order_impl(symbol, side, qty, std::move(cb));
    }

    std::string place_limit_order(const char* symbol, const char* side,
                                  double qty, double price,
                                  const char* time_in_force,
                                  OrderCallback cb) {
        order_stats_.on_sent();
        return static_cast<Derived*>(this)->place_limit_order_impl(
            symbol, side, qty, price, time_in_force, std::move(cb));
    }

    std::string cancel_order(const char* symbol, const char* order_id,
                             OrderCallback cb) {
        return static_cast<Derived*>(this)->cancel_order_impl(symbol, order_id, std::move(cb));
    }

    // ---------------------------------------------------------------------------
    // Statistics
    // ---------------------------------------------------------------------------
    const WsStats& conn_stats() const { return conn_stats_; }
    const OrderStats& order_stats() const { return order_stats_; }

    uint64_t orders_sent() const { return order_stats_.orders_sent.load(std::memory_order_relaxed); }
    uint64_t orders_filled() const { return order_stats_.orders_filled.load(std::memory_order_relaxed); }
    uint64_t orders_rejected() const { return order_stats_.orders_rejected.load(std::memory_order_relaxed); }
    double avg_latency_us() const { return order_stats_.avg_latency_us(); }

protected:
    // ---------------------------------------------------------------------------
    // For derived classes
    // ---------------------------------------------------------------------------
    boost::asio::io_context& ioc() {
        return config_.use_dedicated_thread ? *ioc_ : *external_ioc_;
    }

    void set_external_ioc(boost::asio::io_context& ioc) {
        external_ioc_ = &ioc;
    }

    const WsOutputConfig& config() const { return config_; }
    WsOutputConfig& config() { return config_; }

    // Callback helpers
    void emit_error(const char* msg) {
        conn_stats_.on_error();
        if (cb_error_) cb_error_(config_.venue_id, msg);
    }

    // Zero-copy overload: stack buffer for null-termination
    void emit_error(std::string_view msg) {
        char buf[params::buffers::ERROR_BUFFER_SIZE];
        size_t len = std::min(msg.size(), sizeof(buf) - 1);
        std::memcpy(buf, msg.data(), len);
        buf[len] = '\0';
        emit_error(buf);
    }

    void emit_connect(bool connected) {
        if (connected) {
            conn_stats_.on_connect();
        } else {
            conn_stats_.on_disconnect();
        }
        if (cb_connect_) cb_connect_(config_.venue_id, connected);
    }

    // Stats tracking helpers
    void on_fill()     { order_stats_.on_filled(); }
    void on_partial()  { order_stats_.on_partial(); }
    void on_reject()   { order_stats_.on_rejected(); }
    void on_cancel()   { order_stats_.on_canceled(); }
    void on_timeout()  { order_stats_.on_timeout(); }
    void add_latency(uint64_t ns) { order_stats_.add_latency(ns); }

    // ---------------------------------------------------------------------------
    // Pending order management
    // ---------------------------------------------------------------------------
    struct PendingOrder {
        char request_id[params::buffers::WS_CLIENT_ORDER_ID_SIZE]{};
        char symbol[params::buffers::WS_SYMBOL_SIZE]{};
        char side[params::buffers::WS_SIDE_SIZE]{};
        OrderCallback callback;
        uint64_t submit_time_ns{0};
    };

    struct RequestId {
        uint64_t seq{0};
        char buf[params::buffers::WS_CLIENT_ORDER_ID_SIZE]{};
        size_t len{0};
        const char* c_str() const { return buf; }
        std::string_view view() const { return std::string_view(buf, len); }
    };

    static constexpr size_t kPendingRingSize = 4096;
    static constexpr uint64_t kPendingRingMask = kPendingRingSize - 1;
    static constexpr uint64_t kPendingSlotBusy = std::numeric_limits<uint64_t>::max();
    static_assert((kPendingRingSize & (kPendingRingSize - 1)) == 0, "Pending ring must be pow2");

    struct PendingSlot {
        std::atomic<uint64_t> seq{0};
        PendingOrder order{};
    };

    RequestId next_request_id() {
        uint64_t seq = request_counter_.fetch_add(1, std::memory_order_relaxed);
        if (seq == 0 || seq == kPendingSlotBusy) {
            seq = request_counter_.fetch_add(1, std::memory_order_relaxed);
        }
        RequestId out{};
        out.seq = seq;
        auto res = std::to_chars(out.buf, out.buf + sizeof(out.buf) - 1, seq);
        out.len = static_cast<size_t>(res.ptr - out.buf);
        out.buf[out.len] = '\0';
        return out;
    }

    bool add_pending(uint64_t seq, PendingOrder&& order) {
        PendingSlot& slot = pending_ring_[seq & kPendingRingMask];
        uint64_t expected = 0;
        if (!slot.seq.compare_exchange_strong(
                expected, kPendingSlotBusy,
                std::memory_order_acq_rel, std::memory_order_relaxed)) {
            return false;
        }
        slot.order = std::move(order);
        slot.seq.store(seq, std::memory_order_release);
        return true;
    }

    bool get_pending(uint64_t seq, PendingOrder& out) {
        PendingSlot& slot = pending_ring_[seq & kPendingRingMask];
        uint64_t cur = slot.seq.load(std::memory_order_acquire);
        if (cur != seq) return false;
        out = std::move(slot.order);
        slot.seq.store(0, std::memory_order_release);
        return true;
    }

    bool has_pending(uint64_t seq) const {
        const PendingSlot& slot = pending_ring_[seq & kPendingRingMask];
        return slot.seq.load(std::memory_order_acquire) == seq;
    }

    void clear_pending() {
        for (auto& slot : pending_ring_) {
            slot.seq.store(0, std::memory_order_relaxed);
            slot.order.callback = nullptr;
            slot.order.request_id[0] = '\0';
            slot.order.symbol[0] = '\0';
            slot.order.side[0] = '\0';
            slot.order.submit_time_ns = 0;
        }
    }

private:
    // Configuration
    WsOutputConfig config_;

    // Dedicated thread mode
    std::unique_ptr<boost::asio::io_context> ioc_;
    std::unique_ptr<boost::asio::executor_work_guard<
        boost::asio::io_context::executor_type>> work_;
    std::thread io_thread_;
    boost::asio::io_context* external_ioc_{nullptr};

    // State
    std::atomic<bool> running_{false};
    WsStats conn_stats_;
    OrderStats order_stats_;

    // Callbacks
    ErrorCallback cb_error_;
    ConnectCallback cb_connect_;

    std::array<PendingSlot, kPendingRingSize> pending_ring_{};
    std::atomic<uint64_t> request_counter_{1};
};

} // namespace adapter
