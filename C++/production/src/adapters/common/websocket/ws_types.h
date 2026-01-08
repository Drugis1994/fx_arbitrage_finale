#pragma once
/**
 * ws_types.h - Common Types for WebSocket Handlers
 *
 * Split from ws_base.h for modularity.
 * Contains: Callback types, configurations, statistics, OrderResult
 */

#include "venue/venue_types.h"
#include "utils/timer.h"
#include "utils/ticks.h"
#include "config/params.h"

#include <atomic>
#include <functional>
#include <string>
#include <cstring>

namespace adapter {

// =============================================================================
// Channel Flags - Use global definitions from venue_types.h
// =============================================================================
// CHANNEL_NONE, CHANNEL_QUOTES, CHANNEL_TRADES, CHANNEL_DEPTH, CHANNEL_USER
// are defined in core/venue/venue_types.h to avoid duplicate definitions

// =============================================================================
// Common Callback Types
// =============================================================================
using QuoteCallback  = std::function<void(const venue_quote_t&)>;
using TradeCallback  = std::function<void(const venue_trade_t&)>;
using DepthCallback  = std::function<void(const venue_depth_t&)>;
using ErrorCallback  = std::function<void(int venue_id, const char* msg)>;
using StatusCallback = std::function<void(int venue_id, venue_conn_status_t)>;
using ConnectCallback = std::function<void(int venue_id, bool connected)>;

// =============================================================================
// Base Configuration (extend in derived classes)
// =============================================================================
struct WsConfigBase {
    int venue_id{0};
    std::string ws_url;
    int ping_interval_sec{params::network::DEFAULT_PING_SEC};
    int reconnect_delay_ms{params::network::WS_BACKOFF_INITIAL_MS};
    int max_reconnect_attempts{params::network::WS_MAX_RECONNECT_ATTEMPTS};
    bool compression_enabled{false};  // permessage-deflate (negotiated at handshake)
};

// =============================================================================
// Statistics tracking (shared between input/output)
// =============================================================================
struct WsStats {
    std::atomic<bool> connected{false};
    std::atomic<uint64_t> msg_count{0};
    std::atomic<uint64_t> last_activity_cycles{0};  // cycles
    std::atomic<uint64_t> reconnect_count{0};
    std::atomic<uint64_t> error_count{0};
    uint64_t msg_count_start_cycles{0};  // cycles

    void reset() {
        connected.store(false, std::memory_order_relaxed);
        msg_count.store(0, std::memory_order_relaxed);
        last_activity_cycles.store(0, std::memory_order_relaxed);
        reconnect_count.store(0, std::memory_order_relaxed);
        error_count.store(0, std::memory_order_relaxed);
        msg_count_start_cycles = 0;
    }

    void on_message() {
        msg_count.fetch_add(1, std::memory_order_relaxed);
        last_activity_cycles.store(ticks_now_cycles(), std::memory_order_relaxed);
    }

    void on_connect() {
        connected.store(true, std::memory_order_relaxed);
        if (msg_count_start_cycles == 0) {
            msg_count_start_cycles = ticks_now_cycles();
        }
    }

    void on_disconnect() {
        connected.store(false, std::memory_order_relaxed);
    }

    void on_reconnect() {
        reconnect_count.fetch_add(1, std::memory_order_relaxed);
    }

    void on_error() {
        error_count.fetch_add(1, std::memory_order_relaxed);
    }

    double messages_per_sec() const {
        uint64_t count = msg_count.load(std::memory_order_relaxed);
        if (count == 0 || msg_count_start_cycles == 0) return 0.0;
        uint64_t now = ticks_now_cycles();
        uint64_t elapsed_ns = (now > msg_count_start_cycles) ? tsc_to_ns(now - msg_count_start_cycles) : 0;
        if (elapsed_ns == 0) return 0.0;
        return static_cast<double>(count) * params::timing::NS_TO_SEC_DIVISOR / static_cast<double>(elapsed_ns);
    }
};

// =============================================================================
// Order Result (common structure for all venues)
// =============================================================================
struct OrderResult {
    bool success{false};
    int venue_id{0};
    char order_id[params::buffers::WS_ORDER_ID_SIZE]{};
    char client_order_id[params::buffers::WS_CLIENT_ORDER_ID_SIZE]{};
    char symbol[params::buffers::WS_SYMBOL_SIZE]{};
    char side[params::buffers::WS_SIDE_SIZE]{};
    char status[params::buffers::WS_STATUS_SIZE]{};
    double filled_qty{0.0};
    double remaining_qty{0.0};
    double avg_price{0.0};
    double last_fill_qty{0.0};
    double last_fill_price{0.0};
    double commission{0.0};
    char commission_asset[params::buffers::WS_COMMISSION_ASSET_SIZE]{};
    int64_t ts_exchange_ns{0};
    int64_t ts_local_cycles{0};  // cycles
    int error_code{0};
    const char* error_msg{nullptr};

    // Helper to copy strings safely
    static void copy_str(const char* src, char* dst, size_t dst_size) {
        if (!src || !dst || dst_size == 0) return;
        size_t len = std::strlen(src);
        if (len >= dst_size) len = dst_size - 1;
        std::memcpy(dst, src, len);
        dst[len] = '\0';
    }
};

using OrderCallback = std::function<void(const OrderResult&)>;

// =============================================================================
// Order Output Configuration
// =============================================================================
struct WsOutputConfig : WsConfigBase {
    std::string api_key;
    std::string api_secret;
    std::string passphrase;           // For OKX, Coinbase
    int order_timeout_ms{static_cast<int>(params::timing::ORDER_TIMEOUT_NS / params::timing::NS_PER_MS)};
    bool use_dedicated_thread{true};  // Run on separate loop
    std::string thread_name;          // Optional: override IO thread name
};

// =============================================================================
// Order Output Statistics
// =============================================================================
struct OrderStats {
    std::atomic<uint64_t> orders_sent{0};
    std::atomic<uint64_t> orders_filled{0};
    std::atomic<uint64_t> orders_partial{0};
    std::atomic<uint64_t> orders_rejected{0};
    std::atomic<uint64_t> orders_canceled{0};
    std::atomic<uint64_t> orders_timeout{0};
    std::atomic<uint64_t> total_latency_ns{0};

    void reset() {
        orders_sent.store(0, std::memory_order_relaxed);
        orders_filled.store(0, std::memory_order_relaxed);
        orders_partial.store(0, std::memory_order_relaxed);
        orders_rejected.store(0, std::memory_order_relaxed);
        orders_canceled.store(0, std::memory_order_relaxed);
        orders_timeout.store(0, std::memory_order_relaxed);
        total_latency_ns.store(0, std::memory_order_relaxed);
    }

    void on_sent() {
        orders_sent.fetch_add(1, std::memory_order_relaxed);
    }

    void on_filled() {
        orders_filled.fetch_add(1, std::memory_order_relaxed);
    }

    void on_partial() {
        orders_partial.fetch_add(1, std::memory_order_relaxed);
    }

    void on_rejected() {
        orders_rejected.fetch_add(1, std::memory_order_relaxed);
    }

    void on_canceled() {
        orders_canceled.fetch_add(1, std::memory_order_relaxed);
    }

    void on_timeout() {
        orders_timeout.fetch_add(1, std::memory_order_relaxed);
    }

    void add_latency(uint64_t latency_ns) {
        total_latency_ns.fetch_add(latency_ns, std::memory_order_relaxed);
    }

    double avg_latency_us() const {
        uint64_t sent = orders_sent.load(std::memory_order_relaxed);
        if (sent == 0) return 0.0;
        uint64_t total = total_latency_ns.load(std::memory_order_relaxed);
        return static_cast<double>(total) / static_cast<double>(sent) / params::timing::NS_TO_US_DIVISOR;
    }
};

} // namespace adapter
