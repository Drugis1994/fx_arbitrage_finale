#pragma once
/**
 * order_event_types.h - Shared types for per-venue order event buses
 *
 * Normalized enums covering ALL 7 venues:
 *   Binance, OKX, Kraken, Bybit, Coinbase, GateIO, KuCoin
 *
 * Each venue has its own SPSC ring buffer (no contention between venues).
 * Producer: venue IO thread | Consumer: main/trading thread
 */

#include "utils/ringbuffer.h"
#include "utils/timer.h"
#include "core/config/params.h"

#include <atomic>
#include <cstdint>
#include <cstring>
#include <string_view>
#include <thread>

namespace order_bus {

// =============================================================================
// Venue IDs (0-based for array indexing)
// NOTE: These are DIFFERENT from config.json venue IDs (1-based)!
//       Use (config_venue_id - 1) to convert to array index.
// =============================================================================
enum VenueId : int32_t {
    VENUE_BINANCE  = 0,
    VENUE_OKX      = 1,
    VENUE_KRAKEN   = 2,
    VENUE_BYBIT    = 3,
    VENUE_COINBASE = 4,
    VENUE_GATEIO   = 5,
    VENUE_KUCOIN   = 6,
    VENUE_COUNT    = 7
};

// =============================================================================
// Order Side
// =============================================================================
enum class Side : int8_t {
    UNKNOWN = 0,
    BUY     = 1,
    SELL    = -1
};

// =============================================================================
// Order Type (normalized across all venues)
// =============================================================================
enum class OrderType : uint8_t {
    // Basic types (all venues)
    MARKET = 0,         // Binance:MARKET, OKX:market, Bybit:Market, all others
    LIMIT,              // Binance:LIMIT, OKX:limit, Bybit:Limit, all others

    // Maker-only types
    LIMIT_MAKER,        // Binance:LIMIT_MAKER
    POST_ONLY,          // OKX:post_only, Bybit:PostOnly, KuCoin:postOnly

    // Stop orders
    STOP_LOSS,          // Binance:STOP_LOSS
    STOP_LOSS_LIMIT,    // Binance:STOP_LOSS_LIMIT
    TAKE_PROFIT,        // Binance:TAKE_PROFIT, Bybit:TakeProfit
    TAKE_PROFIT_LIMIT,  // Binance:TAKE_PROFIT_LIMIT
    STOP,               // Bybit:Stop, KuCoin:stop
    TRAILING_STOP,      // Bybit:TrailingStop

    // Advanced types
    ICEBERG,            // OKX, GateIO, KuCoin (hidden size orders)
    TWAP,               // OKX (time-weighted average price)

    // Combo types
    OCO,                // Bybit:OcoOrder (one-cancels-other)
    BRACKET,            // TP+SL attached

    UNKNOWN = 255
};

// =============================================================================
// Time in Force (normalized across all venues)
// =============================================================================
enum class TimeInForce : uint8_t {
    // Standard TIF (all venues)
    GTC = 0,            // Good Till Canceled (default)
    IOC,                // Immediate Or Cancel
    FOK,                // Fill Or Kill

    // Extended TIF
    GTD,                // Good Till Date (Coinbase)
    GTT,                // Good Till Time (KuCoin: cancel after N seconds)
    GTX,                // Post Only (some venues use this instead of POST_ONLY order type)

    // Special
    DAY,                // Day order (Kraken)
    RPI,                // Retail Price Improvement (Bybit)

    UNKNOWN = 255
};

// =============================================================================
// Self-Trade Prevention Mode (Binance, others)
// =============================================================================
enum class STPMode : uint8_t {
    NONE = 0,           // No self-trade prevention
    EXPIRE_MAKER,       // Cancel maker order
    EXPIRE_TAKER,       // Cancel taker order
    EXPIRE_BOTH,        // Cancel both orders
    DECREMENT,          // Binance: decrement and cancel
    CB_INCREMENT,       // Coinbase: cancel newest (CN)
    CB_DECREMENT        // Coinbase: decrement and cancel (DC)
};

// =============================================================================
// Trigger Type (for stop orders)
// =============================================================================
enum class TriggerType : uint8_t {
    LAST_PRICE = 0,     // Trigger on last traded price (default)
    MARK_PRICE,         // Trigger on mark price (Bybit, OKX)
    INDEX_PRICE         // Trigger on index price (Bybit, OKX)
};

// =============================================================================
// Execution Type (what happened - Binance specific but useful)
// =============================================================================
enum class ExecType : uint8_t {
    NEW = 0,            // New order accepted
    CANCELED,           // Order canceled
    REPLACED,           // Order amended/replaced
    REJECTED,           // Order rejected
    TRADE,              // Trade occurred (partial or full fill)
    EXPIRED,            // Order expired
    TRADE_PREVENTION    // Self-trade prevention triggered
};

// =============================================================================
// Order Event Types (covers all 7 venues)
// =============================================================================
enum class EventType : uint8_t {
    // Lifecycle events
    PENDING = 0,    // Order submitted locally, awaiting exchange ack
    ACKED,          // Order acknowledged by exchange (Binance:NEW, OKX:live, Bybit:New)
    REJECTED,       // Order rejected by exchange (Binance:REJECTED, Bybit:Rejected)

    // Fill events
    PARTIAL,        // Partially filled (Binance:PARTIALLY_FILLED, OKX:partially_filled)
    FILLED,         // Fully filled (Binance:FILLED, OKX:filled, Bybit:Filled)

    // Termination events
    CANCELED,       // Canceled by user (all venues support)
    EXPIRED,        // Expired by exchange rules (IOC/FOK timeout, Binance:EXPIRED)
    EXPIRED_STP,    // Expired due to self-trade prevention (Binance:EXPIRED_IN_MATCH)

    // Amendment events
    AMENDED,        // Order modified (Binance:REPLACED)

    // Local/connection events
    TIMEOUT,        // Local timeout waiting for response
    DISCONNECT,     // WebSocket disconnected
    RECONNECT,      // WebSocket reconnected

    // Bybit-specific
    PARTIAL_CANCELED  // Partially filled then canceled (Bybit:PartiallyFilledCanceled)
};

// =============================================================================
// Order Event (cache-line aligned, fixed-size strings)
// Sized to fit all venue formats:
//   - Binance: BTCUSDT (7), client_order_id up to 36
//   - OKX: BTC-USDT-SWAP (13), clOrdId up to 32
//   - Bybit: BTCUSDT (7), orderLinkId up to 36
//   - Kraken: XBT/USD (7)
//   - Coinbase: BTC-USD (7), client_order_id UUID (36)
//   - GateIO: BTC_USDT (8)
//   - KuCoin: BTC-USDT (8), clientOid up to 40
// =============================================================================
// Note: Keep alignment at params::tuning::ORDER_EVENT_ALIGNMENT for 192-byte size
struct alignas(params::tuning::ORDER_EVENT_ALIGNMENT) OrderEvent {
    // === Cache line 1 (64 bytes) ===
    // Identifiers
    int32_t venue_id{-1};
    EventType type{EventType::PENDING};
    int8_t  side{0};                  // 1=buy, -1=sell, 0=unknown
    int16_t error_code{0};
    char    symbol[params::buffers::ORDER_EVENT_SYMBOL_SIZE]{};       // Max: BTC-USDT-SWAP (13) + null
    char    client_order_id[params::buffers::CLIENT_ID_MAX_LENGTH]{}; // Max: Coinbase/KuCoin UUID (36) + null

    // === Cache line 2 (64 bytes) ===
    // Venue order ID
    char    venue_order_id[params::buffers::VENUE_ORDER_ID_SIZE]{};   // Exchange-assigned order ID

    // Fill data
    double  filled_qty{0.0};          // Cumulative filled quantity
    double  remaining_qty{0.0};       // Leaves qty (original - filled)
    double  avg_price{0.0};           // Cumulative quote / filled qty

    // === Cache line 3 (64 bytes) ===
    // Last fill (for partial fills)
    double  last_fill_qty{0.0};
    double  last_fill_price{0.0};
    double  commission{0.0};
    double  cumulative_quote{0.0};    // Total quote asset traded

    // Timestamps
    int64_t ts_exchange_ns{0};           // Exchange timestamp (ns)
    int64_t ts_local_cycles{0};              // Local receive timestamp (cycles)
};

static_assert(sizeof(OrderEvent) == 192, "OrderEvent should be 192 bytes (3 cache lines)");

// =============================================================================
// Ring buffer configuration
// =============================================================================
constexpr size_t RING_SIZE = params::buffers::ORDER_EVENT_RING_SIZE;  // Per-venue capacity (power of 2)

using OrderRing = spsc_ring<OrderEvent, RING_SIZE>;

// =============================================================================
// Per-venue bus state (cache-line optimized)
// =============================================================================
struct alignas(CACHE_LINE_SIZE) VenueBus {
    OrderRing ring;

    // Padding to separate ring from stats (prevent false sharing)
    char pad1_[CACHE_LINE_SIZE];

    // Stats on their own cache line (written by producer)
    alignas(CACHE_LINE_SIZE) std::atomic<uint64_t> published{0};
    std::atomic<uint64_t> dropped{0};
    std::atomic<size_t> publisher_thread{0};

    // Padding to prevent false sharing with next VenueBus in array
    char pad2_[CACHE_LINE_SIZE - sizeof(std::atomic<uint64_t>) * 2 - sizeof(std::atomic<size_t>)];
};

// =============================================================================
// Callback type
// =============================================================================
using OrderEventCallback = void(*)(const OrderEvent& ev, void* user);

// =============================================================================
// Helper: Copy string to fixed buffer
// =============================================================================

// Fast path: known length (avoids strlen)
inline void copy_str_n(const char* src, size_t src_len, char* dst, size_t dst_size) {
    if (!dst || dst_size == 0) [[unlikely]] return;
    size_t len = src_len < dst_size ? src_len : dst_size - 1;
    std::memcpy(dst, src, len);
    dst[len] = '\0';
}

// String_view version (already has length, no strlen needed)
inline void copy_str(std::string_view src, char* dst, size_t dst_size) {
    copy_str_n(src.data(), src.size(), dst, dst_size);
}

// C-string version (needs strlen - use sparingly)
inline void copy_str(const char* src, char* dst, size_t dst_size) {
    if (!src || !dst || dst_size == 0) [[unlikely]] return;
    size_t len = std::strlen(src);
    if (len >= dst_size) len = dst_size - 1;
    std::memcpy(dst, src, len);
    dst[len] = '\0';
}

// =============================================================================
// Venue-specific status parsing
// Maps native exchange status strings to unified EventType
// =============================================================================
namespace status {

// Binance: NEW, PARTIALLY_FILLED, FILLED, CANCELED, REJECTED, EXPIRED, EXPIRED_IN_MATCH
inline EventType from_binance(const char* status) {
    if (!status) return EventType::PENDING;
    switch (status[0]) {
        case 'N': return EventType::ACKED;           // NEW
        case 'P': return EventType::PARTIAL;         // PARTIALLY_FILLED
        case 'F': return EventType::FILLED;          // FILLED
        case 'C': return EventType::CANCELED;        // CANCELED
        case 'R': return EventType::REJECTED;        // REJECTED
        case 'E':
            if (status[7] == 'I') return EventType::EXPIRED_STP;  // EXPIRED_IN_MATCH
            return EventType::EXPIRED;               // EXPIRED
        default: return EventType::PENDING;
    }
}

// OKX: live, canceled, partially_filled, filled
inline EventType from_okx(const char* state) {
    if (!state) return EventType::PENDING;
    switch (state[0]) {
        case 'l': return EventType::ACKED;           // live
        case 'c': return EventType::CANCELED;        // canceled
        case 'p': return EventType::PARTIAL;         // partially_filled
        case 'f': return EventType::FILLED;          // filled
        default: return EventType::PENDING;
    }
}

// Kraken: pending, open, closed, canceled, expired
inline EventType from_kraken(const char* status) {
    if (!status) return EventType::PENDING;
    switch (status[0]) {
        case 'p': return EventType::PENDING;         // pending
        case 'o': return EventType::ACKED;           // open
        case 'c':
            if (status[1] == 'l') return EventType::FILLED;   // closed
            return EventType::CANCELED;              // canceled
        case 'e': return EventType::EXPIRED;         // expired
        default: return EventType::PENDING;
    }
}

// Bybit: New, PartiallyFilled, Filled, Cancelled, Rejected, PartiallyFilledCanceled
inline EventType from_bybit(const char* status) {
    if (!status) return EventType::PENDING;
    switch (status[0]) {
        case 'N': return EventType::ACKED;           // New
        case 'P':
            // PartiallyFilled[15] = '\0', PartiallyFilledCanceled[15] = 'C'
            if (status[15] == 'C') return EventType::PARTIAL_CANCELED;  // PartiallyFilledCanceled
            return EventType::PARTIAL;               // PartiallyFilled
        case 'F': return EventType::FILLED;          // Filled
        case 'C': return EventType::CANCELED;        // Cancelled
        case 'R': return EventType::REJECTED;        // Rejected
        default: return EventType::PENDING;
    }
}

// Coinbase: PENDING, OPEN, FILLED, CANCELLED, EXPIRED, FAILED
inline EventType from_coinbase(const char* status) {
    if (!status) return EventType::PENDING;
    switch (status[0]) {
        case 'P': return EventType::PENDING;         // PENDING
        case 'O': return EventType::ACKED;           // OPEN
        case 'F':
            if (status[1] == 'I') return EventType::FILLED;   // FILLED
            return EventType::REJECTED;              // FAILED
        case 'C': return EventType::CANCELED;        // CANCELLED
        case 'E': return EventType::EXPIRED;         // EXPIRED
        default: return EventType::PENDING;
    }
}

// GateIO: open, closed, cancelled
inline EventType from_gateio(const char* status) {
    if (!status) return EventType::PENDING;
    switch (status[0]) {
        case 'o': return EventType::ACKED;           // open
        case 'c':
            if (status[1] == 'l') return EventType::FILLED;   // closed
            return EventType::CANCELED;              // cancelled
        default: return EventType::PENDING;
    }
}

// KuCoin: active, done, canceled
inline EventType from_kucoin(const char* status) {
    if (!status) return EventType::PENDING;
    switch (status[0]) {
        case 'a': return EventType::ACKED;           // active
        case 'd': return EventType::FILLED;          // done
        case 'c': return EventType::CANCELED;        // canceled
        default: return EventType::PENDING;
    }
}

// Generic by venue_id
inline EventType from_venue(int32_t venue_id, const char* status) {
    switch (venue_id) {
        case VENUE_BINANCE:  return from_binance(status);
        case VENUE_OKX:      return from_okx(status);
        case VENUE_KRAKEN:   return from_kraken(status);
        case VENUE_BYBIT:    return from_bybit(status);
        case VENUE_COINBASE: return from_coinbase(status);
        case VENUE_GATEIO:   return from_gateio(status);
        case VENUE_KUCOIN:   return from_kucoin(status);
        default:             return EventType::PENDING;
    }
}

}  // namespace status

// =============================================================================
// Order Type parsing (venue-specific → normalized)
// =============================================================================
namespace order_type {

// Binance: MARKET, LIMIT, LIMIT_MAKER, STOP_LOSS, STOP_LOSS_LIMIT, TAKE_PROFIT, TAKE_PROFIT_LIMIT
inline OrderType from_binance(const char* type) {
    if (!type) return OrderType::UNKNOWN;
    switch (type[0]) {
        case 'M': return OrderType::MARKET;           // MARKET
        case 'L':
            if (type[5] == 'M') return OrderType::LIMIT_MAKER;  // LIMIT_MAKER
            return OrderType::LIMIT;                  // LIMIT
        case 'S':
            if (type[5] == 'L') return OrderType::STOP_LOSS;    // STOP_LOSS
            return OrderType::STOP_LOSS_LIMIT;        // STOP_LOSS_LIMIT
        case 'T':
            if (type[12] == 'L') return OrderType::TAKE_PROFIT_LIMIT;  // TAKE_PROFIT_LIMIT
            return OrderType::TAKE_PROFIT;            // TAKE_PROFIT
        default: return OrderType::UNKNOWN;
    }
}

// OKX: market, limit, post_only, fok, ioc, optimal_limit_ioc
inline OrderType from_okx(const char* ordType) {
    if (!ordType) return OrderType::UNKNOWN;
    switch (ordType[0]) {
        case 'm': return OrderType::MARKET;           // market
        case 'l': return OrderType::LIMIT;            // limit
        case 'p': return OrderType::POST_ONLY;        // post_only
        case 'f': return OrderType::LIMIT;            // fok (uses TIF)
        case 'i': return OrderType::LIMIT;            // ioc (uses TIF)
        case 'o': return OrderType::LIMIT;            // optimal_limit_ioc
        default: return OrderType::UNKNOWN;
    }
}

// Kraken: market, limit, stop-loss, take-profit, stop-loss-limit, take-profit-limit, iceberg
inline OrderType from_kraken(const char* ordertype) {
    if (!ordertype) return OrderType::UNKNOWN;
    switch (ordertype[0]) {
        case 'm': return OrderType::MARKET;           // market
        case 'l': return OrderType::LIMIT;            // limit
        case 's': return OrderType::STOP_LOSS;        // stop-loss / stop-loss-limit
        case 't': return OrderType::TAKE_PROFIT;      // take-profit / take-profit-limit
        case 'i': return OrderType::ICEBERG;          // iceberg
        default: return OrderType::UNKNOWN;
    }
}

// Bybit: Market, Limit, Stop, TakeProfit, TrailingStop, PostOnly
inline OrderType from_bybit(const char* orderType) {
    if (!orderType) return OrderType::UNKNOWN;
    switch (orderType[0]) {
        case 'M': return OrderType::MARKET;           // Market
        case 'L': return OrderType::LIMIT;            // Limit
        case 'S': return OrderType::STOP;             // Stop
        case 'T':
            if (orderType[1] == 'a') return OrderType::TAKE_PROFIT;     // TakeProfit
            return OrderType::TRAILING_STOP;          // TrailingStop
        case 'P': return OrderType::POST_ONLY;        // PostOnly
        default: return OrderType::UNKNOWN;
    }
}

// Coinbase: MARKET, LIMIT, STOP, STOP_LIMIT, BRACKET
inline OrderType from_coinbase(const char* order_type) {
    if (!order_type) return OrderType::UNKNOWN;
    switch (order_type[0]) {
        case 'M': return OrderType::MARKET;           // MARKET
        case 'L': return OrderType::LIMIT;            // LIMIT
        case 'S':
            if (order_type[5] == 'L') return OrderType::STOP_LOSS_LIMIT;  // STOP_LIMIT
            return OrderType::STOP;                   // STOP
        case 'B': return OrderType::BRACKET;          // BRACKET
        default: return OrderType::UNKNOWN;
    }
}

// GateIO: limit, market, iceberg
inline OrderType from_gateio(const char* type) {
    if (!type) return OrderType::UNKNOWN;
    switch (type[0]) {
        case 'l': return OrderType::LIMIT;            // limit
        case 'm': return OrderType::MARKET;           // market
        case 'i': return OrderType::ICEBERG;          // iceberg
        default: return OrderType::UNKNOWN;
    }
}

// KuCoin: limit, market, limit_stop, market_stop
inline OrderType from_kucoin(const char* type) {
    if (!type) return OrderType::UNKNOWN;
    switch (type[0]) {
        case 'l':
            if (type[5] == '_') return OrderType::STOP_LOSS_LIMIT;  // limit_stop
            return OrderType::LIMIT;                  // limit
        case 'm':
            if (type[6] == '_') return OrderType::STOP;  // market_stop
            return OrderType::MARKET;                 // market
        default: return OrderType::UNKNOWN;
    }
}

// Generic by venue_id
inline OrderType from_venue(int32_t venue_id, const char* type) {
    switch (venue_id) {
        case VENUE_BINANCE:  return from_binance(type);
        case VENUE_OKX:      return from_okx(type);
        case VENUE_KRAKEN:   return from_kraken(type);
        case VENUE_BYBIT:    return from_bybit(type);
        case VENUE_COINBASE: return from_coinbase(type);
        case VENUE_GATEIO:   return from_gateio(type);
        case VENUE_KUCOIN:   return from_kucoin(type);
        default:             return OrderType::UNKNOWN;
    }
}

}  // namespace order_type

// =============================================================================
// Time in Force parsing (venue-specific → normalized)
// =============================================================================
namespace time_in_force {

// Binance: GTC, IOC, FOK, GTX (post-only)
inline TimeInForce from_binance(const char* tif) {
    if (!tif) return TimeInForce::GTC;
    switch (tif[0]) {
        case 'G':
            if (tif[2] == 'C') return TimeInForce::GTC;   // GTC
            return TimeInForce::GTX;                       // GTX
        case 'I': return TimeInForce::IOC;                // IOC
        case 'F': return TimeInForce::FOK;                // FOK
        default: return TimeInForce::GTC;
    }
}

// OKX: (embedded in ordType or separate)
inline TimeInForce from_okx(const char* tif) {
    if (!tif) return TimeInForce::GTC;
    // OKX uses ordType for IOC/FOK, but also supports:
    // cross-order: "post_only", immediate: "ioc", all-or-none: "fok"
    switch (tif[0]) {
        case 'i': return TimeInForce::IOC;                // ioc
        case 'f': return TimeInForce::FOK;                // fok
        case 'p': return TimeInForce::GTX;                // post_only (maker only)
        default: return TimeInForce::GTC;
    }
}

// Kraken: GTC, IOC, GTD
inline TimeInForce from_kraken(const char* tif) {
    if (!tif) return TimeInForce::GTC;
    switch (tif[0]) {
        case 'G':
            if (tif[2] == 'C') return TimeInForce::GTC;   // GTC
            return TimeInForce::GTD;                       // GTD
        case 'I': return TimeInForce::IOC;                // IOC
        default: return TimeInForce::GTC;
    }
}

// Bybit: GTC, IOC, FOK, PostOnly, RPI
inline TimeInForce from_bybit(const char* timeInForce) {
    if (!timeInForce) return TimeInForce::GTC;
    switch (timeInForce[0]) {
        case 'G': return TimeInForce::GTC;                // GTC
        case 'I': return TimeInForce::IOC;                // IOC
        case 'F': return TimeInForce::FOK;                // FOK
        case 'P': return TimeInForce::GTX;                // PostOnly
        case 'R': return TimeInForce::RPI;                // RPI (Retail Price Improvement)
        default: return TimeInForce::GTC;
    }
}

// Coinbase: GTC, GTD, IOC, FOK
inline TimeInForce from_coinbase(const char* time_in_force) {
    if (!time_in_force) return TimeInForce::GTC;
    switch (time_in_force[0]) {
        case 'G':
            if (time_in_force[2] == 'C') return TimeInForce::GTC;   // GTC
            return TimeInForce::GTD;                       // GTD
        case 'I': return TimeInForce::IOC;                // IOC
        case 'F': return TimeInForce::FOK;                // FOK
        default: return TimeInForce::GTC;
    }
}

// GateIO: gtc, ioc, poc (pending or cancel = maker only), fok
inline TimeInForce from_gateio(const char* tif) {
    if (!tif) return TimeInForce::GTC;
    switch (tif[0]) {
        case 'g': return TimeInForce::GTC;                // gtc
        case 'i': return TimeInForce::IOC;                // ioc
        case 'p': return TimeInForce::GTX;                // poc (post-only)
        case 'f': return TimeInForce::FOK;                // fok
        default: return TimeInForce::GTC;
    }
}

// KuCoin: GTC, GTT, IOC, FOK
inline TimeInForce from_kucoin(const char* timeInForce) {
    if (!timeInForce) return TimeInForce::GTC;
    switch (timeInForce[0]) {
        case 'G':
            if (timeInForce[2] == 'C') return TimeInForce::GTC;   // GTC
            return TimeInForce::GTT;                       // GTT (cancel after N seconds)
        case 'I': return TimeInForce::IOC;                // IOC
        case 'F': return TimeInForce::FOK;                // FOK
        default: return TimeInForce::GTC;
    }
}

// Generic by venue_id
inline TimeInForce from_venue(int32_t venue_id, const char* tif) {
    switch (venue_id) {
        case VENUE_BINANCE:  return from_binance(tif);
        case VENUE_OKX:      return from_okx(tif);
        case VENUE_KRAKEN:   return from_kraken(tif);
        case VENUE_BYBIT:    return from_bybit(tif);
        case VENUE_COINBASE: return from_coinbase(tif);
        case VENUE_GATEIO:   return from_gateio(tif);
        case VENUE_KUCOIN:   return from_kucoin(tif);
        default:             return TimeInForce::GTC;
    }
}

}  // namespace time_in_force

// =============================================================================
// Side parsing (venue-specific → normalized)
// =============================================================================
namespace side {

// Binance: BUY, SELL
inline Side from_binance(const char* side) {
    if (!side) return Side::UNKNOWN;
    return (side[0] == 'B') ? Side::BUY : Side::SELL;
}

// OKX: buy, sell
inline Side from_okx(const char* side) {
    if (!side) return Side::UNKNOWN;
    return (side[0] == 'b') ? Side::BUY : Side::SELL;
}

// Kraken: buy, sell
inline Side from_kraken(const char* side) {
    if (!side) return Side::UNKNOWN;
    return (side[0] == 'b') ? Side::BUY : Side::SELL;
}

// Bybit: Buy, Sell
inline Side from_bybit(const char* side) {
    if (!side) return Side::UNKNOWN;
    return (side[0] == 'B') ? Side::BUY : Side::SELL;
}

// Coinbase: BUY, SELL
inline Side from_coinbase(const char* side) {
    if (!side) return Side::UNKNOWN;
    return (side[0] == 'B') ? Side::BUY : Side::SELL;
}

// GateIO: buy, sell
inline Side from_gateio(const char* side) {
    if (!side) return Side::UNKNOWN;
    return (side[0] == 'b') ? Side::BUY : Side::SELL;
}

// KuCoin: buy, sell
inline Side from_kucoin(const char* side) {
    if (!side) return Side::UNKNOWN;
    return (side[0] == 'b') ? Side::BUY : Side::SELL;
}

// Generic by venue_id
inline Side from_venue(int32_t venue_id, const char* side) {
    switch (venue_id) {
        case VENUE_BINANCE:  return from_binance(side);
        case VENUE_OKX:      return from_okx(side);
        case VENUE_KRAKEN:   return from_kraken(side);
        case VENUE_BYBIT:    return from_bybit(side);
        case VENUE_COINBASE: return from_coinbase(side);
        case VENUE_GATEIO:   return from_gateio(side);
        case VENUE_KUCOIN:   return from_kucoin(side);
        default:             return Side::UNKNOWN;
    }
}

// Convert Side enum to int8_t for OrderEvent.side field
inline int8_t to_int8(Side s) {
    return static_cast<int8_t>(s);
}

}  // namespace side

// =============================================================================
// to_string() functions for logging/debugging
// =============================================================================
namespace str {

inline const char* venue(int32_t v) {
    switch (v) {
        case VENUE_BINANCE:  return "binance";
        case VENUE_OKX:      return "okx";
        case VENUE_KRAKEN:   return "kraken";
        case VENUE_BYBIT:    return "bybit";
        case VENUE_COINBASE: return "coinbase";
        case VENUE_GATEIO:   return "gateio";
        case VENUE_KUCOIN:   return "kucoin";
        default:             return "unknown";
    }
}

inline const char* event_type(EventType t) {
    switch (t) {
        case EventType::PENDING:          return "PENDING";
        case EventType::ACKED:            return "ACKED";
        case EventType::REJECTED:         return "REJECTED";
        case EventType::PARTIAL:          return "PARTIAL";
        case EventType::FILLED:           return "FILLED";
        case EventType::CANCELED:         return "CANCELED";
        case EventType::EXPIRED:          return "EXPIRED";
        case EventType::EXPIRED_STP:      return "EXPIRED_STP";
        case EventType::AMENDED:          return "AMENDED";
        case EventType::TIMEOUT:          return "TIMEOUT";
        case EventType::DISCONNECT:       return "DISCONNECT";
        case EventType::RECONNECT:        return "RECONNECT";
        case EventType::PARTIAL_CANCELED: return "PARTIAL_CANCELED";
        default:                          return "UNKNOWN";
    }
}

inline const char* order_type(OrderType t) {
    switch (t) {
        case OrderType::MARKET:           return "MARKET";
        case OrderType::LIMIT:            return "LIMIT";
        case OrderType::LIMIT_MAKER:      return "LIMIT_MAKER";
        case OrderType::POST_ONLY:        return "POST_ONLY";
        case OrderType::STOP_LOSS:        return "STOP_LOSS";
        case OrderType::STOP_LOSS_LIMIT:  return "STOP_LOSS_LIMIT";
        case OrderType::TAKE_PROFIT:      return "TAKE_PROFIT";
        case OrderType::TAKE_PROFIT_LIMIT:return "TAKE_PROFIT_LIMIT";
        case OrderType::STOP:             return "STOP";
        case OrderType::TRAILING_STOP:    return "TRAILING_STOP";
        case OrderType::ICEBERG:          return "ICEBERG";
        case OrderType::TWAP:             return "TWAP";
        case OrderType::OCO:              return "OCO";
        case OrderType::BRACKET:          return "BRACKET";
        case OrderType::UNKNOWN:          return "UNKNOWN";
        default:                          return "UNKNOWN";
    }
}

inline const char* time_in_force(TimeInForce t) {
    switch (t) {
        case TimeInForce::GTC:     return "GTC";
        case TimeInForce::IOC:     return "IOC";
        case TimeInForce::FOK:     return "FOK";
        case TimeInForce::GTD:     return "GTD";
        case TimeInForce::GTT:     return "GTT";
        case TimeInForce::GTX:     return "GTX";
        case TimeInForce::DAY:     return "DAY";
        case TimeInForce::RPI:     return "RPI";
        case TimeInForce::UNKNOWN: return "UNKNOWN";
        default:                   return "UNKNOWN";
    }
}

inline const char* side(Side s) {
    switch (s) {
        case Side::BUY:     return "BUY";
        case Side::SELL:    return "SELL";
        case Side::UNKNOWN: return "UNKNOWN";
        default:            return "UNKNOWN";
    }
}

inline const char* side_short(int8_t s) {
    return s > 0 ? "B" : (s < 0 ? "S" : "?");
}

inline const char* exec_type(ExecType t) {
    switch (t) {
        case ExecType::NEW:              return "NEW";
        case ExecType::CANCELED:         return "CANCELED";
        case ExecType::REPLACED:         return "REPLACED";
        case ExecType::REJECTED:         return "REJECTED";
        case ExecType::TRADE:            return "TRADE";
        case ExecType::EXPIRED:          return "EXPIRED";
        case ExecType::TRADE_PREVENTION: return "TRADE_PREVENTION";
        default:                         return "UNKNOWN";
    }
}

inline const char* stp_mode(STPMode m) {
    switch (m) {
        case STPMode::NONE:         return "NONE";
        case STPMode::EXPIRE_MAKER: return "EXPIRE_MAKER";
        case STPMode::EXPIRE_TAKER: return "EXPIRE_TAKER";
        case STPMode::EXPIRE_BOTH:  return "EXPIRE_BOTH";
        case STPMode::DECREMENT:    return "DECREMENT";
        case STPMode::CB_INCREMENT: return "CB_INCREMENT";
        case STPMode::CB_DECREMENT: return "CB_DECREMENT";
        default:                    return "UNKNOWN";
    }
}

inline const char* trigger_type(TriggerType t) {
    switch (t) {
        case TriggerType::LAST_PRICE:  return "LAST";
        case TriggerType::MARK_PRICE:  return "MARK";
        case TriggerType::INDEX_PRICE: return "INDEX";
        default:                       return "UNKNOWN";
    }
}

}  // namespace str

// =============================================================================
// Fee Utilities
// Fees must come from API/websocket messages - no hardcoded values
// =============================================================================
namespace fee {

/**
 * Calculate commission from fee rate in basis points.
 * Use when you have the fee rate from the API.
 * @param price      Fill price
 * @param qty        Fill quantity
 * @param fee_bps    Fee rate in basis points (1 bp = 0.01%)
 * @return Commission in quote currency
 */
inline double calculate(double price, double qty, double fee_bps) {
    return price * qty * (fee_bps / params::tuning::BPS_SCALE);
}

}  // namespace fee

}  // namespace order_bus
