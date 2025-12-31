/**
 * burst_unwind_executor.cpp - Advanced Position Unwinding Implementation
 *
 * Key Design Decisions:
 * ============================================================================
 * 1. Mode Selection: Based on academic research (NBER w26706), we prioritize
 *    speed over cost optimization. The longer we wait, the worse the adverse
 *    price movement becomes.
 *
 * 2. Order Types:
 *    - IMMEDIATE mode → Market order (guaranteed fill)
 *    - AGGRESSIVE_IOC → IOC at mid + spread (fast with some protection)
 *    - COMPLETE_CYCLE → IOC at original expected price
 *    - Others → IOC with tighter limits
 *
 * 3. Urgency Escalation: Time-based escalation ensures we don't get stuck.
 *    Default: Normal → High after 500ms → Critical after 2s
 *
 * 4. Lock-Free Design: Uses atomics for state, SPSC queues for async.
 */

#include "burst_unwind_executor.h"
#include "triangle_burst_executor.h"
#include "depth_simulator.h"
#include "order_executor.h"
#include "infra/tsc_timer.h"
#include "core/utils/ringbuffer.h"
#include "adapters/order_event_bus/order_state_store.h"

#include <atomic>
#include <array>
#include <cstring>
#include <cmath>
#include <thread>

#ifdef __linux__
#include <pthread.h>
#include <sched.h>
#endif

#ifdef __APPLE__
#include <pthread.h>
#endif

// =============================================================================
// Platform Utilities
// =============================================================================

namespace {

inline void cpu_relax() {
#if defined(__x86_64__) || defined(_M_X64)
    _mm_pause();
#elif defined(__aarch64__)
    asm volatile("yield" ::: "memory");
#else
    std::this_thread::yield();
#endif
}

#ifdef __linux__
void pin_to_core(int core) {
    if (core < 0) return;
    cpu_set_t cpuset;
    CPU_ZERO(&cpuset);
    CPU_SET(core, &cpuset);
    pthread_setaffinity_np(pthread_self(), sizeof(cpu_set_t), &cpuset);
}
#elif defined(__APPLE__)
void pin_to_core(int) {
    // macOS doesn't support direct pinning
}
#else
void pin_to_core(int) {}
#endif

}  // namespace

// =============================================================================
// Constants
// =============================================================================

namespace {

// Default timing thresholds (nanoseconds)
constexpr uint64_t DEFAULT_URGENT_AFTER_NS = 500'000'000;      // 500ms
constexpr uint64_t DEFAULT_CRITICAL_AFTER_NS = 2'000'000'000;  // 2s
constexpr uint64_t DEFAULT_ORDER_TIMEOUT_NS = 5'000'000'000;   // 5s

// Default slippage tolerances (basis points)
constexpr double DEFAULT_SLIPPAGE_LOW_BPS = 10.0;
constexpr double DEFAULT_SLIPPAGE_NORMAL_BPS = 25.0;
constexpr double DEFAULT_SLIPPAGE_HIGH_BPS = 50.0;
constexpr double DEFAULT_SLIPPAGE_CRITICAL_BPS = 0.0;  // Accept any

// Slicing defaults
constexpr double DEFAULT_SLICE_THRESHOLD_PCT = 10.0;  // 10% of top-of-book
constexpr int DEFAULT_MAX_SLICES = 4;

// Queue sizes
constexpr size_t ASYNC_QUEUE_SIZE = 32;
constexpr size_t RESULT_QUEUE_SIZE = 32;

}  // namespace

// =============================================================================
// Global State
// =============================================================================

namespace {

// Configuration
static unwind_config_t g_config;
static std::atomic<bool> g_initialized{false};
static std::atomic<bool> g_running{false};

// Async execution
struct AsyncUnwindRequest {
    unwind_request_t request;
    uint64_t unwind_id;
    std::atomic<int> status;  // 0=pending, 1=executing, 2=done, -1=cancelled
};

static std::array<AsyncUnwindRequest, ASYNC_QUEUE_SIZE> g_async_slots;
static std::atomic<uint64_t> g_next_unwind_id{1};

// Results for polling
struct AsyncUnwindResult {
    uint64_t unwind_id;
    unwind_result_t result;
};
static spsc_ring<AsyncUnwindResult, RESULT_QUEUE_SIZE> g_result_queue;

// Executor thread
static std::thread g_executor_thread;

// Statistics (cache-line aligned)
#if defined(__aarch64__) && defined(__APPLE__)
constexpr size_t CACHE_LINE = 128;
#else
constexpr size_t CACHE_LINE = 64;
#endif

struct alignas(CACHE_LINE) UnwindStats {
    std::atomic<uint64_t> total_unwinds{0};
    std::atomic<uint64_t> successful_unwinds{0};
    std::atomic<uint64_t> failed_unwinds{0};
    std::atomic<uint64_t> partial_unwinds{0};

    std::atomic<uint64_t> mode_counts[UNWIND_MODE_COUNT]{};

    std::atomic<int64_t> total_cost_micros{0};
    std::atomic<int64_t> total_slippage_x100{0};
    std::atomic<int64_t> worst_slippage_x100{0};
    std::atomic<int64_t> best_slippage_x100{INT64_MAX};

    std::atomic<uint64_t> total_execution_ns{0};
    std::atomic<uint64_t> min_execution_ns{UINT64_MAX};
    std::atomic<uint64_t> max_execution_ns{0};
    std::atomic<uint64_t> sample_count{0};

    std::atomic<uint64_t> full_fills{0};
    std::atomic<uint64_t> partial_fills{0};
    std::atomic<uint64_t> no_fills{0};
};
static UnwindStats g_stats;

// Send order callback (set by burst_executor or externally)
typedef int (*send_order_fn)(int venue_id, const char* symbol, int8_t side,
                              double qty, double price, const char* client_order_id);
static send_order_fn g_send_order_fn = nullptr;

// Venue stream for order execution (set during init)
static venue_stream_t* g_venue_streams[16] = {};  // Max 16 venues

// Price callback for getting current bid/ask
typedef int (*get_price_fn)(int venue_id, const char* symbol, double* bid, double* ask);
static get_price_fn g_get_price_fn = nullptr;

// Symbol mapping for currency pairs
typedef int (*get_symbol_fn)(int venue_id, int from_ccy, int to_ccy, char* out_symbol, int* out_inverted);
static get_symbol_fn g_get_symbol_fn = nullptr;

// Active order tracking
struct ActiveOrder {
    char client_order_id[UNWIND_ORDER_ID_LEN];
    uint64_t submit_ts_ns;
    int32_t venue_id;
    double requested_qty;
    std::atomic<bool> completed{false};
    std::atomic<double> filled_qty{0.0};
    std::atomic<double> fill_price{0.0};
    std::atomic<int> status{0};  // order_bus::OrderStatus
};
static std::array<ActiveOrder, ASYNC_QUEUE_SIZE> g_active_orders;

}  // namespace

// =============================================================================
// Order ID Generation
// =============================================================================

namespace {

static std::atomic<uint32_t> g_order_seq{0};

static constexpr char HEX[16] = {
    '0','1','2','3','4','5','6','7','8','9','A','B','C','D','E','F'
};

[[gnu::always_inline]]
inline void u32_to_hex(uint32_t v, char* out) {
    out[0] = HEX[(v >> 28) & 0xF];
    out[1] = HEX[(v >> 24) & 0xF];
    out[2] = HEX[(v >> 20) & 0xF];
    out[3] = HEX[(v >> 16) & 0xF];
    out[4] = HEX[(v >> 12) & 0xF];
    out[5] = HEX[(v >> 8) & 0xF];
    out[6] = HEX[(v >> 4) & 0xF];
    out[7] = HEX[v & 0xF];
}

// Format: "UW_IIIIIIII_SSSSSSSS" (UW = UnWind, I = unwind_id, S = seq)
inline void generate_unwind_order_id(uint64_t unwind_id, char* out) {
    uint32_t seq = g_order_seq.fetch_add(1, std::memory_order_relaxed);
    out[0] = 'U';
    out[1] = 'W';
    out[2] = '_';
    u32_to_hex(static_cast<uint32_t>(unwind_id), out + 3);
    out[11] = '_';
    u32_to_hex(seq, out + 12);
    out[20] = '\0';
}

}  // namespace

// =============================================================================
// Mode Selection Logic
// =============================================================================

unwind_mode_t unwind_select_mode(
    const unwind_request_t* req,
    uint64_t elapsed_ns,
    double spread_bps,
    double position_pct)
{
    if (!req) return UNWIND_MODE_AGGRESSIVE_IOC;

    // Critical urgency → always IMMEDIATE
    if (req->urgency == UNWIND_URGENCY_CRITICAL) {
        return UNWIND_MODE_IMMEDIATE;
    }

    // Large position → consider slicing
    if (position_pct > g_config.slice_threshold_pct && g_config.max_slices > 1) {
        return UNWIND_MODE_SLICED;
    }

    // Time-based escalation
    if (elapsed_ns > g_config.critical_after_ns) {
        return UNWIND_MODE_IMMEDIATE;
    }
    if (elapsed_ns > g_config.urgent_after_ns) {
        return UNWIND_MODE_AGGRESSIVE_IOC;
    }

    // Check if COMPLETE_CYCLE is viable
    // Only if L1+L2 filled and we can complete L3
    if (g_config.enable_complete_cycle && req->legs_filled == 0x03) {
        // Both L1 and L2 filled, L3 failed
        // Check if completing L3 would still be profitable
        // (This requires price data which we'll get in execute)
        return UNWIND_MODE_COMPLETE_CYCLE;
    }

    // Check if REVERSE_PATH is preferred and viable
    if (g_config.prefer_reverse_path) {
        if (req->legs_filled == 0x01) {
            // Only L1 filled → reverse L1
            return UNWIND_MODE_REVERSE_PATH;
        }
    }

    // Wide spread → be more aggressive
    if (spread_bps > 50.0) {
        return UNWIND_MODE_AGGRESSIVE_IOC;
    }

    // Default based on urgency
    switch (req->urgency) {
        case UNWIND_URGENCY_LOW:
            return g_config.enable_best_path ? UNWIND_MODE_BEST_PATH : UNWIND_MODE_AGGRESSIVE_IOC;
        case UNWIND_URGENCY_NORMAL:
            return UNWIND_MODE_AGGRESSIVE_IOC;
        case UNWIND_URGENCY_HIGH:
            return UNWIND_MODE_AGGRESSIVE_IOC;
        default:
            return UNWIND_MODE_IMMEDIATE;
    }
}

unwind_urgency_t unwind_calculate_urgency(
    uint64_t imbalance_ts_ns,
    double adverse_move_bps,
    int spread_widened)
{
    uint64_t now = mono_ns_fast();
    uint64_t elapsed = (now > imbalance_ts_ns) ? (now - imbalance_ts_ns) : 0;

    // Critical if:
    // - More than 2 seconds elapsed
    // - Adverse move > 100 bps
    if (elapsed > g_config.critical_after_ns || adverse_move_bps > 100.0) {
        return UNWIND_URGENCY_CRITICAL;
    }

    // High if:
    // - More than 500ms elapsed
    // - Adverse move > 30 bps
    // - Spread has widened significantly
    if (elapsed > g_config.urgent_after_ns ||
        adverse_move_bps > 30.0 ||
        spread_widened) {
        return UNWIND_URGENCY_HIGH;
    }

    // Low if very recent (< 100ms) and no adverse movement
    if (elapsed < 100'000'000 && adverse_move_bps < 5.0) {
        return UNWIND_URGENCY_LOW;
    }

    return UNWIND_URGENCY_NORMAL;
}

// =============================================================================
// Core Execution Logic
// =============================================================================

namespace {

/**
 * Get the appropriate limit price based on mode and urgency.
 */
double calculate_limit_price(
    unwind_mode_t mode,
    unwind_urgency_t urgency,
    double mid_price,
    double spread,
    int is_sell)
{
    // For market orders, return 0 (no limit)
    if (mode == UNWIND_MODE_IMMEDIATE) {
        return 0.0;
    }

    // Calculate tolerance based on urgency
    double tolerance_mult = 1.0;
    switch (urgency) {
        case UNWIND_URGENCY_LOW:
            tolerance_mult = 0.5;
            break;
        case UNWIND_URGENCY_NORMAL:
            tolerance_mult = 1.0;
            break;
        case UNWIND_URGENCY_HIGH:
            tolerance_mult = 2.0;
            break;
        case UNWIND_URGENCY_CRITICAL:
            tolerance_mult = 5.0;
            break;
    }

    double tolerance = spread * tolerance_mult;

    if (is_sell) {
        // Selling: accept price down to mid - tolerance
        return mid_price - tolerance;
    } else {
        // Buying: accept price up to mid + tolerance
        return mid_price + tolerance;
    }
}

/**
 * Execute IMMEDIATE mode (market order).
 * Uses ORDER_TYPE_MARKET for fastest execution - accept any price.
 */
unwind_result_t execute_immediate(const unwind_request_t* req) {
    unwind_result_t result{};
    result.mode_used = UNWIND_MODE_IMMEDIATE;
    result.start_ts_ns = mono_ns_fast();
    result.requested_qty = req->holding_qty;
    result.n_order_ids = 0;

    // Need venue stream to execute
    if (req->venue_id < 0 || req->venue_id >= 16 || !g_venue_streams[req->venue_id]) {
        result.error_code = UNWIND_ERR_INVALID;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    venue_stream_t* venue = g_venue_streams[req->venue_id];

    // Get symbol for stuck_ccy -> target_ccy
    char symbol[32] = {};
    int inverted = 0;
    if (g_get_symbol_fn) {
        if (!g_get_symbol_fn(req->venue_id, req->stuck_ccy_idx, req->target_ccy_idx, symbol, &inverted)) {
            result.error_code = UNWIND_ERR_NO_PATH;
            result.end_ts_ns = mono_ns_fast();
            return result;
        }
    } else {
        // Fallback: use original path if available
        result.error_code = UNWIND_ERR_INVALID;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    // Get current price for reference
    double bid = 0.0, ask = 0.0;
    if (g_get_price_fn) {
        g_get_price_fn(req->venue_id, symbol, &bid, &ask);
    }
    double expected_price = inverted ? ask : bid;
    result.expected_price = expected_price;

    // Calculate order quantity
    double order_qty = req->holding_qty;
    if (inverted && expected_price > 0.0) {
        order_qty = req->holding_qty / expected_price;
    }

    // Determine side: inverted=0 -> sell (we have base), inverted=1 -> buy (we have quote)
    const char* side = inverted ? "buy" : "sell";

    // Execute market order (async for non-blocking IO)
    order_request_t order_req{};
    order_req.venue = venue;
    order_req.symbol = symbol;
    order_req.side = side;
    order_req.qty = order_qty;
    order_req.type = ORDER_TYPE_MARKET;
    order_req.plan_price = expected_price;
    order_req.max_slip_bps = 0.0;  // Accept any slippage in IMMEDIATE mode

    // Submit async, await with timeout (non-blocking IO thread handles network)
    order_handle_t* handle = order_execute_async(&order_req, nullptr, nullptr);
    if (!handle) {
        result.error_code = UNWIND_ERR_REJECTED;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    uint32_t timeout_ms = static_cast<uint32_t>(g_config.order_timeout_ns / 1000000);
    order_result_t order_res = order_await(handle, timeout_ms);
    order_free_handle(handle);

    if (order_res.rc != ORDER_OK) {
        result.error_code = UNWIND_ERR_REJECTED;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    // Record fill
    result.filled_qty = order_res.fill.size;
    result.avg_price = order_res.fill.price;
    result.first_fill_ts_ns = mono_ns_fast();
    result.last_fill_ts_ns = result.first_fill_ts_ns;
    result.n_fills = 1;
    result.n_orders = 1;

    // Calculate received amount
    double received = 0.0;
    if (inverted) {
        received = order_res.fill.size;  // We bought base, received base
    } else {
        received = order_res.fill.size * order_res.fill.price;  // We sold base, received quote
    }
    result.final_target_qty = received;

    // Calculate slippage
    if (expected_price > 0.0) {
        result.slippage_bps = order_calc_slippage_bps(expected_price, order_res.fill.price);
    }

    // Check if fully filled
    result.remaining_qty = req->holding_qty - (inverted ? received : order_res.fill.size * order_res.fill.price / req->holding_qty * req->holding_qty);
    if (result.remaining_qty < req->holding_qty * 0.001) {
        result.remaining_qty = 0.0;
    }

    result.success = (result.filled_qty > 0.0);
    result.error_code = result.success ? UNWIND_OK : UNWIND_ERR_NO_FILL;
    result.end_ts_ns = mono_ns_fast();

    return result;
}

/**
 * Execute AGGRESSIVE_IOC mode.
 * Uses IOC at mid + 2*spread for fast execution with some price protection.
 */
unwind_result_t execute_aggressive_ioc(const unwind_request_t* req) {
    unwind_result_t result{};
    result.mode_used = UNWIND_MODE_AGGRESSIVE_IOC;
    result.start_ts_ns = mono_ns_fast();
    result.requested_qty = req->holding_qty;
    result.n_order_ids = 0;

    // Need venue stream to execute
    if (req->venue_id < 0 || req->venue_id >= 16 || !g_venue_streams[req->venue_id]) {
        result.error_code = UNWIND_ERR_INVALID;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    venue_stream_t* venue = g_venue_streams[req->venue_id];

    // Get symbol for stuck_ccy -> target_ccy
    char symbol[32] = {};
    int inverted = 0;
    if (g_get_symbol_fn) {
        if (!g_get_symbol_fn(req->venue_id, req->stuck_ccy_idx, req->target_ccy_idx, symbol, &inverted)) {
            result.error_code = UNWIND_ERR_NO_PATH;
            result.end_ts_ns = mono_ns_fast();
            return result;
        }
    } else {
        result.error_code = UNWIND_ERR_INVALID;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    // Get current price
    double bid = 0.0, ask = 0.0;
    if (!g_get_price_fn || !g_get_price_fn(req->venue_id, symbol, &bid, &ask)) {
        result.error_code = UNWIND_ERR_NO_QUOTE;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    if (bid <= 0.0 || ask <= 0.0) {
        result.error_code = UNWIND_ERR_NO_QUOTE;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    double mid = (bid + ask) / 2.0;
    double spread = ask - bid;
    double expected_price = inverted ? ask : bid;
    result.expected_price = expected_price;

    // Calculate aggressive limit price: mid + 2*spread in our direction
    double limit_price = calculate_limit_price(
        UNWIND_MODE_AGGRESSIVE_IOC,
        req->urgency,
        mid,
        spread,
        !inverted  // is_sell = !inverted
    );

    // Calculate order quantity
    double order_qty = req->holding_qty;
    if (inverted && expected_price > 0.0) {
        order_qty = req->holding_qty / expected_price;
    }

    // Determine side
    const char* side = inverted ? "buy" : "sell";

    // Execute IOC order (async for non-blocking IO)
    order_request_t order_req{};
    order_req.venue = venue;
    order_req.symbol = symbol;
    order_req.side = side;
    order_req.qty = order_qty;
    order_req.price = limit_price;
    order_req.type = ORDER_TYPE_IOC;
    order_req.plan_price = expected_price;

    // Calculate max slippage based on urgency
    double max_slip = g_config.slippage_normal_bps;
    switch (req->urgency) {
        case UNWIND_URGENCY_LOW:
            max_slip = g_config.slippage_low_bps;
            break;
        case UNWIND_URGENCY_HIGH:
            max_slip = g_config.slippage_high_bps;
            break;
        case UNWIND_URGENCY_CRITICAL:
            max_slip = g_config.slippage_critical_bps;
            break;
        default:
            break;
    }
    order_req.max_slip_bps = max_slip;

    // Submit async, await with timeout (non-blocking IO thread handles network)
    order_handle_t* handle = order_execute_async(&order_req, nullptr, nullptr);
    if (!handle) {
        result.error_code = UNWIND_ERR_REJECTED;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    uint32_t timeout_ms = static_cast<uint32_t>(g_config.order_timeout_ns / 1000000);
    order_result_t order_res = order_await(handle, timeout_ms);
    order_free_handle(handle);
    result.n_orders = 1;

    if (order_res.rc != ORDER_OK) {
        // IOC may have partial fill
        if (order_res.fill.size > 0.0) {
            result.filled_qty = order_res.fill.size;
            result.avg_price = order_res.fill.price;
            result.n_fills = 1;
        }

        // If no fill at all, might need to retry with more aggressive price
        if (result.filled_qty <= 0.0) {
            result.error_code = UNWIND_ERR_NO_FILL;
            result.end_ts_ns = mono_ns_fast();
            return result;
        }

        result.error_code = UNWIND_ERR_PARTIAL;
    } else {
        result.filled_qty = order_res.fill.size;
        result.avg_price = order_res.fill.price;
        result.n_fills = 1;
        result.error_code = UNWIND_OK;
    }

    result.first_fill_ts_ns = mono_ns_fast();
    result.last_fill_ts_ns = result.first_fill_ts_ns;

    // Calculate received amount
    double received = inverted ?
        order_res.fill.size :
        order_res.fill.size * order_res.fill.price;
    result.final_target_qty = received;

    // Calculate slippage
    if (expected_price > 0.0) {
        result.slippage_bps = order_calc_slippage_bps(expected_price, order_res.fill.price);
    }

    // Calculate remaining
    double filled_in_stuck_terms = inverted ?
        result.filled_qty * result.avg_price :
        result.filled_qty;
    result.remaining_qty = req->holding_qty - filled_in_stuck_terms;
    if (result.remaining_qty < req->holding_qty * 0.001) {
        result.remaining_qty = 0.0;
    }

    result.success = (result.remaining_qty <= 0.0);
    result.end_ts_ns = mono_ns_fast();

    return result;
}

/**
 * Execute COMPLETE_CYCLE mode.
 * Attempts to complete the original triangle by executing the failed L3.
 * This mode tries to preserve the original arbitrage profit by completing
 * the triangle at the expected price.
 */
unwind_result_t execute_complete_cycle(const unwind_request_t* req) {
    unwind_result_t result{};
    result.mode_used = UNWIND_MODE_COMPLETE_CYCLE;
    result.start_ts_ns = mono_ns_fast();
    result.requested_qty = req->holding_qty;
    result.n_order_ids = 0;

    // Only valid if L1 and L2 are filled but L3 is not
    if (req->legs_filled != 0x03) {
        // Not a L1+L2 filled, L3 failed scenario
        // Fall back to AGGRESSIVE_IOC
        return execute_aggressive_ioc(req);
    }

    // Need venue stream
    if (req->venue_id < 0 || req->venue_id >= 16 || !g_venue_streams[req->venue_id]) {
        result.error_code = UNWIND_ERR_INVALID;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    venue_stream_t* venue = g_venue_streams[req->venue_id];

    // For L3: end_ccy -> start_ccy (completing the triangle)
    // We're holding end_ccy, want to convert back to start_ccy
    int from_ccy = req->original_path[2];  // end
    int to_ccy = req->original_path[3];    // start (same as [0])

    char symbol[32] = {};
    int inverted = 0;
    if (!g_get_symbol_fn ||
        !g_get_symbol_fn(req->venue_id, from_ccy, to_ccy, symbol, &inverted)) {
        // Can't find L3 symbol, fall back
        return execute_aggressive_ioc(req);
    }

    // Get current price
    double bid = 0.0, ask = 0.0;
    if (!g_get_price_fn || !g_get_price_fn(req->venue_id, symbol, &bid, &ask)) {
        return execute_aggressive_ioc(req);
    }

    if (bid <= 0.0 || ask <= 0.0) {
        return execute_aggressive_ioc(req);
    }

    double expected_price = inverted ? ask : bid;
    result.expected_price = expected_price;

    // Calculate what L3 price would give us breakeven
    // L3 was supposed to complete at a certain price for profit
    // We use the expected edge to calculate acceptable tolerance
    double original_l3_price = req->leg_fill_prices[2];
    double tolerance_bps = 10.0;  // Accept 10 bps worse than original

    double limit_price = expected_price;
    if (original_l3_price > 0.0) {
        // Use original L3 price with small tolerance
        if (inverted) {
            // Buying: accept higher price
            limit_price = original_l3_price * (1.0 + tolerance_bps / 10000.0);
        } else {
            // Selling: accept lower price
            limit_price = original_l3_price * (1.0 - tolerance_bps / 10000.0);
        }
    } else {
        // No original price, use current with small tolerance
        double spread = ask - bid;
        limit_price = calculate_limit_price(
            UNWIND_MODE_COMPLETE_CYCLE,
            req->urgency,
            (bid + ask) / 2.0,
            spread,
            !inverted
        );
    }

    // Calculate order quantity
    double order_qty = req->holding_qty;
    if (inverted && expected_price > 0.0) {
        order_qty = req->holding_qty / expected_price;
    }

    const char* side = inverted ? "buy" : "sell";

    // Execute IOC at the breakeven-ish price (async for non-blocking IO)
    order_request_t order_req{};
    order_req.venue = venue;
    order_req.symbol = symbol;
    order_req.side = side;
    order_req.qty = order_qty;
    order_req.price = limit_price;
    order_req.type = ORDER_TYPE_IOC;
    order_req.plan_price = expected_price;
    order_req.max_slip_bps = g_config.slippage_low_bps;  // Tight slippage for complete cycle

    // Submit async, await with timeout (non-blocking IO thread handles network)
    order_handle_t* handle = order_execute_async(&order_req, nullptr, nullptr);
    if (!handle) {
        // Fallback to AGGRESSIVE_IOC
        return execute_aggressive_ioc(req);
    }

    uint32_t timeout_ms = static_cast<uint32_t>(g_config.order_timeout_ns / 1000000);
    order_result_t order_res = order_await(handle, timeout_ms);
    order_free_handle(handle);
    result.n_orders = 1;

    if (order_res.rc == ORDER_OK && order_res.fill.size > 0.0) {
        // Successfully completed the cycle!
        result.filled_qty = order_res.fill.size;
        result.avg_price = order_res.fill.price;
        result.n_fills = 1;
        result.first_fill_ts_ns = mono_ns_fast();
        result.last_fill_ts_ns = result.first_fill_ts_ns;

        double received = inverted ?
            order_res.fill.size :
            order_res.fill.size * order_res.fill.price;
        result.final_target_qty = received;

        if (expected_price > 0.0) {
            result.slippage_bps = order_calc_slippage_bps(expected_price, order_res.fill.price);
        }

        double filled_in_stuck_terms = inverted ?
            result.filled_qty * result.avg_price :
            result.filled_qty;
        result.remaining_qty = req->holding_qty - filled_in_stuck_terms;
        if (result.remaining_qty < req->holding_qty * 0.001) {
            result.remaining_qty = 0.0;
        }

        result.success = (result.remaining_qty <= 0.0);
        result.error_code = result.success ? UNWIND_OK : UNWIND_ERR_PARTIAL;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    // IOC didn't fill at breakeven price
    // Fall back to AGGRESSIVE_IOC to get out
    unwind_result_t fallback = execute_aggressive_ioc(req);
    fallback.mode_used = UNWIND_MODE_COMPLETE_CYCLE;  // Keep original mode for tracking
    fallback.n_retries = 1;
    return fallback;
}

/**
 * Execute REVERSE_PATH mode.
 * Reverses the filled legs to get back to start currency.
 * For L1-only filled: reverse L1 (opposite side)
 * For L1+L2 filled: reverse L2, then L1
 */
unwind_result_t execute_reverse_path(const unwind_request_t* req) {
    unwind_result_t result{};
    result.mode_used = UNWIND_MODE_REVERSE_PATH;
    result.start_ts_ns = mono_ns_fast();
    result.requested_qty = req->holding_qty;
    result.n_order_ids = 0;

    // Need venue stream
    if (req->venue_id < 0 || req->venue_id >= 16 || !g_venue_streams[req->venue_id]) {
        result.error_code = UNWIND_ERR_INVALID;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    venue_stream_t* venue = g_venue_streams[req->venue_id];
    double current_qty = req->holding_qty;
    int current_ccy = req->stuck_ccy_idx;
    double total_slippage = 0.0;
    int total_orders = 0;
    int total_fills = 0;

    // Determine how many legs to reverse
    // L1 only: stuck in mid_ccy, reverse L1 (mid -> start)
    // L1+L2: stuck in end_ccy, reverse L2 (end -> mid), then L1 (mid -> start)
    int n_legs_to_reverse = 0;
    if (req->legs_filled == 0x01) {
        n_legs_to_reverse = 1;  // Reverse L1
    } else if (req->legs_filled == 0x03) {
        n_legs_to_reverse = 2;  // Reverse L2, then L1
    } else {
        // Unsupported configuration, fall back
        return execute_aggressive_ioc(req);
    }

    // Execute reverse legs
    for (int leg_idx = n_legs_to_reverse - 1; leg_idx >= 0; --leg_idx) {
        int from_ccy = current_ccy;
        int to_ccy;

        // Determine target currency for this reverse leg
        if (leg_idx == 1) {
            // Reversing L2: end_ccy -> mid_ccy
            to_ccy = req->original_path[1];  // mid
        } else {
            // Reversing L1: mid_ccy -> start_ccy
            to_ccy = req->original_path[0];  // start
        }

        char symbol[32] = {};
        int inverted = 0;
        if (!g_get_symbol_fn ||
            !g_get_symbol_fn(req->venue_id, from_ccy, to_ccy, symbol, &inverted)) {
            result.error_code = UNWIND_ERR_NO_PATH;
            result.remaining_qty = current_qty;
            result.end_ts_ns = mono_ns_fast();
            return result;
        }

        // Get current price
        double bid = 0.0, ask = 0.0;
        if (!g_get_price_fn || !g_get_price_fn(req->venue_id, symbol, &bid, &ask) ||
            bid <= 0.0 || ask <= 0.0) {
            result.error_code = UNWIND_ERR_NO_QUOTE;
            result.remaining_qty = current_qty;
            result.end_ts_ns = mono_ns_fast();
            return result;
        }

        double mid = (bid + ask) / 2.0;
        double spread = ask - bid;
        double expected_price = inverted ? ask : bid;

        // Use moderately aggressive pricing for reverse path
        double limit_price = calculate_limit_price(
            UNWIND_MODE_REVERSE_PATH,
            req->urgency,
            mid,
            spread,
            !inverted
        );

        // Calculate order quantity
        double order_qty = current_qty;
        if (inverted && expected_price > 0.0) {
            order_qty = current_qty / expected_price;
        }

        const char* side = inverted ? "buy" : "sell";

        // Execute IOC order (async for non-blocking IO)
        order_request_t order_req{};
        order_req.venue = venue;
        order_req.symbol = symbol;
        order_req.side = side;
        order_req.qty = order_qty;
        order_req.price = limit_price;
        order_req.type = ORDER_TYPE_IOC;
        order_req.plan_price = expected_price;
        order_req.max_slip_bps = g_config.slippage_normal_bps;

        // Submit async, await with timeout (non-blocking IO thread handles network)
        order_handle_t* handle = order_execute_async(&order_req, nullptr, nullptr);
        if (!handle) {
            // Submission failed, fall back to aggressive IOC for remaining
            unwind_request_t remaining_req = *req;
            remaining_req.stuck_ccy_idx = static_cast<int16_t>(current_ccy);
            remaining_req.holding_qty = current_qty;
            unwind_result_t fallback = execute_aggressive_ioc(&remaining_req);
            fallback.mode_used = UNWIND_MODE_REVERSE_PATH;
            fallback.n_orders += total_orders;
            fallback.n_fills += total_fills;
            fallback.n_retries = 1;
            return fallback;
        }

        uint32_t timeout_ms = static_cast<uint32_t>(g_config.order_timeout_ns / 1000000);
        order_result_t order_res = order_await(handle, timeout_ms);
        order_free_handle(handle);
        ++total_orders;

        if (order_res.rc != ORDER_OK || order_res.fill.size <= 0.0) {
            // Leg failed, fall back to aggressive IOC for remaining
            unwind_request_t remaining_req = *req;
            remaining_req.stuck_ccy_idx = static_cast<int16_t>(current_ccy);
            remaining_req.holding_qty = current_qty;
            unwind_result_t fallback = execute_aggressive_ioc(&remaining_req);
            fallback.mode_used = UNWIND_MODE_REVERSE_PATH;
            fallback.n_orders += total_orders;
            fallback.n_fills += total_fills;
            fallback.n_retries = 1;
            return fallback;
        }

        ++total_fills;

        // Calculate received amount
        double received = inverted ?
            order_res.fill.size :
            order_res.fill.size * order_res.fill.price;

        // Apply fee (approximate)
        received *= 0.9999;  // 1 bps fee approximation

        // Update tracking
        if (expected_price > 0.0) {
            total_slippage += order_calc_slippage_bps(expected_price, order_res.fill.price);
        }

        current_qty = received;
        current_ccy = to_ccy;

        result.avg_price = order_res.fill.price;  // Last leg price
        if (total_fills == 1) {
            result.first_fill_ts_ns = mono_ns_fast();
        }
    }

    result.last_fill_ts_ns = mono_ns_fast();
    result.filled_qty = req->holding_qty;  // We processed the full original qty
    result.final_target_qty = current_qty;
    result.remaining_qty = 0.0;
    result.slippage_bps = total_slippage / (total_fills > 0 ? total_fills : 1);
    result.n_orders = total_orders;
    result.n_fills = total_fills;
    result.success = true;
    result.error_code = UNWIND_OK;
    result.end_ts_ns = mono_ns_fast();

    return result;
}

/**
 * Execute BEST_PATH mode.
 * Uses multi-path evaluation to find optimal exit.
 * Simulates different paths and picks the best one.
 * This is slower but may provide better pricing.
 */
unwind_result_t execute_best_path(const unwind_request_t* req) {
    unwind_result_t result{};
    result.mode_used = UNWIND_MODE_BEST_PATH;
    result.start_ts_ns = mono_ns_fast();
    result.requested_qty = req->holding_qty;
    result.n_order_ids = 0;

    // Need venue stream and symbol functions
    if (req->venue_id < 0 || req->venue_id >= 16 || !g_venue_streams[req->venue_id]) {
        result.error_code = UNWIND_ERR_INVALID;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    if (!g_get_symbol_fn || !g_get_price_fn) {
        // Can't evaluate paths without these callbacks
        return execute_aggressive_ioc(req);
    }

    // Try direct path first (stuck -> target)
    char direct_symbol[32] = {};
    int direct_inverted = 0;
    bool direct_available = g_get_symbol_fn(
        req->venue_id,
        req->stuck_ccy_idx,
        req->target_ccy_idx,
        direct_symbol,
        &direct_inverted
    );

    double direct_cost = -1.0;  // Negative means not available
    if (direct_available) {
        double bid = 0.0, ask = 0.0;
        if (g_get_price_fn(req->venue_id, direct_symbol, &bid, &ask) && bid > 0.0 && ask > 0.0) {
            // Estimate cost: spread + expected slippage
            double spread_bps = (ask - bid) / ((bid + ask) / 2.0) * 10000.0;
            direct_cost = spread_bps + 5.0;  // Assume 5 bps execution cost
        }
    }

    // Try reverse path cost if available
    double reverse_cost = -1.0;
    bool reverse_available = false;
    if (req->legs_filled == 0x01 || req->legs_filled == 0x03) {
        // We can potentially use reverse path
        int n_legs = (req->legs_filled == 0x01) ? 1 : 2;
        reverse_cost = 0.0;

        // Simulate reverse legs
        int current_ccy = req->stuck_ccy_idx;
        for (int i = n_legs - 1; i >= 0 && reverse_cost >= 0.0; --i) {
            int to_ccy = (i == 0) ? req->original_path[0] : req->original_path[1];

            char symbol[32] = {};
            int inverted = 0;
            if (!g_get_symbol_fn(req->venue_id, current_ccy, to_ccy, symbol, &inverted)) {
                reverse_cost = -1.0;
                break;
            }

            double bid = 0.0, ask = 0.0;
            if (!g_get_price_fn(req->venue_id, symbol, &bid, &ask) || bid <= 0.0 || ask <= 0.0) {
                reverse_cost = -1.0;
                break;
            }

            double spread_bps = (ask - bid) / ((bid + ask) / 2.0) * 10000.0;
            reverse_cost += spread_bps + 5.0;
            current_ccy = to_ccy;
        }
        reverse_available = (reverse_cost >= 0.0);
    }

    // Try complete cycle cost if applicable
    double complete_cost = -1.0;
    bool complete_available = false;
    if (req->legs_filled == 0x03 && g_config.enable_complete_cycle) {
        // L3: end -> start
        char symbol[32] = {};
        int inverted = 0;
        if (g_get_symbol_fn(req->venue_id, req->original_path[2], req->original_path[0], symbol, &inverted)) {
            double bid = 0.0, ask = 0.0;
            if (g_get_price_fn(req->venue_id, symbol, &bid, &ask) && bid > 0.0 && ask > 0.0) {
                double spread_bps = (ask - bid) / ((bid + ask) / 2.0) * 10000.0;
                // Complete cycle might recover some profit
                complete_cost = spread_bps + 3.0;  // Slightly lower execution cost
                complete_available = true;
            }
        }
    }

    // Pick best path
    unwind_mode_t best_mode = UNWIND_MODE_AGGRESSIVE_IOC;
    double best_cost = 1e9;

    if (direct_available && direct_cost >= 0.0 && direct_cost < best_cost) {
        best_cost = direct_cost;
        best_mode = UNWIND_MODE_AGGRESSIVE_IOC;  // Direct = aggressive IOC
    }

    if (reverse_available && reverse_cost >= 0.0 && reverse_cost < best_cost) {
        best_cost = reverse_cost;
        best_mode = UNWIND_MODE_REVERSE_PATH;
    }

    if (complete_available && complete_cost >= 0.0 && complete_cost < best_cost) {
        best_cost = complete_cost;
        best_mode = UNWIND_MODE_COMPLETE_CYCLE;
    }

    // Execute the best path
    unwind_result_t path_result;
    switch (best_mode) {
        case UNWIND_MODE_COMPLETE_CYCLE:
            path_result = execute_complete_cycle(req);
            break;
        case UNWIND_MODE_REVERSE_PATH:
            path_result = execute_reverse_path(req);
            break;
        case UNWIND_MODE_AGGRESSIVE_IOC:
        default:
            path_result = execute_aggressive_ioc(req);
            break;
    }

    // Override mode to indicate BEST_PATH was used
    path_result.mode_used = UNWIND_MODE_BEST_PATH;
    return path_result;
}

/**
 * Execute SLICED mode.
 * Splits large order into multiple smaller orders to reduce market impact.
 * Uses AGGRESSIVE_IOC for each slice with increasing aggressiveness.
 */
unwind_result_t execute_sliced(const unwind_request_t* req) {
    unwind_result_t result{};
    result.mode_used = UNWIND_MODE_SLICED;
    result.start_ts_ns = mono_ns_fast();
    result.requested_qty = req->holding_qty;
    result.n_order_ids = 0;

    // Need venue stream
    if (req->venue_id < 0 || req->venue_id >= 16 || !g_venue_streams[req->venue_id]) {
        result.error_code = UNWIND_ERR_INVALID;
        result.end_ts_ns = mono_ns_fast();
        return result;
    }

    venue_stream_t* venue = g_venue_streams[req->venue_id];

    // Get symbol
    char symbol[32] = {};
    int inverted = 0;
    if (!g_get_symbol_fn ||
        !g_get_symbol_fn(req->venue_id, req->stuck_ccy_idx, req->target_ccy_idx, symbol, &inverted)) {
        // No direct path, can't slice - fall back to AGGRESSIVE_IOC
        return execute_aggressive_ioc(req);
    }

    // Determine number of slices
    int n_slices = g_config.max_slices;
    if (n_slices <= 1) {
        // Slicing disabled, use aggressive IOC
        return execute_aggressive_ioc(req);
    }

    // Cap at UNWIND_MAX_SLICES
    if (n_slices > UNWIND_MAX_SLICES) {
        n_slices = UNWIND_MAX_SLICES;
    }

    double remaining_qty = req->holding_qty;
    double slice_qty = req->holding_qty / n_slices;
    double total_filled = 0.0;
    double weighted_price_sum = 0.0;
    double total_received = 0.0;
    double total_slippage = 0.0;
    int orders_executed = 0;
    int fills_received = 0;
    bool first_fill_set = false;

    // Execute slices with increasing urgency
    for (int slice = 0; slice < n_slices && remaining_qty > slice_qty * 0.1; ++slice) {
        // Current slice quantity
        double this_slice_qty = (slice == n_slices - 1) ? remaining_qty : slice_qty;

        // Increase urgency with each slice
        unwind_urgency_t slice_urgency = req->urgency;
        if (slice > 0) {
            if (slice_urgency < UNWIND_URGENCY_CRITICAL) {
                slice_urgency = static_cast<unwind_urgency_t>(static_cast<int>(slice_urgency) + 1);
            }
        }

        // Get current price (refresh each slice)
        double bid = 0.0, ask = 0.0;
        if (!g_get_price_fn || !g_get_price_fn(req->venue_id, symbol, &bid, &ask) ||
            bid <= 0.0 || ask <= 0.0) {
            // No quote, try to push through remaining with market order
            if (remaining_qty > 0.0) {
                unwind_request_t remaining_req = *req;
                remaining_req.holding_qty = remaining_qty;
                remaining_req.urgency = UNWIND_URGENCY_CRITICAL;
                unwind_result_t fallback = execute_immediate(&remaining_req);

                // Aggregate results
                if (fallback.filled_qty > 0.0) {
                    total_filled += fallback.filled_qty;
                    total_received += fallback.final_target_qty;
                    ++fills_received;
                }
            }
            break;
        }

        double mid = (bid + ask) / 2.0;
        double spread = ask - bid;
        double expected_price = inverted ? ask : bid;

        // Calculate limit price with increasing aggressiveness
        double tolerance_mult = 1.0 + (slice * 0.5);  // 1.0x, 1.5x, 2.0x, etc.
        double limit_price = inverted ?
            mid + spread * tolerance_mult :
            mid - spread * tolerance_mult;

        // Calculate order quantity
        double order_qty = this_slice_qty;
        if (inverted && expected_price > 0.0) {
            order_qty = this_slice_qty / expected_price;
        }

        const char* side = inverted ? "buy" : "sell";

        // Execute IOC order (async for non-blocking IO)
        order_request_t order_req{};
        order_req.venue = venue;
        order_req.symbol = symbol;
        order_req.side = side;
        order_req.qty = order_qty;
        order_req.price = limit_price;
        order_req.type = ORDER_TYPE_IOC;
        order_req.plan_price = expected_price;
        order_req.max_slip_bps = g_config.slippage_high_bps;  // More tolerant for slicing

        // Submit async, await with timeout (non-blocking IO thread handles network)
        order_handle_t* handle = order_execute_async(&order_req, nullptr, nullptr);
        if (!handle) {
            // Skip this slice, continue to next
            continue;
        }

        uint32_t timeout_ms = static_cast<uint32_t>(g_config.order_timeout_ns / 1000000);
        order_result_t order_res = order_await(handle, timeout_ms);
        order_free_handle(handle);
        ++orders_executed;

        if (order_res.fill.size > 0.0) {
            ++fills_received;

            if (!first_fill_set) {
                result.first_fill_ts_ns = mono_ns_fast();
                first_fill_set = true;
            }

            double filled = order_res.fill.size;
            double price = order_res.fill.price;

            total_filled += filled;
            weighted_price_sum += filled * price;

            // Calculate received
            double received = inverted ? filled : filled * price;
            total_received += received;

            // Calculate used quantity in stuck currency terms
            double used_qty = inverted ? filled * price : filled;
            remaining_qty -= used_qty;

            // Track slippage
            if (expected_price > 0.0) {
                total_slippage += order_calc_slippage_bps(expected_price, price);
            }

            // Store order ID
            if (result.n_order_ids < UNWIND_MAX_SLICES) {
                // Generate an ID for tracking
                generate_unwind_order_id(g_next_unwind_id.load(), result.order_ids[result.n_order_ids]);
                ++result.n_order_ids;
            }
        }

        // Small delay between slices to let market recover
        if (slice < n_slices - 1 && order_res.fill.size > 0.0) {
            // Busy wait for ~100us
            uint64_t start = mono_ns_fast();
            while (mono_ns_fast() - start < 100000) {
                cpu_relax();
            }
        }
    }

    // Finalize results
    result.last_fill_ts_ns = mono_ns_fast();
    result.n_orders = orders_executed;
    result.n_fills = fills_received;
    result.filled_qty = total_filled;
    result.final_target_qty = total_received;

    if (total_filled > 0.0) {
        result.avg_price = weighted_price_sum / total_filled;
        result.slippage_bps = total_slippage / (fills_received > 0 ? fills_received : 1);
    }

    // Calculate remaining
    result.remaining_qty = remaining_qty > 0.001 ? remaining_qty : 0.0;

    if (result.remaining_qty <= 0.0) {
        result.success = true;
        result.error_code = UNWIND_OK;
    } else if (total_filled > 0.0) {
        result.success = false;
        result.error_code = UNWIND_ERR_PARTIAL;
    } else {
        result.success = false;
        result.error_code = UNWIND_ERR_NO_FILL;
    }

    result.end_ts_ns = mono_ns_fast();
    return result;
}

/**
 * Main execution dispatcher.
 */
unwind_result_t execute_unwind_internal(const unwind_request_t* req, unwind_mode_t mode) {
    switch (mode) {
        case UNWIND_MODE_IMMEDIATE:
            return execute_immediate(req);
        case UNWIND_MODE_AGGRESSIVE_IOC:
            return execute_aggressive_ioc(req);
        case UNWIND_MODE_COMPLETE_CYCLE:
            return execute_complete_cycle(req);
        case UNWIND_MODE_REVERSE_PATH:
            return execute_reverse_path(req);
        case UNWIND_MODE_BEST_PATH:
            return execute_best_path(req);
        case UNWIND_MODE_SLICED:
            return execute_sliced(req);
        default:
            return execute_aggressive_ioc(req);
    }
}

/**
 * Update statistics after unwind completion.
 */
void update_stats(const unwind_result_t& result) {
    g_stats.total_unwinds.fetch_add(1, std::memory_order_relaxed);

    if (result.success) {
        g_stats.successful_unwinds.fetch_add(1, std::memory_order_relaxed);
        g_stats.full_fills.fetch_add(1, std::memory_order_relaxed);
    } else if (result.filled_qty > 0.0) {
        g_stats.partial_unwinds.fetch_add(1, std::memory_order_relaxed);
        g_stats.partial_fills.fetch_add(1, std::memory_order_relaxed);
    } else {
        g_stats.failed_unwinds.fetch_add(1, std::memory_order_relaxed);
        g_stats.no_fills.fetch_add(1, std::memory_order_relaxed);
    }

    // Mode count
    if (result.mode_used < UNWIND_MODE_COUNT) {
        g_stats.mode_counts[result.mode_used].fetch_add(1, std::memory_order_relaxed);
    }

    // Slippage tracking
    int64_t slip_x100 = static_cast<int64_t>(result.slippage_bps * 100);
    g_stats.total_slippage_x100.fetch_add(slip_x100, std::memory_order_relaxed);

    // Best/worst slippage
    int64_t prev_worst = g_stats.worst_slippage_x100.load(std::memory_order_relaxed);
    while (slip_x100 > prev_worst &&
           !g_stats.worst_slippage_x100.compare_exchange_weak(prev_worst, slip_x100));

    int64_t prev_best = g_stats.best_slippage_x100.load(std::memory_order_relaxed);
    while (slip_x100 < prev_best &&
           !g_stats.best_slippage_x100.compare_exchange_weak(prev_best, slip_x100));

    // Execution time
    uint64_t exec_ns = result.end_ts_ns - result.start_ts_ns;
    g_stats.total_execution_ns.fetch_add(exec_ns, std::memory_order_relaxed);
    g_stats.sample_count.fetch_add(1, std::memory_order_relaxed);

    uint64_t prev_min = g_stats.min_execution_ns.load(std::memory_order_relaxed);
    while (exec_ns < prev_min &&
           !g_stats.min_execution_ns.compare_exchange_weak(prev_min, exec_ns));

    uint64_t prev_max = g_stats.max_execution_ns.load(std::memory_order_relaxed);
    while (exec_ns > prev_max &&
           !g_stats.max_execution_ns.compare_exchange_weak(prev_max, exec_ns));
}

/**
 * Async executor thread function.
 */
void executor_thread_fn() {
    pin_to_core(g_config.executor_core);

    int idle_count = 0;
    constexpr int MAX_SPIN = 64;
    constexpr int MAX_PAUSE = 128;

    while (g_running.load(std::memory_order_acquire)) {
        bool did_work = false;

        // Check for pending async requests
        for (size_t i = 0; i < ASYNC_QUEUE_SIZE; ++i) {
            auto& slot = g_async_slots[i];
            int expected = 0;  // pending

            if (slot.status.compare_exchange_strong(expected, 1,
                    std::memory_order_acq_rel,
                    std::memory_order_acquire)) {
                // We claimed this slot - execute it
                did_work = true;

                // Select mode
                uint64_t now = mono_ns_fast();
                uint64_t elapsed = now - slot.request.imbalance_ts_ns;
                unwind_mode_t mode = unwind_select_mode(&slot.request, elapsed, 0.0, 0.0);

                // Execute
                unwind_result_t result = execute_unwind_internal(&slot.request, mode);

                // Update stats
                update_stats(result);

                // Queue result for polling
                AsyncUnwindResult ar;
                ar.unwind_id = slot.unwind_id;
                ar.result = result;
                g_result_queue.push(ar);  // Best effort

                // Mark slot as done
                slot.status.store(2, std::memory_order_release);
            }
        }

        if (!did_work) {
            ++idle_count;
            if (idle_count < MAX_SPIN) {
                cpu_relax();
            } else if (idle_count < MAX_SPIN + MAX_PAUSE) {
                for (int i = 0; i < 8; ++i) cpu_relax();
            } else {
                std::this_thread::yield();
                if (idle_count > MAX_SPIN + MAX_PAUSE + 1000) {
                    idle_count = MAX_SPIN + MAX_PAUSE;
                }
            }
        } else {
            idle_count = 0;
        }
    }
}

}  // namespace

// =============================================================================
// Public API Implementation
// =============================================================================

unwind_config_t unwind_default_config(void) {
    unwind_config_t cfg{};

    cfg.urgent_after_ns = DEFAULT_URGENT_AFTER_NS;
    cfg.critical_after_ns = DEFAULT_CRITICAL_AFTER_NS;
    cfg.order_timeout_ns = DEFAULT_ORDER_TIMEOUT_NS;

    cfg.slippage_low_bps = DEFAULT_SLIPPAGE_LOW_BPS;
    cfg.slippage_normal_bps = DEFAULT_SLIPPAGE_NORMAL_BPS;
    cfg.slippage_high_bps = DEFAULT_SLIPPAGE_HIGH_BPS;
    cfg.slippage_critical_bps = DEFAULT_SLIPPAGE_CRITICAL_BPS;

    cfg.slice_threshold_pct = DEFAULT_SLICE_THRESHOLD_PCT;
    cfg.max_slices = DEFAULT_MAX_SLICES;

    cfg.enable_complete_cycle = 1;
    cfg.enable_best_path = 0;  // Disabled by default (slower)
    cfg.prefer_reverse_path = 1;

    cfg.executor_core = -1;

    return cfg;
}

int unwind_init(const unwind_config_t* cfg) {
    if (g_initialized.exchange(true)) {
        return 0;  // Already initialized
    }

    g_config = cfg ? *cfg : unwind_default_config();

    // Clear async slots
    for (auto& slot : g_async_slots) {
        slot.status.store(-1, std::memory_order_relaxed);  // Invalid
    }

    // Reset stats
    unwind_reset_stats();

    // Start executor thread
    g_running.store(true, std::memory_order_release);
    g_executor_thread = std::thread(executor_thread_fn);

    return 1;
}

void unwind_shutdown(void) {
    if (!g_initialized.load()) return;

    g_running.store(false, std::memory_order_release);

    if (g_executor_thread.joinable()) {
        g_executor_thread.join();
    }

    g_initialized.store(false, std::memory_order_release);
}

int unwind_execute_sync(const unwind_request_t* req, unwind_result_t* result) {
    if (!req || !result || !g_initialized.load()) {
        return UNWIND_ERR_INVALID;
    }

    // Select mode
    uint64_t now = mono_ns_fast();
    uint64_t elapsed = (req->imbalance_ts_ns > 0) ? (now - req->imbalance_ts_ns) : 0;
    unwind_mode_t mode = unwind_select_mode(req, elapsed, 0.0, 0.0);

    // Execute
    *result = execute_unwind_internal(req, mode);

    // Update stats
    update_stats(*result);

    return result->error_code;
}

uint64_t unwind_submit_async(const unwind_request_t* req) {
    if (!req || !g_initialized.load()) {
        return 0;
    }

    // Find free slot
    for (size_t i = 0; i < ASYNC_QUEUE_SIZE; ++i) {
        auto& slot = g_async_slots[i];
        int expected = -1;  // Invalid/free

        // Also accept status=2 (done, can be reused)
        if (slot.status.compare_exchange_strong(expected, 0,
                std::memory_order_acq_rel,
                std::memory_order_acquire) ||
            (expected = 2, slot.status.compare_exchange_strong(expected, 0,
                std::memory_order_acq_rel,
                std::memory_order_acquire))) {

            uint64_t id = g_next_unwind_id.fetch_add(1, std::memory_order_relaxed);
            slot.request = *req;
            slot.unwind_id = id;
            slot.status.store(0, std::memory_order_release);  // Mark as pending
            return id;
        }
    }

    return 0;  // No free slots
}

int unwind_poll(uint64_t unwind_id, unwind_result_t* result) {
    if (!result) return -1;

    // Check result queue
    AsyncUnwindResult ar;
    while (g_result_queue.pop(ar)) {
        if (ar.unwind_id == unwind_id) {
            *result = ar.result;
            return 1;  // Found
        }
        // Not ours, put it back (best effort)
        g_result_queue.push(ar);
    }

    // Check if still executing
    for (const auto& slot : g_async_slots) {
        if (slot.unwind_id == unwind_id) {
            int status = slot.status.load(std::memory_order_acquire);
            if (status == 0 || status == 1) {
                return 0;  // Still pending
            }
        }
    }

    return -1;  // Not found
}

int unwind_cancel(uint64_t unwind_id) {
    for (auto& slot : g_async_slots) {
        if (slot.unwind_id == unwind_id) {
            int expected = 0;  // Pending
            if (slot.status.compare_exchange_strong(expected, -1,
                    std::memory_order_acq_rel,
                    std::memory_order_acquire)) {
                return 1;  // Cancelled
            }
            return 0;  // Too late (already executing or done)
        }
    }
    return 0;  // Not found
}

unwind_stats_t unwind_get_stats(void) {
    unwind_stats_t stats{};

    stats.total_unwinds = g_stats.total_unwinds.load(std::memory_order_relaxed);
    stats.successful_unwinds = g_stats.successful_unwinds.load(std::memory_order_relaxed);
    stats.failed_unwinds = g_stats.failed_unwinds.load(std::memory_order_relaxed);
    stats.partial_unwinds = g_stats.partial_unwinds.load(std::memory_order_relaxed);

    for (int i = 0; i < UNWIND_MODE_COUNT; ++i) {
        stats.mode_counts[i] = g_stats.mode_counts[i].load(std::memory_order_relaxed);
    }

    uint64_t samples = g_stats.sample_count.load(std::memory_order_relaxed);
    if (samples > 0) {
        stats.total_slippage_bps = g_stats.total_slippage_x100.load(std::memory_order_relaxed) / (samples * 100.0);
        stats.avg_execution_ns = g_stats.total_execution_ns.load(std::memory_order_relaxed) / samples;

        uint64_t fills = g_stats.full_fills.load(std::memory_order_relaxed) +
                         g_stats.partial_fills.load(std::memory_order_relaxed);
        stats.avg_fill_ratio = (double)fills / samples;
    }

    int64_t worst = g_stats.worst_slippage_x100.load(std::memory_order_relaxed);
    int64_t best = g_stats.best_slippage_x100.load(std::memory_order_relaxed);
    stats.worst_slippage_bps = worst / 100.0;
    stats.best_slippage_bps = (best == INT64_MAX) ? 0.0 : best / 100.0;

    stats.total_execution_ns = g_stats.total_execution_ns.load(std::memory_order_relaxed);
    stats.min_execution_ns = g_stats.min_execution_ns.load(std::memory_order_relaxed);
    if (stats.min_execution_ns == UINT64_MAX) stats.min_execution_ns = 0;
    stats.max_execution_ns = g_stats.max_execution_ns.load(std::memory_order_relaxed);

    stats.full_fills = g_stats.full_fills.load(std::memory_order_relaxed);
    stats.partial_fills = g_stats.partial_fills.load(std::memory_order_relaxed);
    stats.no_fills = g_stats.no_fills.load(std::memory_order_relaxed);

    return stats;
}

void unwind_reset_stats(void) {
    g_stats.total_unwinds.store(0, std::memory_order_relaxed);
    g_stats.successful_unwinds.store(0, std::memory_order_relaxed);
    g_stats.failed_unwinds.store(0, std::memory_order_relaxed);
    g_stats.partial_unwinds.store(0, std::memory_order_relaxed);

    for (auto& m : g_stats.mode_counts) {
        m.store(0, std::memory_order_relaxed);
    }

    g_stats.total_cost_micros.store(0, std::memory_order_relaxed);
    g_stats.total_slippage_x100.store(0, std::memory_order_relaxed);
    g_stats.worst_slippage_x100.store(0, std::memory_order_relaxed);
    g_stats.best_slippage_x100.store(INT64_MAX, std::memory_order_relaxed);

    g_stats.total_execution_ns.store(0, std::memory_order_relaxed);
    g_stats.min_execution_ns.store(UINT64_MAX, std::memory_order_relaxed);
    g_stats.max_execution_ns.store(0, std::memory_order_relaxed);
    g_stats.sample_count.store(0, std::memory_order_relaxed);

    g_stats.full_fills.store(0, std::memory_order_relaxed);
    g_stats.partial_fills.store(0, std::memory_order_relaxed);
    g_stats.no_fills.store(0, std::memory_order_relaxed);
}

// =============================================================================
// Burst Executor Integration
// =============================================================================

unwind_request_t unwind_from_burst_state(const burst_state_t* state) {
    unwind_request_t req{};

    if (!state) return req;

    req.burst_id = state->burst_id;
    req.venue_id = state->venue_id;

    // Determine stuck currency based on fill pattern
    double fill_ratios[3];
    for (int i = 0; i < 3; ++i) {
        fill_ratios[i] = (state->legs[i].requested_qty > 0) ?
            state->legs[i].filled_qty / state->legs[i].requested_qty : 0.0;
    }

    // Determine which legs filled
    req.legs_filled = 0;
    if (fill_ratios[0] > 0.1) req.legs_filled |= 0x01;
    if (fill_ratios[1] > 0.1) req.legs_filled |= 0x02;
    if (fill_ratios[2] > 0.1) req.legs_filled |= 0x04;

    // Copy original path
    req.original_path[0] = state->start_ccy_idx;
    req.original_path[1] = state->mid_ccy_idx;
    req.original_path[2] = state->end_ccy_idx;
    req.original_path[3] = state->start_ccy_idx;

    // Determine stuck currency
    if (req.legs_filled == 0x01) {
        // Only L1 filled: stuck in MID currency
        req.stuck_ccy_idx = state->mid_ccy_idx;
        req.holding_qty = state->legs[0].filled_qty;
    } else if (req.legs_filled == 0x03) {
        // L1+L2 filled: stuck in END currency
        req.stuck_ccy_idx = state->end_ccy_idx;
        req.holding_qty = state->legs[1].filled_qty;
    } else {
        // Scattered fills - use the one with largest position
        // This is a fallback; ideally shouldn't happen
        req.stuck_ccy_idx = state->mid_ccy_idx;
        req.holding_qty = state->legs[0].filled_qty;
    }

    req.target_ccy_idx = state->start_ccy_idx;

    // Copy fill info
    for (int i = 0; i < 3; ++i) {
        req.leg_fill_prices[i] = state->legs[i].avg_price;
        req.leg_fill_qtys[i] = state->legs[i].filled_qty;
    }

    // Default preferences
    req.preferred_mode = UNWIND_MODE_AGGRESSIVE_IOC;
    req.urgency = UNWIND_URGENCY_NORMAL;
    req.max_slippage_bps = 50.0;
    req.imbalance_ts_ns = state->complete_ts_ns ? state->complete_ts_ns : mono_ns_fast();

    return req;
}

// Handler for burst_executor integration
static int burst_unwind_handler(const burst_state_t* state, void* user) {
    (void)user;

    if (!state) return 1;

    // Create unwind request from burst state
    unwind_request_t req = unwind_from_burst_state(state);

    // Submit async (non-blocking)
    uint64_t id = unwind_submit_async(&req);

    // Return 0 to indicate we're handling it
    // The result will be available via unwind_poll()
    return (id > 0) ? 0 : 1;
}

void unwind_register_burst_handler(void) {
    burst_set_unwind_callback(burst_unwind_handler, nullptr);
}

// =============================================================================
// Venue Integration API
// =============================================================================

/**
 * Register a venue stream for order execution.
 * Must be called before using unwind on that venue.
 */
void unwind_register_venue(int venue_id, venue_stream_t* stream) {
    if (venue_id >= 0 && venue_id < 16) {
        g_venue_streams[venue_id] = stream;
    }
}

/**
 * Set the price callback for getting current bid/ask.
 * @param fn  Callback: (venue_id, symbol, *bid, *ask) -> 1 on success
 */
void unwind_set_price_callback(get_price_fn fn) {
    g_get_price_fn = fn;
}

/**
 * Set the symbol mapping callback.
 * @param fn  Callback: (venue_id, from_ccy, to_ccy, *symbol, *inverted) -> 1 on success
 */
void unwind_set_symbol_callback(get_symbol_fn fn) {
    g_get_symbol_fn = fn;
}

/**
 * Set the order send callback (alternative to venue stream).
 */
void unwind_set_send_order_callback(send_order_fn fn) {
    g_send_order_fn = fn;
}
