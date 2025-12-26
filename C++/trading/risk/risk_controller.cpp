#include "risk/risk_controller.h"
#include "registry/symbol_limits_registry.h"
#include "runtime/runtime.h"
#include "utils/ticks.h"
#include "utils/units.h"
#include "utils/math_utils.h"   // Shared math utilities
#include "utils/error_codes.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <array>
#include <atomic>
#include <thread>  // for std::this_thread::yield()

// Forward declarations for internal helpers
static uint64_t risk_symbol_hash(const char *symbol);
static double risk_slip_bps(double plan_px, double fill_px);

// ============================================================================
// CACHE LINE ALIGNMENT FOR FALSE SHARING PREVENTION
// ============================================================================
#ifndef CACHE_LINE_SIZE
  // Apple M1/M2/M3 (ARM64) uses 128-byte cache lines
  #if defined(__aarch64__) && defined(__APPLE__)
    #define CACHE_LINE_SIZE 128
  #else
    #define CACHE_LINE_SIZE 64
  #endif
#endif

// Wrapper to put each atomic on its own cache line
// Forwards all std::atomic methods for transparent usage
template<typename T>
struct alignas(CACHE_LINE_SIZE) CacheLineAtomic {
    std::atomic<T> value;
    CacheLineAtomic() : value{} {}
    explicit CacheLineAtomic(T v) : value{v} {}

    // Forwarding methods for std::atomic API
    T load(std::memory_order order = std::memory_order_seq_cst) const noexcept {
        return value.load(order);
    }
    void store(T v, std::memory_order order = std::memory_order_seq_cst) noexcept {
        value.store(v, order);
    }
    T fetch_add(T arg, std::memory_order order = std::memory_order_seq_cst) noexcept {
        return value.fetch_add(arg, order);
    }
    T fetch_sub(T arg, std::memory_order order = std::memory_order_seq_cst) noexcept {
        return value.fetch_sub(arg, order);
    }
    bool compare_exchange_weak(T& expected, T desired,
                                std::memory_order success,
                                std::memory_order failure) noexcept {
        return value.compare_exchange_weak(expected, desired, success, failure);
    }
    T exchange(T desired, std::memory_order order = std::memory_order_seq_cst) noexcept {
        return value.exchange(desired, order);
    }
};

// ============================================================================
// DEFAULT CONFIG (used when caller passes NULL)
// ============================================================================

static const RiskConfig kDefaultConfig = {
    .max_notional_per_leg = 10000.0,
    .max_concurrent_orders = 5,
    .min_edge_bps = 1.0,
    .max_edge_bps = 0.0,
    .daily_loss_limit = -500.0,
    .max_slip_bps = 10.0,
    .max_order_latency_ms = 100.0,
    .max_data_gap_ms = 5000.0,
    .max_snap_age_ms = 1000.0,
    .max_consecutive_fails = 3,
    .max_consecutive_slow = 3,
    .max_exit_cost_bps = 50.0,
    .depth_factor = 0.7,
    .throttle_ns = 1000000ULL,    // 1ms
    .order_timeout_ns = 5000000000ULL,  // 5 seconds
    .max_exit_slip_bps = 100.0,   // 1% max slippage on exits
    .min_order_size_usd = 10.0,   // $10 minimum order
    .min_balance_buffer = 0.01,   // 1% buffer
};

// ============================================================================
// GLOBAL KILL SWITCH (system-wide, fail-closed)
// ============================================================================
static std::atomic<bool> g_kill_switch{false};
static char g_kill_switch_reason[128] = {0};

// ============================================================================
// RISK CONTEXT STRUCT (new API - eliminates global state)
// ============================================================================

#define CTX_SYMBOL_LIMITS_SLOTS 2048
#define CTX_MAX_FAIL_HISTORY 32

struct risk_ctx {
    RiskConfig config;

    // Symbol limits table
    struct {
        char symbol[32];
        symbol_limits_t limits;
    } symbol_limits[CTX_SYMBOL_LIMITS_SLOTS];
    int symbol_limits_count;

    // Exit state
    runtime_ctx *exit_rt;
    int exit_venue_id;
    int exit_start_ccy;
    double exit_fee_bps;
    venue_stream_t *venue;

    // Throttle (atomic for thread-safety)
    std::atomic<uint64_t> last_trade_ns;

    // Atomics (thread-safe counters)
    CacheLineAtomic<int> active_orders;
    CacheLineAtomic<double> daily_pnl;
    CacheLineAtomic<int> consecutive_fails;
    CacheLineAtomic<int> consecutive_slow;

    // Sliding window fail tracking
    std::array<std::atomic<uint64_t>, CTX_MAX_FAIL_HISTORY> fail_timestamps;
    std::atomic<uint64_t> fail_write_idx;
    std::atomic<bool> circuit_breaker_disabled;
};

void risk_kill_switch_trigger(const char *reason)
{
    bool expected = false;
    if (g_kill_switch.compare_exchange_strong(expected, true, std::memory_order_acq_rel)) {
        if (reason && reason[0]) {
            size_t len = strlen(reason);
            size_t copy_len = len < sizeof(g_kill_switch_reason) - 1 ? len : sizeof(g_kill_switch_reason) - 1;
            memcpy(g_kill_switch_reason, reason, copy_len);
            g_kill_switch_reason[copy_len] = '\0';
        } else {
            g_kill_switch_reason[0] = '\0';
        }
    }
}

bool risk_kill_switch_active(void)
{
    return g_kill_switch.load(std::memory_order_acquire);
}

const char* risk_kill_switch_reason(void)
{
    return g_kill_switch_reason[0] ? g_kill_switch_reason : "unknown";
}

void risk_kill_switch_reset(void)
{
    g_kill_switch.store(false, std::memory_order_release);
    g_kill_switch_reason[0] = '\0';
}

// ============================================================================
// CONTEXT CREATION/DESTRUCTION (new API)
// ============================================================================

risk_ctx* risk_ctx_create(const RiskConfig *cfg)
{
    risk_ctx *ctx = new (std::nothrow) risk_ctx{};
    if (!ctx)
        return nullptr;

    // Set config (use provided or defaults)
    if (cfg) {
        ctx->config = *cfg;
    } else {
        ctx->config = kDefaultConfig;
    }

    // Initialize counters
    ctx->active_orders.store(0, std::memory_order_relaxed);
    ctx->daily_pnl.store(0.0, std::memory_order_relaxed);
    ctx->consecutive_fails.store(0, std::memory_order_relaxed);
    ctx->consecutive_slow.store(0, std::memory_order_relaxed);

    // Initialize fail tracking
    ctx->fail_write_idx.store(0, std::memory_order_relaxed);
    ctx->circuit_breaker_disabled.store(false, std::memory_order_relaxed);
    for (auto &ts : ctx->fail_timestamps) {
        ts.store(0, std::memory_order_relaxed);
    }

    // Initialize other state
    ctx->symbol_limits_count = 0;
    ctx->exit_rt = nullptr;
    ctx->exit_venue_id = 0;
    ctx->exit_start_ccy = 0;
    ctx->exit_fee_bps = 0.0;
    ctx->venue = nullptr;
    ctx->last_trade_ns.store(0, std::memory_order_relaxed);

    return ctx;
}

void risk_ctx_destroy(risk_ctx *ctx)
{
    if (ctx) {
        delete ctx;
    }
}

RiskConfig risk_ctx_get_config(const risk_ctx *ctx)
{
    if (ctx)
        return ctx->config;
    return kDefaultConfig;
}

// ============================================================================
// CONTEXT-AWARE API IMPLEMENTATIONS
// ============================================================================

// --- Setup ---
void risk_ctx_set_runtime(risk_ctx *ctx, runtime_ctx *rt, int venue_id, int start_ccy, double fee_bps)
{
    if (!ctx) [[unlikely]] return;
    ctx->exit_rt = rt;
    ctx->exit_venue_id = venue_id;
    ctx->exit_start_ccy = start_ccy;
    if (fee_bps > 0.0)
        ctx->exit_fee_bps = fee_bps;
    else if (ctx->venue && ctx->venue->get_taker_fee_bps)
        ctx->exit_fee_bps = ctx->venue->get_taker_fee_bps(ctx->venue);
}

void risk_ctx_set_venue(risk_ctx *ctx, venue_stream_t *venue)
{
    if (!ctx) [[unlikely]] return;
    ctx->venue = venue;
    if (venue && venue->get_taker_fee_bps) {
        double venue_fee = venue->get_taker_fee_bps(venue);
        if (venue_fee > 0.0)
            ctx->exit_fee_bps = venue_fee;
    }
}

// --- Pre-trade Checks ---
bool risk_ctx_check_notional(risk_ctx *ctx, double notional)
{
    if (!ctx) return false;
    if (ctx->config.max_notional_per_leg <= 0.0)
        return true;
    return notional <= ctx->config.max_notional_per_leg;
}

bool risk_ctx_check_edge(risk_ctx *ctx, double edge_bps)
{
    if (!ctx) return false;
    if (ctx->config.max_edge_bps > 0.0 && edge_bps > ctx->config.max_edge_bps)
        return false;
    return edge_bps >= ctx->config.min_edge_bps;
}

bool risk_ctx_check_slip(risk_ctx *ctx, double plan_px, double fill_px)
{
    if (!ctx) return false;
    if (ctx->config.max_slip_bps <= 0.0)
        return true;
    double slip = risk_slip_bps(plan_px, fill_px);
    return slip <= ctx->config.max_slip_bps;
}

// --- Symbol Limits (context-local table) ---
static int ctx_find_symbol_slot(risk_ctx *ctx, const char *symbol)
{
    if (!ctx || !symbol) [[unlikely]] return -1;
    uint64_t hash = risk_symbol_hash(symbol);
    size_t start_slot = hash & (CTX_SYMBOL_LIMITS_SLOTS - 1);
    for (size_t i = 0; i < CTX_SYMBOL_LIMITS_SLOTS; ++i) {
        size_t slot = (start_slot + i) & (CTX_SYMBOL_LIMITS_SLOTS - 1);
        if (ctx->symbol_limits[slot].symbol[0] == '\0')
            return -1;
        if (strcmp(ctx->symbol_limits[slot].symbol, symbol) == 0)
            return (int)slot;
    }
    return -1;
}

static int ctx_find_or_create_slot(risk_ctx *ctx, const char *symbol)
{
    if (!ctx || !symbol) [[unlikely]] return -1;
    uint64_t hash = risk_symbol_hash(symbol);
    size_t start_slot = hash & (CTX_SYMBOL_LIMITS_SLOTS - 1);
    for (size_t i = 0; i < CTX_SYMBOL_LIMITS_SLOTS; ++i) {
        size_t slot = (start_slot + i) & (CTX_SYMBOL_LIMITS_SLOTS - 1);
        if (ctx->symbol_limits[slot].symbol[0] == '\0') [[unlikely]] {
            // memcpy + null term is faster than strncpy for fixed-size buffers
            size_t len = strlen(symbol);
            size_t max_len = sizeof(ctx->symbol_limits[slot].symbol) - 1;
            size_t copy_len = len < max_len ? len : max_len;
            memcpy(ctx->symbol_limits[slot].symbol, symbol, copy_len);
            ctx->symbol_limits[slot].symbol[copy_len] = '\0';
            ctx->symbol_limits_count++;
            return (int)slot;
        }
        if (strcmp(ctx->symbol_limits[slot].symbol, symbol) == 0)
            return (int)slot;  // Hash table: match likely on early probes but not every iteration
    }
    return -1;
}

void risk_ctx_set_symbol_limits(risk_ctx *ctx, const char *symbol, const symbol_limits_t *limits)
{
    if (!ctx || !symbol || !limits) [[unlikely]] return;
    int slot = ctx_find_or_create_slot(ctx, symbol);
    if (slot < 0) {
        fprintf(stderr, "[RISK] Context symbol limits table full, cannot add: %s\n", symbol);
        return;
    }
    ctx->symbol_limits[slot].limits = *limits;
}

symbol_limits_t risk_ctx_get_symbol_limits(risk_ctx *ctx, const char *symbol)
{
    if (!ctx || !symbol)
        return symbol_limits_default();
    int slot = ctx_find_symbol_slot(ctx, symbol);
    if (slot >= 0)
        return ctx->symbol_limits[slot].limits;

    symbol_limits_t lim = symbol_limits_default();
    if (symbol_limits_lookup(ctx->exit_venue_id, symbol, &lim)) {
        risk_ctx_set_symbol_limits(ctx, symbol, &lim);
    }
    return lim;
}

bool risk_ctx_check_min_notional(risk_ctx *ctx, const char *symbol, double qty, double price)
{
    if (!ctx || !symbol)
        return false;
    symbol_limits_t lim = risk_ctx_get_symbol_limits(ctx, symbol);
    if (lim.min_notional <= 0.0)
        return true;
    double notional = qty * price;
    return notional >= lim.min_notional;
}

// --- Order Lifecycle ---
void risk_ctx_order_sent(risk_ctx *ctx)
{
    if (!ctx) [[unlikely]] return;
    ctx->active_orders.fetch_add(1, std::memory_order_acq_rel);
}

void risk_ctx_order_done(risk_ctx *ctx, double realized_pnl)
{
    if (!ctx) return;
    ctx->active_orders.fetch_sub(1, std::memory_order_acq_rel);

    // Atomic add for double with backoff
    int spins = 0;
    double old_pnl = ctx->daily_pnl.load(std::memory_order_acquire);
    while (!ctx->daily_pnl.compare_exchange_weak(old_pnl, old_pnl + realized_pnl,
                                                  std::memory_order_acq_rel,
                                                  std::memory_order_relaxed)) {
        if (++spins > 16) {
            std::this_thread::yield();
            spins = 0;
        }
    }
    double new_pnl = old_pnl + realized_pnl;
    if (ctx->config.daily_loss_limit < 0.0 && new_pnl <= ctx->config.daily_loss_limit) {
        risk_kill_switch_trigger("daily_loss_limit");
    }
}

void risk_ctx_order_cancel(risk_ctx *ctx)
{
    if (!ctx) return;
    int old = ctx->active_orders.load(std::memory_order_acquire);
    if (old > 0)
        ctx->active_orders.fetch_sub(1, std::memory_order_acq_rel);
}

// --- Circuit Breaker ---
void risk_ctx_record_fail(risk_ctx *ctx)
{
    if (!ctx) return;
    ctx->consecutive_fails.fetch_add(1, std::memory_order_acq_rel);
    ctx->consecutive_slow.store(0, std::memory_order_release);

    uint64_t now_ns = ticks_now_ns();
    uint64_t idx = ctx->fail_write_idx.fetch_add(1, std::memory_order_relaxed) % CTX_MAX_FAIL_HISTORY;
    ctx->fail_timestamps[idx].store(now_ns, std::memory_order_relaxed);
}

void risk_ctx_record_slow(risk_ctx *ctx, double rtt_ms)
{
    if (!ctx) return;
    if (ctx->config.max_order_latency_ms > 0.0 && rtt_ms > ctx->config.max_order_latency_ms) [[unlikely]]
        ctx->consecutive_slow.fetch_add(1, std::memory_order_acq_rel);
    else
        ctx->consecutive_slow.store(0, std::memory_order_release);
}

void risk_ctx_record_success(risk_ctx *ctx)
{
    if (!ctx) return;
    ctx->consecutive_fails.store(0, std::memory_order_release);
    ctx->consecutive_slow.store(0, std::memory_order_release);
}

static int ctx_count_recent_fails(risk_ctx *ctx, uint64_t now_ns, uint64_t window_ns)
{
    if (!ctx) return 0;
    int count = 0;
    uint64_t cutoff = (now_ns > window_ns) ? (now_ns - window_ns) : 0;
    for (size_t i = 0; i < CTX_MAX_FAIL_HISTORY; ++i) {
        uint64_t ts = ctx->fail_timestamps[i].load(std::memory_order_relaxed);
        if (ts > cutoff) ++count;
    }
    return count;
}

bool risk_ctx_circuit_tripped(risk_ctx *ctx)
{
    if (!ctx) return true;
    if (ctx->circuit_breaker_disabled.load(std::memory_order_relaxed))
        return false;
    uint64_t now_ns = ticks_now_ns();
    uint64_t window_ns = 60ULL * 1000000000ULL;
    int recent_fails = ctx_count_recent_fails(ctx, now_ns, window_ns);
    return (recent_fails >= 5);
}

arb_error_t risk_ctx_circuit_check(risk_ctx *ctx)
{
    if (!ctx) return ARB_ERR_INVALID_ARG;

    if (ctx->config.max_consecutive_fails > 0) {
        int fails = ctx->consecutive_fails.load(std::memory_order_acquire);
        if (fails >= ctx->config.max_consecutive_fails)
            return ARB_ERR_CONSECUTIVE_FAILS;
    }
    if (ctx->config.max_consecutive_slow > 0) {
        int slow = ctx->consecutive_slow.load(std::memory_order_acquire);
        if (slow >= ctx->config.max_consecutive_slow)
            return ARB_ERR_CONSECUTIVE_SLOW;
    }
    if (risk_ctx_circuit_tripped(ctx))
        return ARB_ERR_CIRCUIT_BREAKER;
    return ARB_OK;
}

// --- Quote Helpers (context-aware) ---
static bool ctx_get_quote(risk_ctx *ctx, int from_ccy, int to_ccy, double *bid, double *ask, uint64_t *ts)
{
    if (!ctx || !ctx->exit_rt)
        return false;
    return runtime_venue_best(ctx->exit_rt, ctx->exit_venue_id, from_ccy, to_ccy, bid, ask, ts) != 0;
}

// --- Triangle Validation ---
arb_error_t risk_ctx_quotes_check(risk_ctx *ctx, int mid_ccy, int end_ccy, int *out_failed_leg)
{
    if (!ctx) return ARB_ERR_INVALID_ARG;

    int start = ctx->exit_start_ccy;
    double bid, ask;
    uint64_t ts;

    if (!ctx_get_quote(ctx, start, mid_ccy, &bid, &ask, &ts) || !(bid > 0.0) || !(ask > 0.0)) {
        if (out_failed_leg) *out_failed_leg = 0;
        return ARB_ERR_QUOTE_INVALID;
    }
    if (!ctx_get_quote(ctx, mid_ccy, end_ccy, &bid, &ask, &ts) || !(bid > 0.0) || !(ask > 0.0)) {
        if (out_failed_leg) *out_failed_leg = 1;
        return ARB_ERR_QUOTE_INVALID;
    }
    if (!ctx_get_quote(ctx, end_ccy, start, &bid, &ask, &ts) || !(bid > 0.0) || !(ask > 0.0)) {
        if (out_failed_leg) *out_failed_leg = 2;
        return ARB_ERR_QUOTE_INVALID;
    }
    return ARB_OK;
}

arb_error_t risk_ctx_data_fresh_check(risk_ctx *ctx, int mid_ccy, int end_ccy, int *out_stale_leg)
{
    if (!ctx) return ARB_ERR_INVALID_ARG;
    if (ctx->config.max_data_gap_ms <= 0.0)
        return ARB_OK;

    int start = ctx->exit_start_ccy;
    double bid, ask;
    uint64_t ts;
    uint64_t now_ns = ticks_now_ns();

    if (ctx_get_quote(ctx, start, mid_ccy, &bid, &ask, &ts) && ts > 0 && now_ns > ts) {
        double age_ms = (double)(now_ns - ts) / 1e6;
        if (age_ms > ctx->config.max_data_gap_ms) {
            if (out_stale_leg) *out_stale_leg = 0;
            return ARB_ERR_DATA_STALE;
        }
    }
    if (ctx_get_quote(ctx, mid_ccy, end_ccy, &bid, &ask, &ts) && ts > 0 && now_ns > ts) {
        double age_ms = (double)(now_ns - ts) / 1e6;
        if (age_ms > ctx->config.max_data_gap_ms) {
            if (out_stale_leg) *out_stale_leg = 1;
            return ARB_ERR_DATA_STALE;
        }
    }
    if (ctx_get_quote(ctx, end_ccy, start, &bid, &ask, &ts) && ts > 0 && now_ns > ts) {
        double age_ms = (double)(now_ns - ts) / 1e6;
        if (age_ms > ctx->config.max_data_gap_ms) {
            if (out_stale_leg) *out_stale_leg = 2;
            return ARB_ERR_DATA_STALE;
        }
    }
    return ARB_OK;
}

arb_error_t risk_ctx_validate_triangle_check(risk_ctx *ctx, int mid_ccy, int end_ccy, arb_error_info_t *out_info)
{
    if (!ctx) return ARB_ERR_INVALID_ARG;

    arb_error_t err;
    int failed_leg = -1;

    err = risk_ctx_quotes_check(ctx, mid_ccy, end_ccy, &failed_leg);
    if (arb_failed(err)) {
        if (out_info) { out_info->code = err; out_info->leg_idx = failed_leg; }
        return err;
    }
    err = risk_ctx_data_fresh_check(ctx, mid_ccy, end_ccy, &failed_leg);
    if (arb_failed(err)) {
        if (out_info) { out_info->code = err; out_info->leg_idx = failed_leg; }
        return err;
    }
    err = risk_ctx_circuit_check(ctx);
    if (arb_failed(err)) {
        if (out_info) { out_info->code = err; out_info->leg_idx = -1; }
        return err;
    }
    return ARB_OK;
}

// --- Exit Planning (context-aware) ---
static double ctx_max_quote_age_ms(const risk_ctx *ctx)
{
    if (!ctx)
        return 0.0;
    if (ctx->config.max_data_gap_ms > 0.0)
        return ctx->config.max_data_gap_ms;
    return ctx->config.max_snap_age_ms > 0.0 ? ctx->config.max_snap_age_ms : 0.0;
}

static bool ctx_quote_fresh(const risk_ctx *ctx, uint64_t ts)
{
    double max_age_ms = ctx_max_quote_age_ms(ctx);
    if (max_age_ms <= 0.0 || ts == 0)
        return true;
    uint64_t now = ticks_now_ns();
    if (now < ts)
        return true;
    double age_ms = (double)(now - ts) / 1e6;
    return age_ms <= max_age_ms;
}

static double ctx_get_bid(risk_ctx *ctx, int from_ccy, int to_ccy)
{
    if (!ctx || !ctx->exit_rt) return 0.0;
    double bid = 0.0, ask = 0.0;
    uint64_t ts = 0;
    if (runtime_venue_best(ctx->exit_rt, ctx->exit_venue_id, from_ccy, to_ccy, &bid, &ask, &ts)) {
        if (!ctx_quote_fresh(ctx, ts))
            return 0.0;
        return bid;
    }
    return 0.0;
}

static double ctx_calc_spread_bps(risk_ctx *ctx, int from_ccy, int to_ccy)
{
    if (!ctx || !ctx->exit_rt) return 0.0;
    double bid = 0.0, ask = 0.0;
    uint64_t ts = 0;
    if (!runtime_venue_best(ctx->exit_rt, ctx->exit_venue_id, from_ccy, to_ccy, &bid, &ask, &ts))
        return 0.0;
    if (!ctx_quote_fresh(ctx, ts))
        return 0.0;
    if (!(bid > 0.0) || !(ask > 0.0)) return 0.0;
    double mid = (bid + ask) / 2.0;
    return ((ask - bid) / mid) * BPS_SCALE;
}

static double ctx_calc_exit_cost_single(risk_ctx *ctx, int from_ccy, int to_ccy, double fee_bps)
{
    double spread = ctx_calc_spread_bps(ctx, from_ccy, to_ccy);
    return (spread / 2.0) + fee_bps;
}

triangle_exits_t risk_ctx_plan_exits(risk_ctx *ctx, int mid_ccy, int end_ccy)
{
    triangle_exits_t out;
    memset(&out, 0, sizeof(out));
    if (!ctx || !ctx->exit_rt)
        return out;

    int start = ctx->exit_start_ccy;
    double fee = ctx->exit_fee_bps;

    out.start_ccy = start;
    out.mid_ccy = mid_ccy;
    out.end_ccy = end_ccy;
    out.computed_ns = ticks_now_ns();

    double mid_start_bid = ctx_get_bid(ctx, mid_ccy, start);
    double end_start_bid = ctx_get_bid(ctx, end_ccy, start);
    double mid_end_bid = ctx_get_bid(ctx, mid_ccy, end_ccy);
    double end_mid_bid = ctx_get_bid(ctx, end_ccy, mid_ccy);

    // Exit from MID
    out.from_mid.via_ccy = -1;
    if (mid_start_bid > 0.0)
        out.from_mid.direct_cost_bps = ctx_calc_exit_cost_single(ctx, mid_ccy, start, fee);
    else
        out.from_mid.direct_cost_bps = INVALID_COST;

    if (mid_end_bid > 0.0 && end_start_bid > 0.0) {
        double cost1 = ctx_calc_exit_cost_single(ctx, mid_ccy, end_ccy, fee);
        double cost2 = ctx_calc_exit_cost_single(ctx, end_ccy, start, fee);
        out.from_mid.via_cost_bps = cost1 + cost2;
        out.from_mid.via_ccy = end_ccy;
    } else {
        out.from_mid.via_cost_bps = INVALID_COST;
    }
    out.from_mid.use_via = (out.from_mid.via_cost_bps < out.from_mid.direct_cost_bps) ? 1 : 0;

    // Exit from END
    out.from_end.via_ccy = -1;
    if (end_start_bid > 0.0)
        out.from_end.direct_cost_bps = ctx_calc_exit_cost_single(ctx, end_ccy, start, fee);
    else
        out.from_end.direct_cost_bps = INVALID_COST;

    if (end_mid_bid > 0.0 && mid_start_bid > 0.0) {
        double cost1 = ctx_calc_exit_cost_single(ctx, end_ccy, mid_ccy, fee);
        double cost2 = ctx_calc_exit_cost_single(ctx, mid_ccy, start, fee);
        out.from_end.via_cost_bps = cost1 + cost2;
        out.from_end.via_ccy = mid_ccy;
    } else {
        out.from_end.via_cost_bps = INVALID_COST;
    }
    out.from_end.use_via = (out.from_end.via_cost_bps < out.from_end.direct_cost_bps) ? 1 : 0;

    double cost_mid = out.from_mid.use_via ? out.from_mid.via_cost_bps : out.from_mid.direct_cost_bps;
    double cost_end = out.from_end.use_via ? out.from_end.via_cost_bps : out.from_end.direct_cost_bps;
    out.max_exit_cost_bps = (cost_mid > cost_end) ? cost_mid : cost_end;
    out.valid = (!isnan(cost_mid) && !isnan(cost_end)) ? 1 : 0;

    return out;
}

double risk_ctx_exit_cost(risk_ctx *ctx, const triangle_exits_t *plan, int leg_completed)
{
    (void)ctx;
    if (!plan || !plan->valid)
        return INVALID_COST;
    if (leg_completed == 1)
        return plan->from_mid.use_via ? plan->from_mid.via_cost_bps : plan->from_mid.direct_cost_bps;
    if (leg_completed == 2)
        return plan->from_end.use_via ? plan->from_end.via_cost_bps : plan->from_end.direct_cost_bps;
    return 0.0;
}

bool risk_ctx_should_abort(risk_ctx *ctx, const triangle_exits_t *plan, int leg_completed)
{
    if (!ctx) return true;
    if (!plan || !plan->valid) return true;
    double max_cost = ctx->config.max_exit_cost_bps > 0.0 ? ctx->config.max_exit_cost_bps : 50.0;
    return risk_ctx_exit_cost(ctx, plan, leg_completed) > max_cost;
}

// --- Throttle ---
arb_error_t risk_ctx_can_trade_check(risk_ctx *ctx, uint64_t now_ns)
{
    if (!ctx) return ARB_ERR_INVALID_ARG;
    uint64_t throttle = ctx->config.throttle_ns > 0 ? ctx->config.throttle_ns : 1000000ULL;
    if (throttle == 0) return ARB_OK;
    uint64_t last = ctx->last_trade_ns.load(std::memory_order_acquire);
    if (last == 0) return ARB_OK;
    if ((now_ns - last) >= throttle) return ARB_OK;
    return ARB_ERR_THROTTLE;
}

void risk_ctx_mark_traded(risk_ctx *ctx, uint64_t now_ns)
{
    if (!ctx) return;
    ctx->last_trade_ns.store(now_ns, std::memory_order_release);
}

// --- Combined Gate ---
arb_error_t risk_ctx_pre_execute_check(risk_ctx *ctx, int mid_ccy, int end_ccy, uint64_t now_ns, arb_error_info_t *out_info)
{
    if (!ctx) return ARB_ERR_INVALID_ARG;
    if (risk_kill_switch_active()) {
        if (out_info) { out_info->code = ARB_ERR_KILL_SWITCH; out_info->leg_idx = -1; }
        return ARB_ERR_KILL_SWITCH;
    }

    arb_error_t err = risk_ctx_can_trade_check(ctx, now_ns);
    if (arb_failed(err)) {
        if (out_info) { out_info->code = err; out_info->leg_idx = -1; }
        return err;
    }
    if (ctx->config.daily_loss_limit < 0.0) {
        double pnl = ctx->daily_pnl.load(std::memory_order_acquire);
        if (pnl <= ctx->config.daily_loss_limit) {
            if (out_info) {
                out_info->code = ARB_ERR_DAILY_LOSS_LIMIT;
                out_info->leg_idx = -1;
                out_info->threshold = ctx->config.daily_loss_limit;
                out_info->observed = pnl;
            }
            return ARB_ERR_DAILY_LOSS_LIMIT;
        }
    }
    if (ctx->config.max_concurrent_orders > 0) {
        int active = ctx->active_orders.load(std::memory_order_acquire);
        if (active >= ctx->config.max_concurrent_orders) {
            if (out_info) {
                out_info->code = ARB_ERR_MAX_CONCURRENT_ORDERS;
                out_info->leg_idx = -1;
                out_info->threshold = (double)ctx->config.max_concurrent_orders;
                out_info->observed = (double)active;
            }
            return ARB_ERR_MAX_CONCURRENT_ORDERS;
        }
    }
    err = risk_ctx_validate_triangle_check(ctx, mid_ccy, end_ccy, out_info);
    if (arb_failed(err)) {
        if (err == ARB_ERR_CIRCUIT_BREAKER) {
            risk_kill_switch_trigger("circuit_breaker");
        } else if (err == ARB_ERR_CONSECUTIVE_FAILS) {
            risk_kill_switch_trigger("consecutive_fails");
        }
        return err;
    }

    return ARB_OK;
}

bool risk_ctx_pre_execute(risk_ctx *ctx, int mid_ccy, int end_ccy, uint64_t now_ns)
{
    return risk_ctx_pre_execute_check(ctx, mid_ccy, end_ccy, now_ns, NULL) == ARB_OK;
}

// --- Post-Leg Tracking ---
void risk_ctx_post_leg(risk_ctx *ctx, int leg_num, double rtt_ms, double slip_bps, bool success)
{
    (void)leg_num;
    (void)slip_bps;
    if (!ctx) return;
    risk_ctx_record_slow(ctx, rtt_ms);
    if (success)
        risk_ctx_record_success(ctx);
    else
        risk_ctx_record_fail(ctx);
}

// ============================================================================
// INITIALIZATION (backwards-compatible - uses global state)
// ============================================================================

// FNV-1a hash for strings (fast, good distribution)
static uint64_t risk_symbol_hash(const char *symbol)
{
    if (!symbol)
        return 0;

    uint64_t hash = 14695981039346656037ULL;  // FNV offset basis
    while (*symbol)
    {
        hash ^= (uint64_t)(unsigned char)*symbol++;
        hash *= 1099511628211ULL;  // FNV prime
    }
    return hash;
}

// ============================================================================
// SLIPPAGE
// ============================================================================

static double risk_slip_bps(double plan_px, double fill_px)
{
    if (!(plan_px > 0.0) || !(fill_px > 0.0))
        return 0.0;
    double diff = (fill_px - plan_px) / plan_px;
    return diff * BPS_SCALE;
}

// ============================================================================
// DEPTH SIMULATION - Now in trading/depth_simulator.cpp
// ============================================================================
// Functions moved: depth_snapshot_create, depth_snapshot_free, walk_book_by_qty,
// walk_book_by_cost, depth_simulate_route, depth_find_max_size,
// simulate_single_leg_exit, simulate_two_leg_exit, risk_analyze_exit_with_depth,
// simulate_n_leg_exit, depth_find_all_exit_paths
