// run_bot: venue-agnostic bootstrap (multi-venue, crypto-focused)
// Using event-driven venue_stream_t interface
// OPTIMIZED: Uses sync eval (~80ns) + direct order execution (no queue)

// macOS requires _DARWIN_C_SOURCE for full socket API (SO_NOSIGPIPE, etc.)
#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#endif
#define _POSIX_C_SOURCE 200809L

// System headers required before Boost ASIO on macOS
#include <sys/types.h>
#include <sys/socket.h>
#include <netinet/in.h>
#include <netdb.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdbool.h>
#include <time.h>
#include "utils/units.h"
#include <pthread.h>
#include <vector>
#include <string>
#include <algorithm>
#include <ctype.h>
#include <math.h>
#include <unordered_map>
#include <unordered_set>
#include <mutex>
#include <deque>
#include <array>
#include <chrono>
#include <atomic>
#include <memory>
#include <thread>
#include <signal.h>
#include <exception>
#include <execinfo.h>
#include <unistd.h>

// Busy-poll intrinsics
#if defined(__x86_64__) || defined(_M_X64)
#include <immintrin.h>
#elif defined(__aarch64__)
// ARM uses inline asm for yield
#endif

#include "runtime/runtime.h"
#include "core/config/params.h"
#include "runtime/runtime_internal.h"  // For runtime_ctx struct access
#include "utils/ringbuffer.h"
#include "engine/results.h"
#include "utils/ticks.h"
#include "engine/routes.h"
#include "trading_bot.h"
#include "arb_coordinator.h"
#include "pair_arb_planner.h"
#include "pair_arb_coordinator.h"
#include "pair_arb_depth_verifier.h"
#include "pair_arb/pair_eval.h"  // T3 Fast Path: PairArbCache
#include "instrument_registry.h"
#include "config/config.h"
#include "venue/venue_symbol_normalizer.h"
#include "venue/venue_stream.h"
#if defined(COINBASE_USOCKET_ONLY)
#include "coinbase_adapter.h"
#elif defined(BINANCE_SBE_USOCKET_ONLY)
#include "binance_sbe_adapter.h"
#elif defined(OKX_USOCKET_ONLY)
#include "okx_adapter.h"
#else
#include "binance_adapter.h"
#include "kraken_adapter.h"
#include "coinbase_adapter.h"
#include "okx_adapter.h"
#endif
#include "cpu_affinity.h"
#include "tsc_timer.h"
#include "core/utils/timer.h"
#include "adapters/common/http/http_client.h"
#include "adapters/common/adapter_state.h"
#include <curl/curl.h>
#include "order_executor.h"
#include "trade_log.h"
#include "order_journal.h"
#include "adapters/order_event_bus/order_event_bus_core.h"
#include "health/health_check.h"
#include "health/metrics.h"
#include "balance_cache.h"
#include "inventory_ledger.h"
#include "types.h"
#include "loop/statistics.h"
#include "events/order_state.h"
#include "events/order_handler.h"
#include "init/venue_init.h"
#include "events/hft_eval.h"
#include "init/startup_reconcile.h"
#include "init/bootstrap.h"
#include "utils/logger.h"
#include "utils/async_logger.h"

// New HFT executors
#include "trading/execution/pair_arb_executor.h"
#include "trading/execution/order_send_wrappers.h"
#include "trading/risk/risk_controller.h"
#include "trading/risk/balance_poller.h"

// =============================================================================
// Global State
// =============================================================================

static_assert(!params::apps::ENABLE_ASYNC_ENGINE_EVAL,
              "Async engine eval must remain disabled in sync-only mode.");
static_assert(!params::apps::ENABLE_BURST_EXECUTION,
              "Burst execution must remain disabled in sync-only mode.");

static runtime_ctx *g_ctx = nullptr;

// Graceful shutdown flag
static std::atomic<bool> g_shutdown_requested{false};
static std::atomic<bool> g_kill_switch_handled{false};

// Sync-only mode: no triangle signal bridge or burst execution.

// =============================================================================
// Order Event State and Handler
// =============================================================================
// Order state types (OrderState, OrderStreamState) are in types.h
// Order state tracking is in events/order_state.h (order_state:: namespace)
// Order event processing is in events/order_handler.h (order_handler:: namespace)
using namespace order_state;
using namespace order_handler;
using namespace venue_init;
using namespace hft_eval;

// Per-venue IO: each adapter owns its own io_context + thread(s).

static void signal_handler(int sig) {
    (void)sig;
    fprintf(stderr, "\n🛑 Shutdown requested (signal %d)...\n", sig);
    g_shutdown_requested.store(true, std::memory_order_release);
}

static void install_terminate_handler() {
    const char *env = getenv("HFT_TERMINATE_BACKTRACE");
    if (!env || !*env || strcmp(env, "0") == 0) {
        return;
    }
    std::set_terminate([]() {
        fprintf(stderr, "terminate called (thread=%lu)\n",
                (unsigned long)pthread_self());
        void *bt[params::buffers::BACKTRACE_FRAME_COUNT];
        int n = backtrace(bt, params::buffers::BACKTRACE_FRAME_COUNT);
        backtrace_symbols_fd(bt, n, STDERR_FILENO);
        std::_Exit(1);
    });
}

// =============================================================================
// Statistics
// =============================================================================
// HFT callbacks (on_quote, on_balance, etc.) are in events/hft_eval.h (hft_eval:: namespace)
// All statistics counters (g_sync_eval_count, g_opportunities_*, g_latency_*,
// g_quotes_*, g_edge_buckets, etc.) are defined in loop/statistics.h (stats:: namespace)
// Types (VenueCtx, RouteStats, VenueRouteStats, StageSnapshot) are in types.h
using namespace stats;  // Import stats namespace for convenient access to counters

// Venue initialization functions (cancel_all_orders, create_stream, etc.)
// are in init/venue_init.h (venue_init:: namespace)

// =============================================================================
// Utility Functions
// =============================================================================

static uint64_t now_ns() {
    return timer::mono_ns();
}

static uint64_t metrics_now_ns() {
    return stats::metrics_valid() ? timer::mono_ns_fast() : timer::mono_ns();
}

static bool metrics_percentile_selftest(char* reason, size_t len) {
    {
        const uint64_t samples[] = {10, 20, 30, 40, 50, 60, 70, 80, 90, 100};
        auto stats = compute_latency_stats_from_samples(samples, 10);
        if (stats.count != 10 || stats.p50_ns != 50 || stats.p90_ns != 90 ||
            stats.p99_ns != 100 || stats.p999_ns != 100) {
            snprintf(reason, len, "percentiles mismatch (uniform 10..100)");
            return false;
        }
    }
    {
        const uint64_t samples[] = {5, 5, 5, 5};
        auto stats = compute_latency_stats_from_samples(samples, 4);
        if (stats.count != 4 || stats.p50_ns != 5 || stats.p90_ns != 5 ||
            stats.p99_ns != 5 || stats.p999_ns != 5) {
            snprintf(reason, len, "percentiles mismatch (constant)");
            return false;
        }
    }
    {
        const uint64_t sample = 42;
        auto stats = compute_latency_stats_from_samples(&sample, 1);
        if (stats.count != 1 || stats.p50_ns != 42 || stats.p90_ns != 42 ||
            stats.p99_ns != 42 || stats.p999_ns != 42) {
            snprintf(reason, len, "percentiles mismatch (single)");
            return false;
        }
    }
    return true;
}

static bool metrics_window_selftest(char* reason, size_t len) {
    reset_latency_windows_for_test();
    const uint64_t samples[] = {1, 2, 3, 4, 5};
    for (uint64_t v : samples) {
        record_rx_to_parsed_ns(v);
    }
    auto stats = latency_window_stats(LatencyMetricId::RxToParsed);
    if (stats.count != 5 || stats.p50_ns != 3 || stats.p90_ns != 5 ||
        stats.p99_ns != 5 || stats.p999_ns != 5) {
        snprintf(reason, len, "latency window mismatch (ring)");
        return false;
    }
    reset_latency_windows_for_test();
    return true;
}

static bool metrics_selftest_run(char* reason, size_t len) {
    if (!tsc_available()) {
        snprintf(reason, len, "TSC unavailable");
        return false;
    }

    const uint64_t freq_hz = tsc_frequency_hz();
    if (freq_hz < 500'000'000ULL || freq_hz > 10'000'000'000ULL) {
        snprintf(reason, len, "TSC frequency out of range: %llu Hz",
                      (unsigned long long)freq_hz);
        return false;
    }

    const uint64_t overhead_cycles = tsc_overhead_cycles();
    if (overhead_cycles == 0 || overhead_cycles > 1000) {
        snprintf(reason, len, "TSC overhead cycles invalid: %llu",
                      (unsigned long long)overhead_cycles);
        return false;
    }
    const double overhead_ns = overhead_cycles * tsc_ns_per_cycle();
    if (!(overhead_ns > 0.0)) {
        snprintf(reason, len, "TSC overhead ns invalid");
        return false;
    }

    // Monotonicity check (~1s)
    uint64_t last = tsc_cycles();
    auto mono_start = std::chrono::steady_clock::now();
    const auto mono_end = mono_start + std::chrono::seconds(1);
    while (std::chrono::steady_clock::now() < mono_end) {
        uint64_t cur = tsc_cycles();
        if (cur < last) {
            snprintf(reason, len, "TSC went backwards");
            return false;
        }
        last = cur;
    }

    // Drift check vs monotonic clock (>=200ms)
    auto drift_start = std::chrono::steady_clock::now();
    uint64_t tsc_start = tsc_cycles();
    const auto drift_end_target = drift_start + std::chrono::milliseconds(250);
    while (std::chrono::steady_clock::now() < drift_end_target) {
        __asm__ __volatile__ ("" ::: "memory");
    }
    uint64_t tsc_end = tsc_cycles();
    auto drift_end = std::chrono::steady_clock::now();
    uint64_t wall_ns = static_cast<uint64_t>(
        std::chrono::duration_cast<std::chrono::nanoseconds>(drift_end - drift_start).count());
    uint64_t tsc_ns = tsc_to_ns_fast(tsc_end - tsc_start);
    double drift = wall_ns > 0 ? fabs((double)tsc_ns - (double)wall_ns) / (double)wall_ns : 1.0;
    if (drift > 0.01) {
        snprintf(reason, len, "TSC drift too high: %.4f", drift);
        return false;
    }

    if (!metrics_percentile_selftest(reason, len)) {
        return false;
    }
    if (!metrics_window_selftest(reason, len)) {
        return false;
    }

    return true;
}

static std::string_view venue_key_for_symbols(std::string_view name) {
    if (name.find("binance") != std::string_view::npos) return "binance";
    if (name.find("kraken") != std::string_view::npos) return "kraken";
    if (name.find("coinbase") != std::string_view::npos) return "coinbase";
    if (name.find("okx") != std::string_view::npos) return "okx";
    if (name.find("bybit") != std::string_view::npos) return "bybit";
    if (name.find("kucoin") != std::string_view::npos) return "kucoin";
    if (name.find("gateio") != std::string_view::npos) return "gateio";
    return name;
}

static void prune_instruments_from_metadata(std::vector<VenueCtx> &venues) {
    if (!params::apps::PRUNE_MISSING_PAIRS) {
        return;
    }

    for (auto &v : venues) {
        const std::string_view venue_key = venue_key_for_symbols(v.name);
        if (venue_key == "coinbase") {
            log_warn("prune", "skip_coinbase", "venue=%s instruments=%zu",
                     v.name.c_str(), v.instruments.size());
            continue;
        }
        if (!v.stream || !v.stream->get_adapter_state) {
            continue;
        }
        auto *state = static_cast<adapter::CommonState*>(v.stream->get_adapter_state(v.stream));
        if (!state) {
            continue;
        }

        std::lock_guard<std::mutex> lock(state->meta_mtx);
        if (state->meta.empty()) {
            log_warn("prune", "meta_empty", "venue=%s", v.name.c_str());
            continue;
        }

        const size_t before = v.instruments.size();
        size_t missing = 0;
        size_t sample_count = 0;
        std::string sample;
        sample.reserve(params::buffers::TEMP_FORMAT_BUFFER * 4);
        std::vector<std::string> kept;
        kept.reserve(before);

        for (const auto &sym : v.instruments) {
            std::string venue_sym = sym_to_venue(sym, venue_key);
            if (state->meta.find(venue_sym) != state->meta.end()) {
                kept.push_back(sym);
                continue;
            }
            ++missing;
            if (sample_count < params::apps::PRUNE_SAMPLE_LIMIT) {
                if (!sample.empty()) sample += ", ";
                sample += sym;
                ++sample_count;
            }
        }

        if (kept.empty()) {
            log_warn("prune", "all_missing", "venue=%s before=%zu sample=[%s]",
                     v.name.c_str(), before, sample.c_str());
            continue;
        }
        if (kept.size() == before) {
            log_event("prune", "no_changes", "venue=%s total=%zu",
                      v.name.c_str(), before);
            continue;
        }

        v.instruments.swap(kept);
        log_warn("prune", "applied", "venue=%s kept=%zu dropped=%zu sample=[%s]",
                 v.name.c_str(), v.instruments.size(), missing, sample.c_str());
    }
}

static void log_triangle_missing_summary(const runtime_ctx *ctx) {
    if (!params::apps::TRI_DEBUG_MISSING_LEGS || !ctx) {
        return;
    }

    fprintf(stderr, "TRI leg presence (bid+ask required; inverse via book OK) [leg1=start->mid leg2=mid->end leg3=end->start]:\n");
    for (const auto &vstats : g_route_stats_by_venue) {
        const size_t total_routes = vstats.route_mid_end.size() / 2;
        if (total_routes == 0) {
            fprintf(stderr, "  %s (id=%d, start=%s): no routes\n",
                    vstats.venue_name.c_str(), vstats.venue_id, vstats.start_ccy.c_str());
            continue;
        }

        int start_idx = runtime_get_ccy_index(ctx, vstats.start_ccy.c_str());
        if (start_idx < 0) {
            fprintf(stderr, "  %s (id=%d, start=%s): start_ccy_missing\n",
                    vstats.venue_name.c_str(), vstats.venue_id, vstats.start_ccy.c_str());
            continue;
        }

        uint64_t ok = 0;
        uint64_t missing_any = 0;
        uint64_t missing_two_or_more = 0;
        uint64_t missing_all = 0;
        uint64_t missing_leg1 = 0;
        uint64_t missing_leg2 = 0;
        uint64_t missing_leg3 = 0;
        struct MissingSample {
            size_t route;
            uint8_t mask;
        };
        std::array<MissingSample, params::apps::TRI_DEBUG_SAMPLE_LIMIT> samples{};
        size_t sample_count = 0;

        for (size_t r = 0; r < total_routes; ++r) {
            int mid_i0 = vstats.route_mid_end[2 * r];
            int end_i0 = vstats.route_mid_end[2 * r + 1];

            bool leg1_ok = runtime_venue_best(ctx, vstats.venue_id, start_idx, mid_i0,
                                              nullptr, nullptr, nullptr) != 0;
            bool leg2_ok = runtime_venue_best(ctx, vstats.venue_id, mid_i0, end_i0,
                                              nullptr, nullptr, nullptr) != 0;
            bool leg3_ok = runtime_venue_best(ctx, vstats.venue_id, end_i0, start_idx,
                                              nullptr, nullptr, nullptr) != 0;

            uint8_t mask = 0;
            if (!leg1_ok) mask |= 0x1;
            if (!leg2_ok) mask |= 0x2;
            if (!leg3_ok) mask |= 0x4;

            int missing = 0;
            if (!leg1_ok) { ++missing_leg1; ++missing; }
            if (!leg2_ok) { ++missing_leg2; ++missing; }
            if (!leg3_ok) { ++missing_leg3; ++missing; }

            if (missing == 0) {
                ++ok;
            } else {
                ++missing_any;
                if (missing >= 2) ++missing_two_or_more;
                if (missing == 3) ++missing_all;
                if (sample_count < samples.size()) {
                    samples[sample_count++] = MissingSample{r, mask};
                }
            }
        }

        fprintf(stderr,
                "  %s (id=%d, start=%s): total=%zu ok=%llu missing_any=%llu missing_2plus=%llu missing_all=%llu | miss_leg1=%llu miss_leg2=%llu miss_leg3=%llu\n",
                vstats.venue_name.c_str(), vstats.venue_id, vstats.start_ccy.c_str(),
                total_routes,
                (unsigned long long)ok,
                (unsigned long long)missing_any,
                (unsigned long long)missing_two_or_more,
                (unsigned long long)missing_all,
                (unsigned long long)missing_leg1,
                (unsigned long long)missing_leg2,
                (unsigned long long)missing_leg3);

        for (size_t i = 0; i < sample_count; ++i) {
            const size_t r = samples[i].route;
            const uint8_t mask = samples[i].mask;
            const char *route_name = (r < vstats.names.size()) ? vstats.names[r].c_str() : "route";
            char miss_buf[32];
            size_t w = 0;
            if (mask & 0x1) w += snprintf(miss_buf + w, sizeof(miss_buf) - w, "leg1");
            if (mask & 0x2) w += snprintf(miss_buf + w, sizeof(miss_buf) - w, "%sleg2", w ? "," : "");
            if (mask & 0x4) snprintf(miss_buf + w, sizeof(miss_buf) - w, "%sleg3", w ? "," : "");
            fprintf(stderr, "    sample r%zu %s missing=[%s]\n", r, route_name, miss_buf);
        }
    }
}

static void log_triangle_route_prices(const runtime_ctx *ctx) {
    if (!ctx) {
        return;
    }

    fprintf(stderr, "TRI route prices (bid=to per from, ask=from per to):\n");
    for (const auto &vstats : g_route_stats_by_venue) {
        const size_t total_routes = vstats.route_mid_end.size() / 2;
        if (total_routes == 0) {
            fprintf(stderr, "  %s (id=%d, start=%s): no routes\n",
                    vstats.venue_name.c_str(), vstats.venue_id, vstats.start_ccy.c_str());
            continue;
        }

        int start_idx = runtime_get_ccy_index(ctx, vstats.start_ccy.c_str());
        if (start_idx < 0) {
            fprintf(stderr, "  %s (id=%d, start=%s): start_ccy_missing\n",
                    vstats.venue_name.c_str(), vstats.venue_id, vstats.start_ccy.c_str());
            continue;
        }

        const size_t limit = std::min(total_routes, vstats.stats_len);
        fprintf(stderr, "  %s (id=%d, start=%s):\n",
                vstats.venue_name.c_str(), vstats.venue_id, vstats.start_ccy.c_str());

        auto fmt_price = [](char *out, size_t out_sz, int ok, double val) {
            if (!ok) {
                snprintf(out, out_sz, "NA");
            } else {
                snprintf(out, out_sz, "%.10g", val);
            }
        };

        for (size_t r = 0; r < limit; ++r) {
            int mid_i0 = vstats.route_mid_end[2 * r];
            int end_i0 = vstats.route_mid_end[2 * r + 1];

            const char *start_ccy = vstats.start_ccy.c_str();
            const char *mid_ccy = runtime_ccy_at(ctx, mid_i0);
            const char *end_ccy = runtime_ccy_at(ctx, end_i0);
            if (!mid_ccy) mid_ccy = "???";
            if (!end_ccy) end_ccy = "???";

            double b1 = 0.0, a1 = 0.0, b2 = 0.0, a2 = 0.0, b3 = 0.0, a3 = 0.0;
            int ok1 = runtime_venue_best(ctx, vstats.venue_id, start_idx, mid_i0, &b1, &a1, nullptr);
            int ok2 = runtime_venue_best(ctx, vstats.venue_id, mid_i0, end_i0, &b2, &a2, nullptr);
            int ok3 = runtime_venue_best(ctx, vstats.venue_id, end_i0, start_idx, &b3, &a3, nullptr);

            char b1s[32], a1s[32], b2s[32], a2s[32], b3s[32], a3s[32];
            fmt_price(b1s, sizeof(b1s), ok1, b1);
            fmt_price(a1s, sizeof(a1s), ok1, a1);
            fmt_price(b2s, sizeof(b2s), ok2, b2);
            fmt_price(a2s, sizeof(a2s), ok2, a2);
            fmt_price(b3s, sizeof(b3s), ok3, b3);
            fmt_price(a3s, sizeof(a3s), ok3, a3);

            fprintf(stderr,
                    "    r%zu %s->%s->%s->%s | l1 %s->%s bid=%s ask=%s | l2 %s->%s bid=%s ask=%s | l3 %s->%s bid=%s ask=%s\n",
                    r,
                    start_ccy, mid_ccy, end_ccy, start_ccy,
                    start_ccy, mid_ccy, b1s, a1s,
                    mid_ccy, end_ccy, b2s, a2s,
                    end_ccy, start_ccy, b3s, a3s);
        }

        if (total_routes > limit) {
            fprintf(stderr, "    ... %zu more routes not shown\n", total_routes - limit);
        }
    }
}

#if ADAPTER_MD_DIAG
static const char* md_invalid_reason_str(adapter::MdInvalidReason reason) {
    switch (reason) {
    case adapter::MdInvalidReason::None: return "none";
    case adapter::MdInvalidReason::MissingBid: return "missing_bid";
    case adapter::MdInvalidReason::MissingAsk: return "missing_ask";
    case adapter::MdInvalidReason::NotReady: return "not_ready";
    case adapter::MdInvalidReason::GapActive: return "gap_active";
    case adapter::MdInvalidReason::ParseFail: return "parse_fail";
    case adapter::MdInvalidReason::NoBook: return "no_book";
    case adapter::MdInvalidReason::NoSymbolMap: return "no_symbol_map";
    case adapter::MdInvalidReason::Unsupported: return "unsupported";
    default: return "unknown";
    }
}
#else
static const char* md_invalid_reason_str(int) {
    return "unsupported";
}
#endif

static void format_sub_ack_mask(uint8_t mask, char* out, size_t out_len) {
    if (!out || out_len < 2) return;
    size_t pos = 0;
#if ADAPTER_MD_DIAG
    if (mask & adapter::MD_SUB_ACK_TICKER && pos + 1 < out_len) out[pos++] = 'T';
    if (mask & adapter::MD_SUB_ACK_L2 && pos + 1 < out_len) out[pos++] = 'L';
    if (mask & adapter::MD_SUB_ACK_TRADES && pos + 1 < out_len) out[pos++] = 'R';
#else
    (void)mask;
#endif
    if (pos == 0 && pos + 1 < out_len) out[pos++] = '-';
    out[pos] = '\0';
}

static void mark_usdc_md_unsupported(std::vector<VenueCtx> &venues, uint64_t now_ns) {
    for (auto &v : venues) {
        if (v.connect_ns == 0) continue;
        if (v.md_support_checked) continue;
        if (now_ns - v.connect_ns < params::apps::NO_QUOTE_LOG_DELAY_NS) continue;

        const std::string_view venue_key = venue_key_for_symbols(v.name);
        if (venue_key != "coinbase") continue;

        adapter::CommonState* state = nullptr;
        if (v.stream && v.stream->get_adapter_state) {
            state = static_cast<adapter::CommonState*>(v.stream->get_adapter_state(v.stream));
        }
        if (!state) continue;

        size_t total = 0;
        size_t disabled = 0;
        size_t sample_count = 0;
        std::string sample;
        sample.reserve(params::buffers::TEMP_FORMAT_BUFFER * 2);

        for (const auto &sym : v.instruments) {
            std::string base, quote;
            if (!sym_parse(sym, base, quote)) {
                continue;
            }
            if (base != "USDC" && quote != "USDC") {
                continue;
            }
            std::string venue_sym = sym_to_venue(sym, venue_key);
            const auto* entry = state->sym_cache.lookup(venue_sym);
            if (!entry) {
                continue;
            }
            const size_t idx = static_cast<size_t>(entry->instrument_id);
            if (idx >= state->md_diag.size()) {
                continue;
            }
            auto& diag = state->md_diag[idx];
            ++total;

            uint64_t last_quote = diag.last_quote_ns.load(std::memory_order_relaxed);
            uint64_t last_l2 = diag.last_l2_ns.load(std::memory_order_relaxed);
            uint64_t last_trade = diag.last_trade_ns.load(std::memory_order_relaxed);
            uint64_t last_any = last_quote;
            if (last_l2 > last_any) last_any = last_l2;
            if (last_trade > last_any) last_any = last_trade;

            if (last_any > 0) {
                diag.md_support.store(static_cast<uint8_t>(adapter::MdSupportState::Supported),
                                      std::memory_order_relaxed);
                continue;
            }

            diag.md_support.store(static_cast<uint8_t>(adapter::MdSupportState::Unsupported),
                                  std::memory_order_relaxed);
            diag.last_invalid_reason.store(static_cast<uint8_t>(adapter::MdInvalidReason::Unsupported),
                                           std::memory_order_relaxed);
            diag.last_invalid_ns.store(now_ns, std::memory_order_relaxed);
            ++disabled;
            if (sample_count < params::apps::NO_QUOTE_SAMPLE_LIMIT) {
                if (!sample.empty()) sample += ", ";
                sample += sym;
                ++sample_count;
            }
        }

        if (total > 0) {
            fprintf(stderr,
                    "⚠️  coinbase md_support: disabled=%zu/%zu usdc_pairs sample=[%s]\n",
                    disabled, total, sample.c_str());
        }
        v.md_support_checked = 1;
    }
}

static void log_no_quote_pairs_snapshot(const runtime_ctx *ctx,
                                        std::vector<VenueCtx> &venues,
                                        uint64_t now_ns,
                                        const char *tag,
                                        bool force) {
    if (!ctx || !tag) return;
    for (auto &v : venues) {
        if (v.connect_ns == 0) continue;
        if (!force) {
            if (v.no_quote_logged) continue;
            if (now_ns - v.connect_ns < params::apps::NO_QUOTE_LOG_DELAY_NS) continue;
        }

        size_t total = v.instruments.size();
        size_t missing = 0;
        size_t unresolved = 0;
        size_t sample_count = 0;
        std::string samples;
        samples.reserve(params::buffers::TEMP_FORMAT_BUFFER * 4);
        size_t detail_count = 0;
        std::string details;
        details.reserve(params::buffers::TEMP_FORMAT_BUFFER * 8);
        const size_t sample_limit = force ? total : params::apps::NO_QUOTE_SAMPLE_LIMIT;
        const size_t detail_limit = force ? total : params::apps::NO_QUOTE_DETAIL_LIMIT;
        size_t missing_any = 0;
        size_t missing_quote = 0;
        size_t missing_l2 = 0;
        size_t missing_trade = 0;
        size_t start_total = 0;
        size_t start_missing = 0;
        std::string missing_any_list;
        std::string missing_quote_list;
        std::string missing_l2_list;
        std::string missing_trade_list;
        if (force) {
            missing_any_list.reserve(params::buffers::TEMP_FORMAT_BUFFER * 8);
            missing_quote_list.reserve(params::buffers::TEMP_FORMAT_BUFFER * 8);
            missing_l2_list.reserve(params::buffers::TEMP_FORMAT_BUFFER * 8);
            missing_trade_list.reserve(params::buffers::TEMP_FORMAT_BUFFER * 8);
        }
        auto append_sym = [](std::string& out, const std::string& sym) {
            if (!out.empty()) out += ", ";
            out += sym;
        };

        adapter::CommonState* state = nullptr;
        if (v.stream && v.stream->get_adapter_state) {
            state = static_cast<adapter::CommonState*>(v.stream->get_adapter_state(v.stream));
        }
        const std::string_view venue_key = venue_key_for_symbols(v.name);

        for (const auto &sym : v.instruments) {
            std::string base, quote;
            if (!sym_parse(sym, base, quote)) {
                ++unresolved;
                continue;
            }
            const bool is_start_leg = (!v.start_ccy.empty() &&
                                       (base == v.start_ccy || quote == v.start_ccy));
            if (is_start_leg) {
                ++start_total;
            }
            int i0 = runtime_get_ccy_index(ctx, base.c_str());
            int j0 = runtime_get_ccy_index(ctx, quote.c_str());
            if (i0 < 0 || j0 < 0) {
                ++unresolved;
                continue;
            }
            bool seen_quote = false;
            bool seen_l2 = false;
            bool seen_trade = false;
#if ADAPTER_MD_DIAG
            if (state) {
                std::string venue_sym = sym_to_venue(sym, venue_key);
                const auto* entry = state->sym_cache.lookup(venue_sym);
                if (entry) {
                    const size_t idx = static_cast<size_t>(entry->instrument_id);
                    if (idx < state->md_diag.size()) {
                        const auto& diag = state->md_diag[idx];
                        seen_quote = (diag.last_quote_ns.load(std::memory_order_relaxed) > 0);
                        seen_l2 = (diag.last_l2_ns.load(std::memory_order_relaxed) > 0);
                        seen_trade = (diag.last_trade_ns.load(std::memory_order_relaxed) > 0);
                    }
                }
            }
#endif
            const bool seen_any = (seen_quote || seen_l2 || seen_trade);
            if (!seen_any) {
                ++missing_any;
                if (force) append_sym(missing_any_list, sym);
            }
            if (!seen_quote) {
                ++missing_quote;
                if (force) append_sym(missing_quote_list, sym);
            }
            if (!seen_l2) {
                ++missing_l2;
                if (force) append_sym(missing_l2_list, sym);
            }
            if (!seen_trade) {
                ++missing_trade;
                if (force) append_sym(missing_trade_list, sym);
            }
            if (runtime_venue_best(ctx, v.id, i0, j0, nullptr, nullptr, nullptr) == 0) {
                ++missing;
                if (is_start_leg) {
                    ++start_missing;
                }
                if (sample_count < sample_limit) {
                    if (!samples.empty()) samples += ", ";
                    samples += sym;
                    ++sample_count;
                }
                if (detail_count < detail_limit) {
                    std::string venue_sym = sym_to_venue(sym, venue_key);
                    const char* reason_str = "unsupported";
                    uint64_t last_any_ns = 0;
                    uint8_t sub_ack_mask = 0;
#if ADAPTER_MD_DIAG
                    adapter::MdInvalidReason reason = adapter::MdInvalidReason::None;
                    uint64_t last_quote_ns = 0;
                    uint64_t last_l2_ns = 0;
                    uint64_t last_trade_ns = 0;
                    if (state) {
                        const auto* entry = state->sym_cache.lookup(venue_sym);
                        if (!entry) {
                            reason = adapter::MdInvalidReason::NoSymbolMap;
                        } else {
                            const size_t idx = static_cast<size_t>(entry->instrument_id);
                            if (idx < state->md_diag.size()) {
                                const auto& diag = state->md_diag[idx];
                                reason = static_cast<adapter::MdInvalidReason>(
                                    diag.last_invalid_reason.load(std::memory_order_relaxed));
                                last_quote_ns = diag.last_quote_ns.load(std::memory_order_relaxed);
                                last_l2_ns = diag.last_l2_ns.load(std::memory_order_relaxed);
                                last_trade_ns = diag.last_trade_ns.load(std::memory_order_relaxed);
                                sub_ack_mask = diag.sub_ack_mask.load(std::memory_order_relaxed);
                            }
                        }
                    }
                    last_any_ns = last_quote_ns;
                    if (last_l2_ns > last_any_ns) last_any_ns = last_l2_ns;
                    if (last_trade_ns > last_any_ns) last_any_ns = last_trade_ns;
                    reason_str = md_invalid_reason_str(reason);
#endif

                    double age_s = last_any_ns > 0 ? (double)(now_ns - last_any_ns) / 1e9 : -1.0;
                    char ack_buf[8];
                    format_sub_ack_mask(sub_ack_mask, ack_buf, sizeof(ack_buf));
                    char line[256];
                    int n = snprintf(line, sizeof(line),
                                     "    %s (%s) reason=%s age=%.1fs ack=%s\n",
                                     sym.c_str(),
                                     venue_sym.c_str(),
                                     reason_str,
                                     age_s,
                                     ack_buf);
                    if (n > 0) {
                        size_t add = static_cast<size_t>(std::min(n, (int)sizeof(line) - 1));
                        details.append(line, add);
                        ++detail_count;
                    }
                }
            }
        }

        uint64_t elapsed_sec = (now_ns - v.connect_ns) / params::timing::NS_PER_SEC;
        if (force) {
            fprintf(stderr,
                    "🧩 %s (after %llus) %s (id=%d): missing=%zu/%zu unresolved=%zu start=%s missing_start=%zu/%zu sample=[%s]\n",
                    tag,
                    (unsigned long long)elapsed_sec,
                    v.name.c_str(), v.id,
                    missing, total, unresolved,
                    v.start_ccy.empty() ? "-" : v.start_ccy.c_str(),
                    start_missing, start_total,
                    samples.c_str());
        } else {
            uint64_t delay_sec = params::apps::NO_QUOTE_LOG_DELAY_NS / params::timing::NS_PER_SEC;
            fprintf(stderr,
                    "🧩 %s (>= %llus) %s (id=%d): missing=%zu/%zu unresolved=%zu start=%s missing_start=%zu/%zu sample=[%s]\n",
                    tag,
                    (unsigned long long)delay_sec,
                    v.name.c_str(), v.id,
                    missing, total, unresolved,
                    v.start_ccy.empty() ? "-" : v.start_ccy.c_str(),
                    start_missing, start_total,
                    samples.c_str());
        }
        if (!details.empty()) {
            fprintf(stderr, "🧩 %s-details (%s):\n%s", tag, v.name.c_str(), details.c_str());
        }
        if (force) {
            fprintf(stderr,
                    "🧩 seen-map (after %llus) %s (id=%d): missing_any=%zu/%zu missing_quote=%zu missing_l2=%zu missing_trades=%zu\n",
                    (unsigned long long)elapsed_sec,
                    v.name.c_str(), v.id,
                    missing_any, total,
                    missing_quote, missing_l2, missing_trade);
            if (!missing_any_list.empty()) {
                fprintf(stderr, "🧩 seen-map-missing_any (%s): [%s]\n",
                        v.name.c_str(), missing_any_list.c_str());
            }
            if (!missing_quote_list.empty()) {
                fprintf(stderr, "🧩 seen-map-missing_quote (%s): [%s]\n",
                        v.name.c_str(), missing_quote_list.c_str());
            }
            if (!missing_l2_list.empty()) {
                fprintf(stderr, "🧩 seen-map-missing_l2 (%s): [%s]\n",
                        v.name.c_str(), missing_l2_list.c_str());
            }
            if (!missing_trade_list.empty()) {
                fprintf(stderr, "🧩 seen-map-missing_trades (%s): [%s]\n",
                        v.name.c_str(), missing_trade_list.c_str());
            }
        }
        if (!force) {
            v.no_quote_logged = 1;
        }
    }
}

// Wrapper for connect_venue_stream that passes g_ctx
static int connect_venue(VenueCtx &v) {
    if (v.connect_ns == 0) {
        v.connect_ns = now_ns();
    }
    return connect_venue_stream(v, g_ctx);
}

// startup::reconcile_venue is in init/startup_reconcile.cpp
// capture_stage_snapshot, log_stage_delta, and all quote/edge counters
// are in loop/statistics.h (stats:: namespace)
// Event callbacks (on_quote, on_balance, on_error, on_status) are in
// events/hft_eval.h (hft_eval:: namespace)

// =============================================================================
// Main
// =============================================================================

int main(int argc, char *argv[]) {
    setvbuf(stdout, NULL, _IONBF, 0);
    setvbuf(stderr, NULL, _IONBF, 0);
    install_terminate_handler();

    bool selftest_only = false;
    for (int i = 1; i < argc; ++i) {
        if (strcmp(argv[i], "--selftest_metrics") == 0) {
            selftest_only = true;
        }
    }

    // Initialize CURL globally BEFORE any threads are created
    // This is required for thread-safe CURL operation
    curl_global_init(CURL_GLOBAL_ALL);

    // Install signal handlers for graceful shutdown
    signal(SIGINT, signal_handler);
    signal(SIGTERM, signal_handler);

    // Initialize CPU topology for thread pinning
    cpu_topology_t *topology = cpu_topology_discover();
    if (topology) {
        cpu_topology_set_global(topology);
        fprintf(stderr, "✓ CPU topology: %d CPUs detected\n", topology->num_cpus);
        if (cpu_pinning_supported()) {
            fprintf(stderr, "✓ CPU pinning: enabled\n");
        } else {
            fprintf(stderr, "⚠️  CPU pinning: not supported on this platform\n");
        }
    }

    // Initialize TSC timer
    const bool tsc_ok = (tsc_init() == 0);
    if (tsc_ok) {
        fprintf(stderr, "✓ TSC timer: calibrated and ready\n");
    } else {
        fprintf(stderr, "⚠️  TSC timer initialization failed\n");
    }

    struct AsyncLogGuard {
        explicit AsyncLogGuard(bool enable) : enabled(enable) {
            if (enabled) async_log::init();
        }
        ~AsyncLogGuard() {
            if (enabled) async_log::shutdown();
        }
        bool enabled;
    } async_log_guard{tsc_ok};

    char metrics_reason[128] = {};
    bool metrics_ok = false;
    if (tsc_ok) {
        metrics_ok = metrics_selftest_run(metrics_reason, sizeof(metrics_reason));
        if (metrics_ok) {
            metrics_set_valid();
        } else {
            metrics_set_invalid(metrics_reason);
            fprintf(stderr, "ERROR metrics_selftest: %s\n",
                    metrics_reason[0] ? metrics_reason : "unknown failure");
        }
    } else {
        metrics_set_invalid("TSC init failed");
    }

    if (selftest_only) {
        const char* time_source = tsc_available() ? "TSC" : "MONO";
        const double freq_ghz = tsc_available()
            ? (double)tsc_frequency_hz() / (double)params::timing::NS_PER_SEC
            : 0.0;
        const uint64_t overhead_cycles = tsc_available() ? tsc_overhead_cycles() : 0;
        const double overhead_ns = tsc_available() ? overhead_cycles * tsc_ns_per_cycle() : 0.0;
        if (!metrics_ok && metrics_reason[0]) {
            fprintf(stderr,
                    "metrics_valid=false reason=%s time_source=%s freq_ghz=%.3f overhead_cycles=%llu overhead_ns=%.2f\n",
                    metrics_reason,
                    time_source,
                    freq_ghz,
                    (unsigned long long)overhead_cycles,
                    overhead_ns);
        } else {
            fprintf(stderr,
                    "metrics_valid=%s time_source=%s freq_ghz=%.3f overhead_cycles=%llu overhead_ns=%.2f\n",
                    metrics_ok ? "true" : "false",
                    time_source,
                    freq_ghz,
                    (unsigned long long)overhead_cycles,
                    overhead_ns);
        }
        return metrics_ok ? 0 : 1;
    }

    // Ignore startup noise in latency windows (first 10s).
    stats::metrics_set_warmup_seconds(10);

    // Load config - command line arg takes priority over CONFIG_PATH env var
    AppConfig cfg;
    const char *cfg_path = (argc > 1) ? argv[1] : getenv("CONFIG_PATH");
    if (load_config(cfg, cfg_path) != 0) {
        fprintf(stderr, "Failed to load config\n");
        return 1;
    }
    g_max_edge_bps = cfg.max_edge_bps;
    if (cfg.max_route_age_ms > 0.0) {
        g_max_route_age_ns = static_cast<uint64_t>(cfg.max_route_age_ms * params::timing::NS_PER_MS);
    } else if (cfg.max_snap_age_ms > 0.0) {
        g_max_route_age_ns = static_cast<uint64_t>(cfg.max_snap_age_ms * params::timing::NS_PER_MS);
    }

    bootstrap::init_trade_logging();

    // ==========================================================================
    // TRADING MODE BANNER AND SAFETY CHECK
    // ==========================================================================
    bool readonly = (cfg.mode == TradingMode::READONLY);
    if (!bootstrap::validate_trading_mode(cfg)) {
        return 1;
    }

    // Log the effective URLs for each venue
    fprintf(stderr, "Venue endpoints:\n");
    for (const auto &v : cfg.venues) {
        fprintf(stderr, "  %s: REST=%s WS=%s\n",
                v.name.c_str(),
                v.rest_url.empty() ? "(default)" : v.rest_url.c_str(),
                v.ws_url.empty() ? "(default)" : v.ws_url.c_str());
    }
    fprintf(stderr, "\n");

    // ==========================================================================
    // HFT BALANCE CACHE + HEALTH & METRICS
    // ==========================================================================
    bootstrap::init_balance_infrastructure(cfg);
    bootstrap::init_health_metrics(cfg.venues.size(), cfg.monitoring);

    if (cfg.instruments.empty()) {
        fprintf(stderr, "No instruments found after union of venue lists\n");
        return 1;
    }
    std::vector<std::string> uniq_instr = uniq(cfg.instruments);

    // Create instrument registry
    instrument_registry *ireg = instrument_registry_create();
    if (!ireg) {
        fprintf(stderr, "instrument_registry_create failed\n");
        return 1;
    }

    fprintf(stderr, "⚡ HFT: Per-venue IO threads enabled (one io_context per venue)\n");

    // Create venues with new event-driven interface
    std::vector<VenueCtx> venues = bootstrap::create_venues(cfg, ireg, uniq_instr);

    if (venues.empty()) {
        fprintf(stderr, "No venues initialized.\n");
        instrument_registry_destroy(ireg);
        return 1;
    }

    for (int i = 0; i < order_bus::VENUE_COUNT; ++i) {
        g_order_bus_to_cfg_id[i] = -1;
    }
    for (const auto &v : venues) {
        int bus_id = order_bus_id_from_name(v.name);
        if (bus_id >= 0 && bus_id < order_bus::VENUE_COUNT) {
            g_order_bus_to_cfg_id[bus_id] = v.id;
        }
    }

    if (!cfg.sync_eval) {
        fprintf(stderr, "Sync-only build: set sync_eval=true (async engine eval is disabled)\n");
        for (auto &v : venues) v.stream->destroy(v.stream);
        instrument_registry_destroy(ireg);
        return 1;
    }
    g_use_sync_eval = true;
    fprintf(stderr, "✓ Sync eval (sync-only) (%zu venues)\n", venues.size());

    // ==========================================================================
    // Preload venue metadata BEFORE runtime creation (used for pruning)
    // ==========================================================================
    fprintf(stderr, "⚡ Preloading venue metadata (blocking HTTP ops)...\n");
    for (auto &v : venues) {
        std::vector<const char *> syms;
        for (const auto &s : v.instruments) syms.push_back(s.c_str());

        fprintf(stderr, "   📡 %s: preloading %zu instruments...\n", v.name.c_str(), syms.size());
        v.stream->preload_metadata(v.stream, syms.data(), syms.size());
    }
    fprintf(stderr, "⚡ Venue metadata preload complete\n");

    prune_instruments_from_metadata(venues);
    if (params::apps::PRUNE_MISSING_PAIRS) {
        std::vector<std::string> union_list;
        for (const auto &v : venues) {
            for (const auto &s : v.instruments) union_list.push_back(s);
        }
        cfg.instruments = uniq(union_list);
        if (cfg.instruments.empty()) {
            fprintf(stderr, "No instruments left after pruning\n");
            for (auto &v : venues) v.stream->destroy(v.stream);
            instrument_registry_destroy(ireg);
            return 1;
        }
        uniq_instr = uniq(cfg.instruments);
        fprintf(stderr, "✓ Pruned instruments union (%zu)\n", cfg.instruments.size());
    }

    // Create runtime
    std::vector<const char *> instr_ptrs;
    for (auto &s : uniq_instr) instr_ptrs.push_back(s.c_str());

    const char *start_ccy = venues[0].start_ccy.c_str();
    g_ctx = runtime_create(instr_ptrs.data(), (int)instr_ptrs.size(), start_ccy);
    if (!g_ctx) {
        fprintf(stderr, "runtime_create failed\n");
        for (auto &v : venues) v.stream->destroy(v.stream);
        instrument_registry_destroy(ireg);
        return 1;
    }

    // Set runtime context for HFT callbacks (before connecting venues)
    set_runtime_ctx(g_ctx);

    // Pre-register all venues BEFORE runtime_start() seals them
    bootstrap::register_venues_with_runtime(venues, g_ctx);

    if (runtime_uses_global_engine(g_ctx) && venues.size() > 1) {
        fprintf(stderr,
                "sync-only requires per-venue start_ccy (global engine + multi-venue is unsupported)\n");
        runtime_destroy(g_ctx);
        for (auto &v : venues) v.stream->destroy(v.stream);
        instrument_registry_destroy(ireg);
        return 1;
    }

    engine_t *eng = runtime_engine(g_ctx);
    if (!eng) {
        fprintf(stderr, "engine_init failed\n");
        runtime_destroy(g_ctx);
        for (auto &v : venues) v.stream->destroy(v.stream);
        instrument_registry_destroy(ireg);
        return 1;
    }
    // Sync eval requires engine thread OFF; seal venues only.
    runtime_seal_venues(g_ctx);

    printf("🌐 Valuta-univers: %d\n", runtime_ccy_count(g_ctx));
    printf("📃 Instrumenter (%zu):\n", uniq_instr.size());
    for (const auto &s : uniq_instr) printf("  • %s\n", s.c_str());

    // Initialize per-venue route names for stats display (cold path, done once)
    init_route_stats(g_ctx, venues);
    fprintf(stderr, "🔺 Triangulære ruter per venue:\n");
    for (const auto &vstats : g_route_stats_by_venue) {
        fprintf(stderr, "  %s (id=%d, start=%s) routes=%d\n",
                vstats.venue_name.c_str(), vstats.venue_id,
                vstats.start_ccy.c_str(), vstats.total_routes);
        for (size_t r = 0; r < vstats.names.size(); ++r) {
            fprintf(stderr, "    r%zu: %s\n", r, vstats.names[r].c_str());
        }
    }

    // Collect venue IDs
    std::vector<int> venue_ids;
    for (auto &v : venues) venue_ids.push_back(v.id);

    if (readonly) {
        fprintf(stderr, "⚠️  Readonly mode - order execution disabled\n");
    } else {
        fprintf(stderr, "⚡ Order execution: async via venue adapters (per-venue io_context)\n");
    }

    // Order events are drained on the trading thread loop (non-blocking).
    order_bus::set_callback(on_order_event_v2, nullptr);

    // ==========================================================================
    // INITIALIZE HFT EXECUTORS (before connecting venues)
    // ==========================================================================
    // Set up venue lookup function for order send wrappers
    auto venue_lookup = [](int venue_id, void* user) -> venue_stream_t* {
        auto* vlist = static_cast<std::vector<VenueCtx>*>(user);
        for (auto& v : *vlist) {
            if (v.id == venue_id) return v.stream;
        }
        return nullptr;
    };
    order_send_set_venue_lookup(venue_lookup, &venues);

    // Initialize pair arb executor
    if (pair_arb_exec_init()) {
        pair_arb_exec_set_order_functions(order_send_ioc, order_send_market_exit);
        fprintf(stderr, "⚡ Pair arb executor: initialized\n");
    } else {
        fprintf(stderr, "⚠️  Pair arb executor: init failed\n");
    }

    fprintf(stderr, "⚡ HFT: Per-venue IO threads start on venue connect\n");

    // Attach handlers for all venues (connect happens below)
    for (auto &v : venues) {
        v.stream->attach_on_quote(v.stream, on_quote, nullptr);
        v.stream->attach_on_trade(v.stream, nullptr, nullptr);
        v.stream->attach_on_balance(v.stream, on_balance, nullptr);
        v.stream->attach_on_error(v.stream, on_error, nullptr);
        v.stream->attach_on_status(v.stream, on_status, nullptr);
    }

    std::thread stage_thread;
    bool stage_thread_started = false;
    std::thread balance_thread;
    bool balance_thread_started = false;
    if (cfg.staged_run) {
        int step_sec = cfg.staged_run_step_sec > 0 ? cfg.staged_run_step_sec : params::timing::DEFAULT_STAGED_RUN_STEP_SEC;
        int max_venues = (cfg.staged_run_max_venues > 0)
            ? std::min((int)venues.size(), cfg.staged_run_max_venues)
            : (int)venues.size();
        if (max_venues < 0) max_venues = 0;
        fprintf(stderr, "🧪 Staged run enabled: %d stages, %ds per stage\n", max_venues, step_sec);
        stage_thread = std::thread([&venues, step_sec, max_venues]() {
            for (int stage = 0; stage < max_venues && !g_shutdown_requested.load(std::memory_order_relaxed); ++stage) {
                const auto &v = venues[stage];
                fprintf(stderr, "🧪 Stage %d/%d: connecting %s\n", stage + 1, max_venues, v.name.c_str());
                connect_venue(venues[stage]);

                StageSnapshot start = capture_stage_snapshot();
                uint64_t end_ns = start.ts_ns + static_cast<uint64_t>(step_sec) * params::timing::NS_PER_SEC;
                while (!g_shutdown_requested.load(std::memory_order_relaxed) && now_ns() < end_ns) {
                    std::this_thread::sleep_for(std::chrono::milliseconds(params::timing::BALANCE_POLLER_INTERVAL_MS));
                }
                StageSnapshot end = capture_stage_snapshot();
                log_stage_delta(start, end, venues, stage + 1, max_venues);
            }
        });
        stage_thread_started = true;
    } else {
        // Connect all venues immediately
        for (auto &v : venues) {
            connect_venue(v);
        }
    }

    // Init arb coordinator
    ArbCoordinator coord;
    double max_taker_fee_bps = bootstrap::configure_arb_coordinator(
        &coord, cfg, venues, g_ctx, ireg, start_ccy, readonly);
    if (max_taker_fee_bps < 0.0) {
        // Cleanup on failure
        for (auto &v : venues) {
            v.stream->disconnect(v.stream);
            v.stream->destroy(v.stream);
        }
        runtime_stop(g_ctx);
        runtime_destroy(g_ctx);
        instrument_registry_destroy(ireg);
        return 1;
    }

    // Sync-only mode: triangle signal bridge and burst risk context are disabled.

    // ==========================================================================
    // STARTUP RECONCILE + NO-TRADE GATE (fail-closed)
    // ==========================================================================
    arb_coordinator_set_all_trading_enabled(&coord, false);
    if (readonly) {
        fprintf(stderr, "🔒 Trading gate: readonly mode (no live trading)\n");
    } else {
        fprintf(stderr, "🔒 Trading gate: waiting for startup reconcile per venue\n");
    }

    const bool require_open_orders = !readonly;
    size_t reconciled_ok = 0;
    for (auto &v : venues) {
        bool ok = startup::reconcile_venue(v, require_open_orders);
#if defined(COINBASE_USOCKET_ONLY)
        if (ok && !readonly && v.stream && v.stream->get_adapter_state) {
            auto* state = static_cast<adapter::CommonState*>(v.stream->get_adapter_state(v.stream));
            if (!state || !state->fees_confirmed.load(std::memory_order_relaxed)) {
                fprintf(stderr, "⛔ reconcile: %s fees not confirmed; trading disabled\n", v.name.c_str());
                ok = false;
            }
        }
#endif
        if (ok && !readonly) {
            arb_coordinator_set_trading_enabled(&coord, v.id, true);
            fprintf(stderr, "✅ reconcile: %s enabled for trading\n", v.name.c_str());
            reconciled_ok++;
        } else {
            fprintf(stderr, "⛔ reconcile: %s trading disabled\n", v.name.c_str());
        }
    }
    if (!readonly && reconciled_ok == 0) {
        fprintf(stderr, "⛔ reconcile: no venues enabled (fail-closed). Trading halted.\n");
    }

    // ==========================================================================
    // START HFT EXECUTORS (after venues connected and reconciled)
    // ==========================================================================
    bool pair_exec_running = false;
    if (!readonly && reconciled_ok > 0) {
        // Start pair arb executor (needs 2+ venues for cross-venue)
        if (reconciled_ok >= params::apps::PAIR_ARB_MIN_VENUES && pair_arb_exec_start()) {
            pair_exec_running = true;
            fprintf(stderr, "⚡ Pair arb executor: started\n");
        }
    }

    printf("🔵 Event-driven streaming active... (Ctrl+C to stop)\n");

    // NOTE: Order Executor initialization moved to BEFORE io_context starts
    // to avoid OpenSSL contention between CURL and WebSocket SSL operations

    fprintf(stderr, "⚡ SYNC EVAL MODE (sync-only): ~80ns tick-to-decision + direct order send\n");

    // ==========================================================================
    // START METRICS EXPORTER
    // ==========================================================================
    bootstrap::register_standard_metrics();
    bootstrap::start_metrics_server(cfg.monitoring);

    // Main loop - poll for results and print stats
    uint64_t last_stats_print = now_ns();
    const uint64_t stats_interval_ns = params::timing::STATS_PRINT_INTERVAL_NS;
    uint64_t last_order_events_dropped = 0;
    uint64_t last_pair_arb_signals_dropped = 0;

    // Adaptive backoff for CPU efficiency during idle periods
    // Multi-tier: (1) spin + pause, (2) yield, (3) nanosleep
    uint32_t idle_count = 0;
    const uint32_t BACKOFF_TIER1 = params::tuning::ADAPTIVE_BACKOFF_TIER1;
    const uint32_t BACKOFF_TIER2 = params::tuning::ADAPTIVE_BACKOFF_TIER2;
    const uint32_t BACKOFF_MAX = params::tuning::ADAPTIVE_BACKOFF_MAX;

    // Configure pair arb detection (cross-venue 2-leg arbitrage)
    // IMPORTANT: Never hardcode fees - require dynamic fee from venue or explicit config
    // Size is determined by: (1) depth profitability, (2) balance, (3) max_notional_usd
    pair_arb_cfg pair_cfg{};
    pair_cfg.min_spread_bps = cfg.pair_arb_detection.min_spread_bps;
    pair_cfg.max_age_ms = cfg.pair_arb_detection.max_age_ms;
    pair_cfg.max_skew_ms = cfg.pair_arb_detection.max_skew_ms;

    bool pair_arb_enabled = false;
    if (max_taker_fee_bps > 0.0) {
        pair_cfg.fee_bps = max_taker_fee_bps;
        pair_arb_enabled = true;
        fprintf(stderr, "📊 Pair arb: enabled (fee=%.2f bps from venue API)\n", max_taker_fee_bps);
    } else {
        fprintf(stderr, "⚠️  Pair arb: DISABLED - no fees from venue API (manual fees not supported)\n");
    }

    // Initialize pair arb coordinator (cross-venue execution)
    PairArbCoordinator pair_coord{};
    bool pair_coord_ready = false;
    if (pair_arb_enabled && !readonly) {
        PairArbConfig pair_exec_cfg = pair_arb_config_default();
        pair_exec_cfg.min_edge_bps = params::risk::PAIR_MIN_EDGE_BPS;      // Min edge after depth verification
        pair_exec_cfg.max_slip_bps = params::risk::PAIR_MAX_SLIP_BPS;     // Max slippage per leg
        pair_exec_cfg.max_notional_usd = params::risk::PAIR_MAX_NOTIONAL_USD;  // Max trade size
        pair_exec_cfg.print_decisions = true;

        if (pair_arb_coordinator_init(&pair_coord, g_ctx, ireg, &pair_exec_cfg) == 0) {
            // Register all venues with coordinator
            for (auto& v : venues) {
                if (v.stream) {
                    pair_arb_coordinator_add_venue(&pair_coord, v.id, v.stream, max_taker_fee_bps);
                }
            }
            pair_coord_ready = true;
            fprintf(stderr, "📊 Pair arb coordinator: initialized (%d venues)\n", (int)venues.size());
        } else {
            fprintf(stderr, "⚠️  Pair arb coordinator: init failed\n");
        }
    }

    // Enable pair arb trading if at least 2 venues reconciled (need cross-venue)
    if (pair_coord_ready && reconciled_ok >= params::apps::PAIR_ARB_MIN_VENUES) {
        pair_arb_coordinator_set_trading_enabled(&pair_coord, true);
        fprintf(stderr, "✅ Pair arb: trading enabled (%zu venues reconciled)\n", reconciled_ok);
    }

    // =========================================================================
    // T3 PAIR ARB FAST PATH: Event-driven detection with SIMD depth verification
    // =========================================================================
    // Initialize PairArbCache for hot-path quote processing (~31ns/tick).
    // Signals are verified by PairArbDepthVerifier in main loop (~16ns SIMD).
    static strategies::pair_arb::PairArbCache t3_pair_arb_cache{};
    static PairArbDepthVerifier t3_depth_verifier{};

    if (pair_arb_enabled && reconciled_ok >= params::apps::PAIR_ARB_MIN_VENUES) {
        using namespace strategies::pair_arb;

        // Initialize T3 cache
        pair_arb_cache_init(&t3_pair_arb_cache);

        // Add pairs from runtime context
        int n_pairs = g_ctx->n_pairs;
        std::vector<const char*> pair_strs;
        for (int i = 0; i < n_pairs; ++i) {
            if (g_ctx->pairs[i].pair_slash) {
                int i0 = g_ctx->pairs[i].i0;
                int j0 = g_ctx->pairs[i].j0;
                pair_arb_cache_add_pair(&t3_pair_arb_cache, i0, j0, g_ctx->pairs[i].pair_slash);
                pair_strs.push_back(g_ctx->pairs[i].pair_slash);
            }
        }

        // Add venues with fees
        std::vector<int> venue_ids;
        for (auto& v : venues) {
            if (v.stream) {
                pair_arb_cache_add_venue(&t3_pair_arb_cache, v.id, max_taker_fee_bps);
                venue_ids.push_back(v.id);
            }
        }

        // Configure parameters
        pair_arb_cache_configure(&t3_pair_arb_cache,
                                  pair_cfg.min_spread_bps,
                                  pair_cfg.max_age_ms,
                                  cfg.pair_arb_detection.max_skew_ms);

        // Seal the cache (makes it immutable for hot path)
        pair_arb_cache_seal(&t3_pair_arb_cache);

        // Initialize depth verifier with T3 SIMD path
        pair_arb_verifier_cfg verifier_cfg{};
        verifier_cfg.min_spread_bps = pair_cfg.min_spread_bps;
        verifier_cfg.min_fill_ratio = cfg.pair_arb_detection.min_fill_ratio;
        verifier_cfg.check_balance = cfg.pair_arb_detection.check_balance;
        verifier_cfg.balance_buffer = cfg.pair_arb_detection.balance_buffer;
        verifier_cfg.use_expected_pnl = cfg.pair_arb_detection.use_expected_pnl;

        auto get_venue_stream = [](int venue_id, void* user) -> venue_stream_t* {
            auto* vlist = static_cast<std::vector<VenueCtx>*>(user);
            for (auto& v : *vlist) {
                if (v.id == venue_id) return v.stream;
            }
            return nullptr;
        };

        pair_arb_verifier_init(&t3_depth_verifier, &t3_pair_arb_cache,
                               get_venue_stream, &venues, g_ctx);
        t3_depth_verifier.cfg = verifier_cfg;

        // Set venue fees in verifier
        for (auto& v : venues) {
            if (v.stream && v.id < params::buffers::PAIR_ARB_MAX_VENUES) {
                t3_depth_verifier.venue_fee_bps[v.id] = max_taker_fee_bps;
            }
        }

        // Enable T3 path in hft_eval callbacks
        hft_eval::set_pair_arb_cache(&t3_pair_arb_cache);
        hft_eval::g_pair_arb_enabled = true;

        fprintf(stderr, "⚡ T3 Pair Arb: enabled (%zu pairs, %zu venues, ~31ns/tick)\n",
                pair_strs.size(), venue_ids.size());
    }

    // Create event-driven balance poller (global instance for order handler signaling)
    static BalancePoller balance_poller{std::chrono::milliseconds(params::timing::BALANCE_POLLER_INTERVAL_MS)};
    g_balance_poller = &balance_poller;

    // Background balance poller (REST) - keeps balance_cache fresh for risk gates
    // Uses event-driven wakeup: immediate fetch on order fills, else 200ms timeout
    balance_thread = std::thread([&venues]() {
        std::unordered_map<int, uint64_t> last_fail_ns;
        const uint64_t log_interval_ns = params::timing::BALANCE_LOG_INTERVAL_NS;
        std::array<venue_balance_t, BALANCE_CACHE_MAX_CURRENCIES> balances{};

        while (!g_shutdown_requested.load(std::memory_order_relaxed)) {
            uint64_t now = now_ns();

            for (auto &v : venues) {
                if (!v.stream || !v.stream->get_balances)
                    continue;
                if (!balance_cache_should_fetch(v.id, now))
                    continue;
                if (!balance_cache_try_start_fetch(v.id))
                    continue;

                size_t n_out = 0;
                int rc = v.stream->get_balances(v.stream, balances.data(), balances.size(), &n_out);
                if (rc == 0) {
                    for (size_t i = 0; i < n_out; ++i) {
                        const auto &bal = balances[i];
                        uint64_t ts = bal.ts_local ? tsc_to_ns_fast(bal.ts_local) : now;
                        balance_cache_update(v.id, bal.currency, bal.free, bal.locked, ts);
                        double total = bal.total > 0.0 ? bal.total : (bal.free + bal.locked);
                        inventory_ledger_on_balance(v.id, bal.currency, total, ts);
                    }
                    balance_cache_fetch_done(v.id, 0);
                } else {
                    balance_cache_fetch_done(v.id, 1);
                    uint64_t &last = last_fail_ns[v.id];
                    if (now - last > log_interval_ns) {
                        fprintf(stderr, "⚠️  balance fetch failed: %s (id=%d)\n",
                                v.name.c_str(), v.id);
                        last = now;
                    }
                }
            }

            inventory_ledger_maybe_flush(now);
            // Event-driven wait: wakes on order fill signal OR 200ms timeout
            g_balance_poller->wait_for_event_or_timeout();
        }
    });
    balance_thread_started = true;

    // Deduplication for pair arb printing (only print changes)
    static std::string last_pair_arb_key;
    static uint64_t last_pair_arb_print_ns = 0;
    const uint64_t pair_arb_print_cooldown_ns = params::timing::PAIR_ARB_LOG_COOLDOWN_NS;

    while (!g_shutdown_requested.load(std::memory_order_acquire)) {
        uint64_t loop_start = now_ns();
        bool had_activity = false;

        if (risk_kill_switch_active()) {
            if (!g_kill_switch_handled.exchange(true)) {
                fprintf(stderr, "🛑 Kill switch active: %s\n", risk_kill_switch_reason());
                for (auto &v : venues) {
                    cancel_all_orders(v);
                }
            }
        }

        // Drain order events on trading thread (bounded to avoid stalls).
        uint64_t t0_poll = now_ns();
        size_t events_drained = order_bus::drain_all(params::apps::ORDER_EVENT_DRAIN_LIMIT);
        uint64_t poll_elapsed = now_ns() - t0_poll;
        g_loop_poll_ns.fetch_add(poll_elapsed, std::memory_order_relaxed);
        if (events_drained > 0) had_activity = true;

        // Cleanup orphaned order states (TTL-based, runs every 5s)
        // Prevents unbounded map growth on network partition
        cleanup_expired_orders(static_cast<int64_t>(now_ns()));

        // Arb coordinator step
        uint64_t t0_coord = now_ns();
        arb_coordinator_step(&coord);
        uint64_t coord_elapsed = now_ns() - t0_coord;
        g_loop_coordinator_ns.fetch_add(coord_elapsed, std::memory_order_relaxed);

        // Poll cross-venue pair arbitrage opportunities
        // T3 Fast Path: Use pair_arb_verify_step (SIMD depth verification ~16ns)
        // Fallback: Use runtime_poll_pair_arb (polling-based ~78ns)
        if (pair_arb_enabled) {
            uint64_t t0_pair = now_ns();
            pair_arb_result pair_results[params::buffers::PAIR_ARB_SIGNAL_QUEUE];
            size_t n_pair = 0;

            // T3 FAST PATH: Drain signal queue and verify with SIMD
            // NOTE: runtime_poll_pair_arb was removed - T3 is now the only path
            if (hft_eval::g_pair_arb_enabled) {
                n_pair = pair_arb_verify_step(&t3_depth_verifier, pair_results, params::buffers::PAIR_ARB_SIGNAL_QUEUE);
            }

            uint64_t pair_elapsed = now_ns() - t0_pair;
            g_loop_pair_arb_ns.fetch_add(pair_elapsed, std::memory_order_relaxed);

            if (n_pair > 0) {
                had_activity = true;
                g_pair_arb_found.fetch_add(n_pair, std::memory_order_relaxed);

                // Only print best opportunity, and only if changed or cooldown expired
                const auto &best = pair_results[0];  // Sorted by net_spread_bps descending
                char key[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
                snprintf(key, sizeof(key), "%s|%d|%d|%.0f", best.pair, best.buy_venue_id, best.sell_venue_id, best.net_spread_bps);
                uint64_t now_print = now_ns();

                if (key != last_pair_arb_key || (now_print - last_pair_arb_print_ns) > pair_arb_print_cooldown_ns) {
                    fprintf(stderr, "💹 PAIR ARB: %s | buy@v%d %.4f → sell@v%d %.4f | net=%.2f bps | pnl=$%.2f\n",
                            best.pair, best.buy_venue_id, best.buy_price,
                            best.sell_venue_id, best.sell_price,
                            best.net_spread_bps, best.pnl);
                    last_pair_arb_key = key;
                    last_pair_arb_print_ns = now_print;
                }
                // Execute pair arb trades via HFT executor (if running) or fallback coordinator
                bool submitted = false;
                if (pair_exec_running) {
                    // HFT PATH: Use lock-free SPSC executor for lowest latency
                    pair_arb_order_t order{};
                    order.order_id = pair_arb_exec_next_id();
                    order.signal_ts_ns = std::max(best.buy_ts_ns, best.sell_ts_ns);
                    order.buy_venue_id = best.buy_venue_id;
                    order.buy_side = 1;
                    order.buy_qty = best.quantity;
                    order.buy_price = best.buy_price;
                    // HFT OPTIMIZATION: memcpy + copy-once instead of 2x strncpy
                    // strncpy scans for null and pads remaining bytes - slow for HFT
                    {
                        size_t len = strnlen(best.pair, PAIR_ARB_MAX_SYMBOL_LEN - 1);
                        std::memcpy(order.buy_symbol, best.pair, len);
                        order.buy_symbol[len] = '\0';
                        // Copy from buy to sell - avoids reading best.pair twice
                        std::memcpy(order.sell_symbol, order.buy_symbol, len + 1);
                    }
                    order.sell_venue_id = best.sell_venue_id;
                    order.sell_side = -1;
                    order.sell_qty = best.quantity;  // Same as buy (fees handled by executor)
                    order.sell_price = best.sell_price;
                    order.expected_edge_bps = best.net_spread_bps;
                    order.notional_usd = best.quantity * best.buy_price;

                    if (pair_arb_exec_submit(&order)) {
                        fprintf(stderr, "[PAIR_ARB_HFT] Submitted %s: buy@v%d sell@v%d (id=%llu)\n",
                                best.pair, best.buy_venue_id, best.sell_venue_id,
                                (unsigned long long)order.order_id);
                        submitted = true;
                    }
                    // If HFT submit failed (queue full), fall through to coordinator
                }

                // GRACEFUL DEGRADATION: Fall back to coordinator if HFT executor unavailable or failed
                if (!submitted && pair_coord_ready && pair_arb_coordinator_can_accept(&pair_coord)) {
                    int exec_idx = pair_arb_coordinator_submit(&pair_coord, &best);
                    if (exec_idx >= 0) {
                        fprintf(stderr, "[PAIR_ARB_FALLBACK] Submitted %s: buy@v%d sell@v%d\n",
                                best.pair, best.buy_venue_id, best.sell_venue_id);
                    }
                }
            }
        }

        // Tick pair arb coordinator state machines
        if (pair_coord_ready) {
            pair_arb_coordinator_step(&pair_coord);
        }

        // Record loop timing
        uint64_t loop_elapsed = now_ns() - loop_start;
        g_loop_count.fetch_add(1, std::memory_order_relaxed);
        g_loop_total_ns.fetch_add(loop_elapsed, std::memory_order_relaxed);
        if (had_activity) {
            g_loop_active_count.fetch_add(1, std::memory_order_relaxed);
        }

        // Update max loop time (lock-free)
        uint64_t old_max = g_loop_max_ns.load(std::memory_order_relaxed);
        while (loop_elapsed > old_max) {
            if (g_loop_max_ns.compare_exchange_weak(old_max, loop_elapsed, std::memory_order_relaxed)) break;
        }

        // Print HFT statistics periodically
        uint64_t now = now_ns();
        if (now - last_stats_print >= stats_interval_ns) {
            uint64_t evals = g_sync_eval_count.load(std::memory_order_relaxed);
            uint64_t opps = g_opportunities_found.load(std::memory_order_relaxed);
            uint64_t opps_raw = g_opportunities_raw.load(std::memory_order_relaxed);
            uint64_t opps_drop = g_opportunities_dropped.load(std::memory_order_relaxed);
            uint64_t drop_stale = g_results_filtered_stale.load(std::memory_order_relaxed);
            uint64_t drop_edge = g_results_filtered_edge.load(std::memory_order_relaxed);
            uint64_t drop_nan = g_results_filtered_nan.load(std::memory_order_relaxed);

            // Get order executor stats
            OrderExecutorStats exec_stats = order_executor_stats();

            uint64_t pair_opps = g_pair_arb_found.load(std::memory_order_relaxed);

            uint64_t quotes_recv = g_quotes_received.load(std::memory_order_relaxed);
            uint64_t quotes_invalid = g_quotes_invalid_indices.load(std::memory_order_relaxed);

            uint64_t order_events = g_order_events_seen.load(std::memory_order_relaxed);
            uint64_t order_events_done = g_order_events_terminal.load(std::memory_order_relaxed);
            uint64_t order_events_dropped = order_bus::total_dropped();
            uint64_t order_events_exp = g_order_events_expired.load(std::memory_order_relaxed);
            size_t active_order_states;
            { OrdersLockGuard lock; active_order_states = g_orders_by_client.size(); }
            uint64_t trade_log_drop = trade_log_dropped();
            uint64_t order_journal_drop = order_journal_dropped();

            uint64_t order_events_dropped_delta =
                (order_events_dropped >= last_order_events_dropped)
                    ? (order_events_dropped - last_order_events_dropped)
                    : 0;
            if (order_events_dropped_delta > 0) {
                log_warn("order_event_bus", "dropped",
                         "delta=%llu total=%llu",
                         (unsigned long long)order_events_dropped_delta,
                         (unsigned long long)order_events_dropped);
                if (order_events_dropped_delta >= params::buffers::ORDER_EVENT_RING_SIZE) {
                    log_error("order_event_bus", "drop_burst",
                              "delta=%llu threshold=%d",
                              (unsigned long long)order_events_dropped_delta,
                              params::buffers::ORDER_EVENT_RING_SIZE);
                }
            }
            last_order_events_dropped = order_events_dropped;

            uint64_t pair_arb_signals_dropped = 0;
            if (auto* cache = hft_eval::get_pair_arb_cache()) {
                pair_arb_signals_dropped = pair_arb_cache_signals_dropped(cache);
            }
            uint64_t pair_arb_dropped_delta =
                (pair_arb_signals_dropped >= last_pair_arb_signals_dropped)
                    ? (pair_arb_signals_dropped - last_pair_arb_signals_dropped)
                    : 0;
            if (pair_arb_dropped_delta > 0) {
                log_warn("pair_arb", "signal_drop",
                         "delta=%llu total=%llu",
                         (unsigned long long)pair_arb_dropped_delta,
                         (unsigned long long)pair_arb_signals_dropped);
                if (pair_arb_dropped_delta >= params::buffers::PAIR_ARB_SIGNAL_QUEUE) {
                    log_error("pair_arb", "signal_drop_burst",
                              "delta=%llu threshold=%d",
                              (unsigned long long)pair_arb_dropped_delta,
                              params::buffers::PAIR_ARB_SIGNAL_QUEUE);
                }
            }
            last_pair_arb_signals_dropped = pair_arb_signals_dropped;

            // Exact latency windows (raw samples, exact percentiles)
            LatencyWindowStats rx_parsed = latency_window_stats(LatencyMetricId::RxToParsed);
            LatencyWindowStats parsed_eval = latency_window_stats(LatencyMetricId::ParsedToEval);
            LatencyWindowStats parsed_signal = latency_window_stats(LatencyMetricId::ParsedToSignal);
            LatencyWindowStats rx_signal = latency_window_stats(LatencyMetricId::RxToSignal);

            uint64_t edge_buckets[EDGE_BUCKETS];
            for (int b = 0; b < EDGE_BUCKETS; ++b) {
                edge_buckets[b] = g_edge_buckets[b].load(std::memory_order_relaxed);
            }

            fprintf(stderr, "📊 HFT Stats: evals=%llu tri_opps=%llu (raw=%llu drop=%llu) pair_opps=%llu | quotes=%llu (invalid=%llu)\n",
                    (unsigned long long)evals,
                    (unsigned long long)opps,
                    (unsigned long long)opps_raw,
                    (unsigned long long)opps_drop,
                    (unsigned long long)pair_opps,
                    (unsigned long long)quotes_recv,
                    (unsigned long long)quotes_invalid);
            fprintf(stderr, "🧪 Filters: stale=%llu edge=%llu nan=%llu | max_edge=%.2fbps max_age=%llums\n",
                    (unsigned long long)drop_stale,
                    (unsigned long long)drop_edge,
                    (unsigned long long)drop_nan,
                    g_max_edge_bps,
                    (unsigned long long)(g_max_route_age_ns / NS_PER_MS));

            engine_stats_t eng_stats{};
            runtime_engine_stats(g_ctx, &eng_stats);
            uint64_t ingest_dropped = runtime_ingest_dropped(g_ctx);
            fprintf(stderr, "⚙️  Engine: ticks=%llu drop=%llu results=%llu drop=%llu routes_checked=%llu | ring_hi tick=%llu result=%llu | stale=%llu ingest_drop=%llu\n",
                    (unsigned long long)eng_stats.ticks_received,
                    (unsigned long long)eng_stats.ticks_dropped,
                    (unsigned long long)eng_stats.results_emitted,
                    (unsigned long long)eng_stats.results_dropped,
                    (unsigned long long)eng_stats.routes_checked,
                    (unsigned long long)eng_stats.tick_ring_highwater,
                    (unsigned long long)eng_stats.result_ring_highwater,
                    (unsigned long long)eng_stats.stale_ticks_seen,
                    (unsigned long long)ingest_dropped);

            // Per-venue quote counts for debugging
            fprintf(stderr, "📡 Per-venue: ");
            bool first = true;
            for (const auto &v : venues) {
                if (v.id < 0 || v.id >= MAX_VENUE_STATS) continue;
                if (!first) fprintf(stderr, " ");
                fprintf(stderr, "%s=%llu", v.name.c_str(),
                        (unsigned long long)g_quotes_per_venue[v.id].load(std::memory_order_relaxed));
                first = false;
            }
            fprintf(stderr, "\n");

            const bool metrics_ok = metrics_valid();
            const char* time_source = tsc_available() ? "TSC" : "MONO";
            char freq_buf[24];
            char overhead_cycles_buf[24];
            char overhead_ns_buf[24];
            if (tsc_available()) {
                snprintf(freq_buf, sizeof(freq_buf), "%.3f",
                              (double)tsc_frequency_hz() / (double)params::timing::NS_PER_SEC);
                snprintf(overhead_cycles_buf, sizeof(overhead_cycles_buf), "%llu",
                              (unsigned long long)tsc_overhead_cycles());
                snprintf(overhead_ns_buf, sizeof(overhead_ns_buf), "%.2f",
                              tsc_overhead_cycles() * tsc_ns_per_cycle());
            } else {
                snprintf(freq_buf, sizeof(freq_buf), "N/A");
                snprintf(overhead_cycles_buf, sizeof(overhead_cycles_buf), "N/A");
                snprintf(overhead_ns_buf, sizeof(overhead_ns_buf), "N/A");
            }
            const char* reason = metrics_invalid_reason();
            const char* overhead_applied = (metrics_ok && tsc_available()) ? "true" : "false";
            if (!metrics_ok && reason && *reason) {
                fprintf(stderr,
                        "🧭 Metrics: valid=false time_source=%s freq_ghz=%s overhead_cycles=%s overhead_ns=%s overhead_applied=%s reason=%s\n",
                        time_source,
                        freq_buf,
                        overhead_cycles_buf,
                        overhead_ns_buf,
                        overhead_applied,
                        reason);
            } else {
                fprintf(stderr,
                        "🧭 Metrics: valid=%s time_source=%s freq_ghz=%s overhead_cycles=%s overhead_ns=%s overhead_applied=%s\n",
                        metrics_ok ? "true" : "false",
                        time_source,
                        freq_buf,
                        overhead_cycles_buf,
                        overhead_ns_buf,
                        overhead_applied);
            }

            // IO context heartbeat and venue last-quote age for debugging
            uint64_t hb_count = g_ioc_heartbeat.load(std::memory_order_relaxed);
            uint64_t hb_last = g_ioc_last_heartbeat_ns.load(std::memory_order_relaxed);
            if (!metrics_ok) {
                fprintf(stderr, "🔧 IO heartbeat: count=%llu age_ms=INVALID | quote_age_ms: INVALID\n",
                        (unsigned long long)hb_count);
            } else {
                uint64_t metrics_now = metrics_now_ns();
                // Safe subtraction: avoid underflow when last > now
                uint64_t hb_age_ms = (hb_last > 0 && metrics_now >= hb_last)
                    ? (metrics_now - hb_last) / NS_PER_MS
                    : params::timing::MAX_SENTINEL_AGE_MS;

                auto quote_age_ms = [metrics_now](int venue_id) -> uint64_t {
                    uint64_t last = g_last_quote_time[venue_id].load(std::memory_order_relaxed);
                    return (last > 0 && metrics_now >= last)
                        ? (metrics_now - last) / NS_PER_MS
                        : params::timing::MAX_SENTINEL_AGE_MS;
                };

                fprintf(stderr, "🔧 IO heartbeat: count=%llu age_ms=%llums | quote_age_ms:",
                        (unsigned long long)hb_count,
                        (unsigned long long)hb_age_ms);
                for (const auto &v : venues) {
                    if (v.id < 0 || v.id >= MAX_VENUE_STATS) continue;
                    fprintf(stderr, " %s=%llums",
                            v.name.c_str(),
                            (unsigned long long)quote_age_ms(v.id));
                }
                fprintf(stderr, "\n");
            }

            fprintf(stderr, "⚠️  Stale results per venue:");
            for (const auto &v : venues) {
                if (v.id < 0 || v.id >= MAX_VENUE_STATS) continue;
                fprintf(stderr, " %s=%llu",
                        v.name.c_str(),
                        (unsigned long long)g_results_stale_per_venue[v.id].load(std::memory_order_relaxed));
            }
            fprintf(stderr, "\n");

            fprintf(stderr, "Order events: seen=%llu done=%llu active=%llu dropped=%llu expired=%llu\n",
                    (unsigned long long)order_events,
                    (unsigned long long)order_events_done,
                    (unsigned long long)active_order_states,
                    (unsigned long long)order_events_dropped,
                    (unsigned long long)order_events_exp);
            fprintf(stderr, "🧾 Trade log: dropped=%llu\n",
                    (unsigned long long)trade_log_drop);
            fprintf(stderr, "📘 Order journal: dropped=%llu\n",
                    (unsigned long long)order_journal_drop);

            auto print_latency_window = [&](const char* name, const LatencyWindowStats& s) {
                if (!metrics_ok) {
                    fprintf(stderr, "%s: INVALID | n=%llu drop=%llu units=ns\n",
                            name,
                            (unsigned long long)s.count,
                            (unsigned long long)s.dropped);
                    return;
                }
                if (s.count == 0) {
                    fprintf(stderr, "%s: avg=N/A p50=N/A p90=N/A p99=N/A p99.9=N/A | min=N/A max=N/A | n=0 drop=%llu units=ns\n",
                            name,
                            (unsigned long long)s.dropped);
                    return;
                }
                fprintf(stderr,
                        "%s: avg=%.0fns p50=%lluns p90=%lluns p99=%lluns p99.9=%lluns | min=%lluns max=%lluns | n=%llu drop=%llu units=ns\n",
                        name,
                        s.avg_ns,
                        (unsigned long long)s.p50_ns,
                        (unsigned long long)s.p90_ns,
                        (unsigned long long)s.p99_ns,
                        (unsigned long long)s.p999_ns,
                        (unsigned long long)s.min_ns,
                        (unsigned long long)s.max_ns,
                        (unsigned long long)s.count,
                        (unsigned long long)s.dropped);
            };

            print_latency_window("⏱️  RX->PARSED_ARRAY", rx_parsed);
            print_latency_window("⏱️  PARSED_ARRAY->EVAL_DONE", parsed_eval);
            print_latency_window("⏱️  PARSED_ARRAY->SIGNAL_READY", parsed_signal);
            print_latency_window("⏱️  RX->SIGNAL_READY", rx_signal);
            fprintf(stderr, "🧮 Edge buckets (bps): <0=%llu 0-1=%llu 1-5=%llu 5-10=%llu 10-25=%llu 25-50=%llu 50-100=%llu 100-500=%llu >=500=%llu\n",
                    (unsigned long long)edge_buckets[0],
                    (unsigned long long)edge_buckets[1],
                    (unsigned long long)edge_buckets[2],
                    (unsigned long long)edge_buckets[3],
                    (unsigned long long)edge_buckets[4],
                    (unsigned long long)edge_buckets[5],
                    (unsigned long long)edge_buckets[6],
                    (unsigned long long)edge_buckets[7],
                    (unsigned long long)edge_buckets[8]);

            // Main loop timing stats
            uint64_t loop_cnt = g_loop_count.load(std::memory_order_relaxed);
            uint64_t loop_total = g_loop_total_ns.load(std::memory_order_relaxed);
            uint64_t loop_poll = g_loop_poll_ns.load(std::memory_order_relaxed);
            uint64_t loop_coord = g_loop_coordinator_ns.load(std::memory_order_relaxed);
            uint64_t loop_pair = g_loop_pair_arb_ns.load(std::memory_order_relaxed);
            uint64_t loop_max = g_loop_max_ns.load(std::memory_order_relaxed);
            uint64_t loop_active = g_loop_active_count.load(std::memory_order_relaxed);

            if (loop_cnt > 0) {
                double avg_loop_us = (double)loop_total / (double)loop_cnt / params::timing::NS_TO_US_DIVISOR;
                double avg_poll_us = (double)loop_poll / (double)loop_cnt / params::timing::NS_TO_US_DIVISOR;
                double avg_coord_us = (double)loop_coord / (double)loop_cnt / params::timing::NS_TO_US_DIVISOR;
                double avg_pair_us = (double)loop_pair / (double)loop_cnt / params::timing::NS_TO_US_DIVISOR;
                double active_pct = params::tuning::PERCENTAGE_SCALE * (double)loop_active / (double)loop_cnt;
                fprintf(stderr, "🔄 Main loop: avg=%.1fμs max=%.1fμs | poll=%.1fμs coord=%.1fμs pair=%.1fμs | active=%.1f%%\n",
                        avg_loop_us,
                        (double)loop_max / params::timing::NS_TO_US_DIVISOR,
                        avg_poll_us,
                        avg_coord_us,
                        avg_pair_us,
                        active_pct);
            }

            // T3 Fast Path metrics
            if (hft_eval::g_pair_arb_enabled) {
                uint64_t t3_verified = g_t3_signals_verified.load(std::memory_order_relaxed);
                uint64_t t3_rejected = g_t3_signals_rejected.load(std::memory_order_relaxed);
                uint64_t t3_queue_lat_sum = g_t3_queue_latency_sum_ns.load(std::memory_order_relaxed);
                uint64_t t3_queue_lat_cnt = g_t3_queue_latency_count.load(std::memory_order_relaxed);
                uint64_t t3_queue_lat_max = g_t3_queue_latency_max_ns.load(std::memory_order_relaxed);
                uint64_t t3_verify_sum = g_t3_verify_latency_sum_ns.load(std::memory_order_relaxed);
                uint64_t t3_verify_cnt = g_t3_verify_latency_count.load(std::memory_order_relaxed);
                uint64_t t3_queue_max = g_t3_queue_depth_max.load(std::memory_order_relaxed);

                double avg_queue_lat_us = t3_queue_lat_cnt > 0 ? (double)t3_queue_lat_sum / (double)t3_queue_lat_cnt / params::timing::NS_TO_US_DIVISOR : 0.0;
                double avg_verify_ns = t3_verify_cnt > 0 ? (double)t3_verify_sum / (double)t3_verify_cnt : 0.0;

                fprintf(stderr, "⚡ T3 PairArb: verified=%llu rejected=%llu | queue_lat=%.1fμs (max=%.1fms) | verify=%.0fns | q_depth_max=%llu\n",
                        (unsigned long long)t3_verified,
                        (unsigned long long)t3_rejected,
                        avg_queue_lat_us,
                        (double)t3_queue_lat_max / params::timing::NS_TO_MS_DIVISOR,
                        avg_verify_ns,
                        (unsigned long long)t3_queue_max);
            }

            // Order RTT histogram
            if (exec_stats.rtt_total_count > 0) {
                fprintf(stderr, "📦 Order RTT: avg=%.1fμs p50<%.0fms p90<%.0fms p99<%.0fms max=%.1fms | n=%llu\n",
                        exec_stats.avg_latency_us,
                        exec_stats.rtt_p50_ms,
                        exec_stats.rtt_p90_ms,
                        exec_stats.rtt_p99_ms,
                        exec_stats.rtt_max_ms,
                        (unsigned long long)exec_stats.rtt_total_count);
            }

            // Per-route summary (deferred from hot path)
            uint64_t pos_opps = g_positive_opportunities.load(std::memory_order_relaxed);
            fprintf(stderr, "🔺 Route Stats by venue (positive edge: %llu):\n",
                    (unsigned long long)pos_opps);

            for (const auto &vstats : g_route_stats_by_venue) {
                bool any = false;
                for (size_t r = 0; r < vstats.stats_len; ++r) {
                    if (!vstats.stats)
                        break;
                    const RouteStats &rs = vstats.stats[r];
                    uint64_t route_evals = rs.evals.load(std::memory_order_relaxed);
                    if (route_evals == 0)
                        continue;
                    if (!any) {
                        fprintf(stderr, "   %s (id=%d, start=%s):\n",
                                vstats.venue_name.c_str(), vstats.venue_id,
                                vstats.start_ccy.c_str());
                        any = true;
                    }

                    uint64_t route_pos = rs.positive.load(std::memory_order_relaxed);
                    int64_t best_edge_x1e8 = rs.best_edge_x1e8.load(std::memory_order_relaxed);
                    int64_t last_pnl_x100 = rs.last_pnl_x100.load(std::memory_order_relaxed);

                    double best_edge_bps = (best_edge_x1e8 / params::tuning::X1E8_SCALE) * BPS_SCALE;
                    double last_pnl = last_pnl_x100 / params::tuning::X100_SCALE;
                    double hit_rate = route_evals > 0 ? (100.0 * route_pos / route_evals) : 0.0;

                    const char* status = route_pos > 0 ? "✅" : "⚪";
                    const char* route_name = r < vstats.names.size() ? vstats.names[r].c_str() : "???";
                    fprintf(stderr, "     %s r%zu %-24s | evals=%6llu pos=%5llu (%.1f%%) | best=%.2f bps | pnl=$%.2f\n",
                            status, r, route_name,
                            (unsigned long long)route_evals,
                            (unsigned long long)route_pos,
                            hit_rate, best_edge_bps, last_pnl);
                }
                if (!any) {
                    fprintf(stderr, "   %s (id=%d, start=%s): no route activity\n",
                            vstats.venue_name.c_str(), vstats.venue_id,
                            vstats.start_ccy.c_str());
                }
            }

            if (cfg.print_leg_details) {
                log_triangle_route_prices(g_ctx);
            }

            log_triangle_missing_summary(g_ctx);
            mark_usdc_md_unsupported(venues, now);
            log_no_quote_pairs_snapshot(g_ctx, venues, now, "no-quote-yet", false);

            last_stats_print = now;
        }

        // Adaptive backoff: sub-microsecond when active, CPU-friendly when idle
        if (had_activity) {
            // Activity detected - reset to aggressive polling
            idle_count = 0;
        } else {
            // No activity - increment idle counter (capped)
            if (idle_count < BACKOFF_MAX) ++idle_count;
        }

        // Multi-tier adaptive busy-wait:
        // Tier 1 (0-63): Multiple pause instructions - lowest latency
        // Tier 2 (64-255): sched_yield() - moderate latency, low CPU
        // Tier 3 (256+): nanosleep - highest latency, lowest CPU
        if (idle_count < BACKOFF_TIER1) {
            // Tier 1: Aggressive spin with multiple pause hints
            for (int i = 0; i < params::tuning::CPU_PAUSE_INSTRUCTION_COUNT; ++i) {
                #if defined(__x86_64__) || defined(_M_X64)
                    _mm_pause();
                #elif defined(__aarch64__)
                    __asm__ __volatile__("yield" ::: "memory");
                #endif
            }
        } else if (idle_count < BACKOFF_TIER2) {
            // Tier 2: Yield to other threads but stay runnable
            sched_yield();
        } else {
            // Tier 3: Sleep briefly to reduce CPU usage during extended idle
            struct timespec ts = {0, params::tuning::IDLE_BACKOFF_SLEEP_NS};
            nanosleep(&ts, nullptr);
        }
    }

    fprintf(stderr, "🔄 Shutting down gracefully...\n");
    log_no_quote_pairs_snapshot(g_ctx, venues, now_ns(), "no-quote-final", true);

    if (stage_thread_started && stage_thread.joinable()) {
        stage_thread.join();
    }
    if (balance_thread_started && balance_thread.joinable()) {
        balance_thread.join();
    }

    // Set health override to UNHEALTHY during shutdown (for load balancers)
    if (g_metrics_exporter && *g_metrics_exporter) {
        g_metrics_exporter->set_health_override(HEALTH_UNHEALTHY, "shutting down");
    }

    // ==========================================================================
    // STOP HFT EXECUTORS (before venue disconnect)
    // ==========================================================================
    if (pair_exec_running) {
        fprintf(stderr, "⚡ Stopping pair arb executor...\n");
        pair_arb_exec_stop();
        pair_arb_exec_destroy();
    }

    // Per-venue IO: each adapter owns its io_context and stops it in disconnect()
    fprintf(stderr, "⚡ Stopping venue adapters...\n");

    // Cleanup arb coordinator (frees trading bots and their caches)
    arb_coordinator_destroy(&coord);

    // Cleanup pair arb coordinator
    if (pair_coord_ready) {
        pair_arb_coordinator_destroy(&pair_coord);
    }

    // Cleanup venues (disconnects WebSocket clients)
    // Safe now that io_context thread has stopped
    for (auto &v : venues) {
        v.stream->disconnect(v.stream);
        v.stream->destroy(v.stream);
    }

    runtime_stop(g_ctx);
    runtime_destroy(g_ctx);
    instrument_registry_destroy(ireg);

    cpu_topology_t *topo = cpu_topology_get_global();
    if (topo) {
        cpu_topology_free(topo);
        cpu_topology_set_global(NULL);
    }

    // Cleanup health & metrics infrastructure
    if (g_metrics_exporter) {
        g_metrics_exporter->stop();
        delete g_metrics_exporter;
        g_metrics_exporter = nullptr;
    }
    if (g_health_checker) {
        delete g_health_checker;
        g_health_checker = nullptr;
    }
    fprintf(stderr, "📊 Health & Metrics: shutdown complete\n");

    order_journal_shutdown();
    trade_log_shutdown();
    inventory_ledger_flush(nullptr);

    // Cleanup CURL
    curl_global_cleanup();

    return 0;
}
