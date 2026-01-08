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
#include "core/venue/instrument_id_cache.h"
#include "adapter_state.h"
#include "binance_adapter.h"
#include "bybit_adapter.h"
#include "kraken_adapter.h"
#include "coinbase_adapter.h"
#include "gateio_adapter.h"
#include "kucoin_adapter.h"
#include "okx_adapter.h"
#include "cpu_affinity.h"
#include "tsc_timer.h"
#include "core/utils/timer.h"
#include "adapters/common/http/http_client.h"
#include <curl/curl.h>
#include "order_executor.h"
#include "execution/order_executor_usockets_adapter.h"
#include "execution/order_socket_executor.h"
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
#include "init/venue_supervisor.h"
#include "utils/logger.h"
#include "utils/async_logger.h"
#include "core/utils/thread_utils.h"

// Execution (OrderSocketExecutor-backed)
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

static uint64_t now_cycles() {
    return ticks_now_cycles();
}

// Wrapper for connect_venue_stream that passes g_ctx
static int connect_venue(VenueCtx &v) {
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
    thread_utils::set_thread_name("run_main");
    install_terminate_handler();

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

    // Load config - command line arg takes priority over CONFIG_PATH env var
    AppConfig cfg;
    const char *cfg_path = (argc > 1) ? argv[1] : getenv("CONFIG_PATH");
    if (load_config(cfg, cfg_path) != 0) {
        fprintf(stderr, "Failed to load config\n");
        return 1;
    }
    g_max_edge_bps = cfg.max_edge_bps;
    if (cfg.max_route_age_ms > 0.0) {
        g_max_route_age_cycles = ticks_ns_to_cycles(
            static_cast<uint64_t>(cfg.max_route_age_ms * params::timing::NS_PER_MS));
    } else if (cfg.max_snap_age_ms > 0.0) {
        g_max_route_age_cycles = ticks_ns_to_cycles(
            static_cast<uint64_t>(cfg.max_snap_age_ms * params::timing::NS_PER_MS));
    }

    bootstrap::init_trade_logging();
    venue::instrument_id_cache_init();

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
    bootstrap::init_health_metrics(cfg);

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

    venue_supervisor::VenueSupervisor venue_supervisor;
    for (const auto& v : venues) {
        venue_supervisor::VenueConfig vcfg = venue_supervisor::VenueSupervisor::config_for(v.name);
        if (!venue_supervisor.register_venue(v.id, v.name, vcfg)) {
            fprintf(stderr, "⚠️  Venue supervisor registration failed for %s (id=%d)\n",
                    v.name.c_str(), v.id);
        }
    }
    set_venue_supervisor(&venue_supervisor);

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
        fprintf(stderr, "⚡ Order execution: OrderSocketExecutor (uSockets)\n");
    }

    // Order events are drained on the trading thread loop (non-blocking).
    order_bus::set_callback(on_order_event_v2, nullptr);

    // ==========================================================================
    // CRITICAL FIX: Preload venue metadata BEFORE starting IO thread
    // This performs all blocking HTTP operations (time sync, exchange info, fees)
    // on the main thread before the io_context starts. This prevents these
    // blocking calls from freezing the WebSocket event loop.
    // ==========================================================================
    fprintf(stderr, "⚡ Preloading venue metadata (blocking HTTP ops)...\n");
    for (auto &v : venues) {
        std::vector<const char *> syms;
        for (const auto &s : v.instruments) syms.push_back(s.c_str());

        fprintf(stderr, "   📡 %s: preloading %zu instruments...\n", v.name.c_str(), syms.size());
        v.stream->preload_metadata(v.stream, syms.data(), syms.size());
    }
    fprintf(stderr, "⚡ Venue metadata preload complete\n");

    // ==========================================================================
    // INITIALIZE ORDER SOCKET EXECUTOR (before connecting venues)
    // ==========================================================================
    execution::OrderSocketExecutorConfig order_exec_cfg{};
    for (auto& vcfg : order_exec_cfg.venues) {
        vcfg.venue = -1;
    }
    const size_t venue_cap = order_exec_cfg.venues.size();
    const size_t venue_count = std::min(venues.size(), venue_cap);
    for (size_t i = 0; i < venue_count; ++i) {
        order_exec_cfg.venues[i].venue = venues[i].id;
    }
    if (!order_socket_executor_adapter_init(order_exec_cfg)) {
        fprintf(stderr, "⚠️  OrderSocketExecutor: init failed\n");
    }

    bool order_exec_running = false;
    if (!readonly) {
        order_exec_running = order_socket_executor_adapter_start();
        fprintf(stderr, "%s OrderSocketExecutor: %s\n",
                order_exec_running ? "⚡" : "⚠️ ",
                order_exec_running ? "started" : "not running");
    }

    fprintf(stderr, "⚡ HFT: Per-venue IO threads start on venue connect\n");

    // Attach handlers for all venues (connect happens below)
    for (auto &v : venues) {
        v.stream->attach_on_quote(v.stream, on_quote, nullptr);
        v.stream->attach_on_trade(v.stream, nullptr, nullptr);
        v.stream->attach_on_depth(v.stream, on_depth, nullptr);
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
            thread_utils::set_thread_name("stage_run");
            for (int stage = 0; stage < max_venues && !g_shutdown_requested.load(std::memory_order_relaxed); ++stage) {
                const auto &v = venues[stage];
                fprintf(stderr, "🧪 Stage %d/%d: connecting %s\n", stage + 1, max_venues, v.name.c_str());
                connect_venue(venues[stage]);

                StageSnapshot start = capture_stage_snapshot();
                uint64_t step_cycles = ticks_ns_to_cycles(
                    static_cast<uint64_t>(step_sec) * params::timing::NS_PER_SEC);
                uint64_t end_cycles = start.ts_cycles + step_cycles;
                while (!g_shutdown_requested.load(std::memory_order_relaxed) && now_cycles() < end_cycles) {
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
        if (ok && !readonly && order_exec_running) {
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

    printf("🔵 Event-driven streaming active... (Ctrl+C to stop)\n");

    // NOTE: Order Executor initialization moved to BEFORE io_context starts
    // to avoid OpenSSL contention between CURL and WebSocket SSL operations

    fprintf(stderr, "⚡ SYNC EVAL MODE (sync-only): ~80ns tick-to-decision + direct order send\n");

    // ==========================================================================
    // START METRICS EXPORTER
    // ==========================================================================
    bootstrap::register_standard_metrics(venues);
    bootstrap::start_metrics_server();

    // Main loop - poll for results and print stats
    uint64_t last_stats_print_cycles = now_cycles();
    const uint64_t stats_interval_cycles =
        ticks_ns_to_cycles(params::timing::STATS_PRINT_INTERVAL_NS);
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
        pair_exec_cfg.print_decisions = params::apps::PAIR_ARB_PRINT_DECISIONS;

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
    if (pair_coord_ready && reconciled_ok >= params::apps::PAIR_ARB_MIN_VENUES && order_exec_running) {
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
        thread_utils::set_thread_name("balance");
        std::unordered_map<int, uint64_t> last_fail_cycles;
        const uint64_t log_interval_cycles =
            ticks_ns_to_cycles(params::timing::BALANCE_LOG_INTERVAL_NS);
        std::array<venue_balance_t, BALANCE_CACHE_MAX_CURRENCIES> balances{};

        while (!g_shutdown_requested.load(std::memory_order_relaxed)) {
            uint64_t now = now_cycles();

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
                        uint64_t ts = bal.ts_local_cycles ? static_cast<uint64_t>(bal.ts_local_cycles) : now;
                        balance_cache_update(v.id, bal.currency, bal.free, bal.locked, ts);
                        double total = bal.total > 0.0 ? bal.total : (bal.free + bal.locked);
                        inventory_ledger_on_balance(v.id, bal.currency, total, ts);
                    }
                    balance_cache_fetch_done(v.id, 0);
                } else {
                    balance_cache_fetch_done(v.id, 1);
                    uint64_t &last = last_fail_cycles[v.id];
                    if (now - last > log_interval_cycles) {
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
    static uint64_t last_pair_arb_print_cycles = 0;
    const uint64_t pair_arb_print_cooldown_cycles =
        ticks_ns_to_cycles(params::timing::PAIR_ARB_LOG_COOLDOWN_NS);

    while (!g_shutdown_requested.load(std::memory_order_acquire)) {
        uint64_t loop_start = now_cycles();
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
        uint64_t t0_poll = now_cycles();
        size_t events_drained = order_bus::drain_all(params::apps::ORDER_EVENT_DRAIN_LIMIT);
        uint64_t poll_elapsed = now_cycles() - t0_poll;
        g_loop_poll_cycles.fetch_add(poll_elapsed, std::memory_order_relaxed);
        if (events_drained > 0) had_activity = true;

        // Cleanup orphaned order states (TTL-based, runs every 5s)
        // Prevents unbounded map growth on network partition
        cleanup_expired_orders(static_cast<int64_t>(now_cycles()));

        // Arb coordinator step
        uint64_t t0_coord = now_cycles();
        arb_coordinator_step(&coord);
        uint64_t coord_elapsed = now_cycles() - t0_coord;
        g_loop_coordinator_cycles.fetch_add(coord_elapsed, std::memory_order_relaxed);

        // Poll cross-venue pair arbitrage opportunities
        // T3 Fast Path: Use pair_arb_verify_step (SIMD depth verification ~16ns)
        // Fallback: Use runtime_poll_pair_arb (polling-based ~78ns)
        if (pair_arb_enabled) {
            uint64_t t0_pair = now_cycles();
            pair_arb_result pair_results[params::buffers::PAIR_ARB_SIGNAL_QUEUE];
            size_t n_pair = 0;

            // T3 FAST PATH: Drain signal queue and verify with SIMD
            // NOTE: runtime_poll_pair_arb was removed - T3 is now the only path
            if (hft_eval::g_pair_arb_enabled) {
                n_pair = pair_arb_verify_step(&t3_depth_verifier, pair_results, params::buffers::PAIR_ARB_SIGNAL_QUEUE);
            }

            uint64_t pair_elapsed = now_cycles() - t0_pair;
            g_loop_pair_arb_cycles.fetch_add(pair_elapsed, std::memory_order_relaxed);

            if (n_pair > 0) {
                had_activity = true;
                g_pair_arb_found.fetch_add(n_pair, std::memory_order_relaxed);

                // Only print best opportunity, and only if changed or cooldown expired
                const auto &best = pair_results[0];  // Sorted by net_spread_bps descending
                char key[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
                snprintf(key, sizeof(key), "%s|%d|%d|%.0f", best.pair, best.buy_venue_id, best.sell_venue_id, best.net_spread_bps);
                uint64_t now_print = now_cycles();

                if (key != last_pair_arb_key || (now_print - last_pair_arb_print_cycles) > pair_arb_print_cooldown_cycles) {
                    fprintf(stderr, "💹 PAIR ARB: %s | buy@v%d %.4f → sell@v%d %.4f | net=%.2f bps | pnl=$%.2f\n",
                            best.pair, best.buy_venue_id, best.buy_price,
                            best.sell_venue_id, best.sell_price,
                            best.net_spread_bps, best.pnl);
                    last_pair_arb_key = key;
                    last_pair_arb_print_cycles = now_print;
                }
                // Execute pair arb trades via coordinator (OrderSocketExecutor-backed)
                if (pair_coord_ready && pair_arb_coordinator_can_accept(&pair_coord)) {
                    int exec_idx = pair_arb_coordinator_submit(&pair_coord, &best);
                    if (exec_idx >= 0) {
                        fprintf(stderr, "[PAIR_ARB] Submitted %s: buy@v%d sell@v%d\n",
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
        uint64_t loop_elapsed = now_cycles() - loop_start;
        g_loop_count.fetch_add(1, std::memory_order_relaxed);
        g_loop_total_cycles.fetch_add(loop_elapsed, std::memory_order_relaxed);
        if (had_activity) {
            g_loop_active_count.fetch_add(1, std::memory_order_relaxed);
        }

        // Update max loop time (lock-free)
        uint64_t old_max = g_loop_max_cycles.load(std::memory_order_relaxed);
        while (loop_elapsed > old_max) {
            if (g_loop_max_cycles.compare_exchange_weak(old_max, loop_elapsed, std::memory_order_relaxed)) break;
        }

        // Print HFT statistics periodically
        uint64_t now = now_cycles();
        if (now - last_stats_print_cycles >= stats_interval_cycles) {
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

            // Latency stats
            uint64_t lat_count = g_latency_count.load(std::memory_order_relaxed);
            uint64_t lat_sum = g_latency_sum_cycles.load(std::memory_order_relaxed);
            uint64_t lat_min = g_latency_min_cycles.load(std::memory_order_relaxed);
            uint64_t lat_max = g_latency_max_cycles.load(std::memory_order_relaxed);
            uint64_t lat_avg_cycles = lat_count > 0 ? (lat_sum / lat_count) : 0;
            double lat_avg_ns = lat_count > 0 ? static_cast<double>(ticks_cycles_to_ns(lat_avg_cycles)) : 0.0;
            uint64_t lat_min_ns = (lat_min == UINT64_MAX) ? 0 : ticks_cycles_to_ns(lat_min);
            uint64_t lat_max_ns = ticks_cycles_to_ns(lat_max);
            uint64_t ingest_count = g_ingest_to_decision_count.load(std::memory_order_relaxed);
            uint64_t ingest_sum = g_ingest_to_decision_sum_cycles.load(std::memory_order_relaxed);
            uint64_t ingest_min = g_ingest_to_decision_min_cycles.load(std::memory_order_relaxed);
            uint64_t ingest_max = g_ingest_to_decision_max_cycles.load(std::memory_order_relaxed);
            uint64_t ingest_avg_cycles = ingest_count > 0 ? (ingest_sum / ingest_count) : 0;
            double ingest_avg_ns = ingest_count > 0 ? static_cast<double>(ticks_cycles_to_ns(ingest_avg_cycles)) : 0.0;
            uint64_t ingest_min_ns = (ingest_min == UINT64_MAX) ? 0 : ticks_cycles_to_ns(ingest_min);
            uint64_t ingest_max_ns = ticks_cycles_to_ns(ingest_max);

            uint64_t edge_buckets[EDGE_BUCKETS];
            for (int b = 0; b < EDGE_BUCKETS; ++b) {
                edge_buckets[b] = g_edge_buckets[b].load(std::memory_order_relaxed);
            }

            // Calculate p50/p99 approximations from buckets
            static constexpr int N_BUCKETS = params::tuning::LATENCY_BUCKET_COUNT;
            uint64_t buckets[N_BUCKETS];
            for (int b = 0; b < N_BUCKETS; ++b) buckets[b] = g_latency_buckets[b].load(std::memory_order_relaxed);
            uint64_t bucket_total = 0;
            for (int b = 0; b < N_BUCKETS; ++b) bucket_total += buckets[b];
            uint64_t ingest_buckets[N_BUCKETS];
            for (int b = 0; b < N_BUCKETS; ++b) {
                ingest_buckets[b] = g_ingest_to_decision_buckets[b].load(std::memory_order_relaxed);
            }
            uint64_t ingest_bucket_total = 0;
            for (int b = 0; b < N_BUCKETS; ++b) ingest_bucket_total += ingest_buckets[b];

            // Find p50 and p99 bucket thresholds (use params + UINT64_MAX sentinel)
            static const uint64_t bucket_thresh[] = {
                params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[0],
                params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[1],
                params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[2],
                params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[3],
                params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[4],
                params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[5],
                params::tuning::LATENCY_BUCKET_THRESHOLDS_NS[6],
                UINT64_MAX  // Sentinel for everything beyond last threshold
            };
            uint64_t p50_ns = 0, p99_ns = 0, p999_ns = 0;
            uint64_t cumsum = 0;
            const uint64_t p50_target = (bucket_total * params::tuning::PERCENTILE_P50) / params::tuning::PERCENTILE_P100;
            const uint64_t p99_target = (bucket_total * params::tuning::PERCENTILE_P99) / params::tuning::PERCENTILE_P100;
            const uint64_t p999_target = (bucket_total * 999) / 1000;
            for (int b = 0; b < N_BUCKETS; ++b) {
                cumsum += buckets[b];
                if (p50_ns == 0 && cumsum >= p50_target) p50_ns = bucket_thresh[b];
                if (p99_ns == 0 && cumsum >= p99_target) p99_ns = bucket_thresh[b];
                if (p999_ns == 0 && cumsum >= p999_target) p999_ns = bucket_thresh[b];
            }
            uint64_t ingest_p50_ns = 0, ingest_p99_ns = 0, ingest_p999_ns = 0;
            uint64_t ingest_cumsum = 0;
            const uint64_t ingest_p50_target =
                (ingest_bucket_total * params::tuning::PERCENTILE_P50) / params::tuning::PERCENTILE_P100;
            const uint64_t ingest_p99_target =
                (ingest_bucket_total * params::tuning::PERCENTILE_P99) / params::tuning::PERCENTILE_P100;
            const uint64_t ingest_p999_target = (ingest_bucket_total * 999) / 1000;
            for (int b = 0; b < N_BUCKETS; ++b) {
                ingest_cumsum += ingest_buckets[b];
                if (ingest_p50_ns == 0 && ingest_cumsum >= ingest_p50_target) ingest_p50_ns = bucket_thresh[b];
                if (ingest_p99_ns == 0 && ingest_cumsum >= ingest_p99_target) ingest_p99_ns = bucket_thresh[b];
                if (ingest_p999_ns == 0 && ingest_cumsum >= ingest_p999_target) ingest_p999_ns = bucket_thresh[b];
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
                    (unsigned long long)(tsc_to_ns(g_max_route_age_cycles) / NS_PER_MS));

            engine_stats_t eng_stats{};
            runtime_engine_stats(g_ctx, &eng_stats);
            uint64_t ingest_dropped = runtime_ingest_dropped(g_ctx);
            fprintf(stderr, "⚙️  Engine: ticks=%llu drop=%llu results=%llu drop=%llu | ring_hi tick=%llu result=%llu | stale=%llu ingest_drop=%llu\n",
                    (unsigned long long)eng_stats.ticks_received,
                    (unsigned long long)eng_stats.ticks_dropped,
                    (unsigned long long)eng_stats.results_emitted,
                    (unsigned long long)eng_stats.results_dropped,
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

            // WS ingress queue stats (enqueue/dequeue/drop + max depth/latency)
            fprintf(stderr, "📥 WS ingress: ");
            first = true;
            for (const auto &v : venues) {
                if (!v.stream || !v.stream->get_adapter_state) continue;
                auto* st = static_cast<adapter::CommonState*>(v.stream->get_adapter_state(v.stream));
                if (!st) continue;
                if (!first) fprintf(stderr, " ");
                const uint64_t enq = st->ws_ingress_stats.enqueued.load(std::memory_order_relaxed);
                const uint64_t deq = st->ws_ingress_stats.dequeued.load(std::memory_order_relaxed);
                const uint64_t drop = st->ws_ingress_stats.dropped.load(std::memory_order_relaxed);
                const uint64_t max_depth = st->ws_ingress_stats.max_depth.load(std::memory_order_relaxed);
                const uint64_t max_delay_cycles = st->ws_ingress_stats.max_delay_cycles.load(std::memory_order_relaxed);
                const double max_delay_us = tsc_to_ns(max_delay_cycles) / 1000.0;
                fprintf(stderr, "%s=e%llu d%llu drop%llu md%llu qmax=%.1fus",
                        v.name.c_str(),
                        (unsigned long long)enq,
                        (unsigned long long)deq,
                        (unsigned long long)drop,
                        (unsigned long long)max_depth,
                        max_delay_us);
                first = false;
            }
            fprintf(stderr, "\n");

            // IO context heartbeat and venue last-quote age for debugging
            uint64_t hb_count = g_ioc_heartbeat.load(std::memory_order_relaxed);
            uint64_t hb_last = g_ioc_last_heartbeat_cycles.load(std::memory_order_relaxed);
            // Safe subtraction: avoid underflow when last > now (clock drift, NTP adjustment)
            uint64_t hb_age_ms = (hb_last > 0 && now >= hb_last)
                ? tsc_to_ns(now - hb_last) / NS_PER_MS
                : params::timing::MAX_SENTINEL_AGE_MS;

            // Calculate age since last quote per venue (in ms)
            // Safe subtraction: avoid underflow when last > now
            auto quote_age_ms = [now](int venue_id) -> uint64_t {
                uint64_t last = g_last_quote_time[venue_id].load(std::memory_order_relaxed);
                return (last > 0 && now >= last)
                    ? tsc_to_ns(now - last) / NS_PER_MS
                    : params::timing::MAX_SENTINEL_AGE_MS;
            };

            fprintf(stderr, "🔧 IO heartbeat: count=%llu age=%llums | quote_age:",
                    (unsigned long long)hb_count,
                    (unsigned long long)hb_age_ms);
            for (const auto &v : venues) {
                if (v.id < 0 || v.id >= MAX_VENUE_STATS) continue;
                fprintf(stderr, " %s=%llums",
                        v.name.c_str(),
                        (unsigned long long)quote_age_ms(v.id));
            }
            fprintf(stderr, "\n");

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

            fprintf(stderr, "⏱️  Latency: avg=%.0fns p50<=%lluns p99<=%lluns p999<=%lluns | min=%lluns max=%lluns\n",
                    lat_avg_ns,
                    (unsigned long long)p50_ns,
                    (unsigned long long)p99_ns,
                    (unsigned long long)p999_ns,
                    (unsigned long long)lat_min_ns,
                    (unsigned long long)lat_max_ns);
            fprintf(stderr,
                    "⏱️  Ingest->Decision: avg=%.0fns p50<=%lluns p99<=%lluns p999<=%lluns | min=%lluns max=%lluns\n",
                    ingest_avg_ns,
                    (unsigned long long)ingest_p50_ns,
                    (unsigned long long)ingest_p99_ns,
                    (unsigned long long)ingest_p999_ns,
                    (unsigned long long)ingest_min_ns,
                    (unsigned long long)ingest_max_ns);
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
            uint64_t loop_total = g_loop_total_cycles.load(std::memory_order_relaxed);
            uint64_t loop_poll = g_loop_poll_cycles.load(std::memory_order_relaxed);
            uint64_t loop_coord = g_loop_coordinator_cycles.load(std::memory_order_relaxed);
            uint64_t loop_pair = g_loop_pair_arb_cycles.load(std::memory_order_relaxed);
            uint64_t loop_max = g_loop_max_cycles.load(std::memory_order_relaxed);
            uint64_t loop_active = g_loop_active_count.load(std::memory_order_relaxed);

            if (loop_cnt > 0) {
                uint64_t avg_loop_cycles = loop_total / loop_cnt;
                uint64_t avg_poll_cycles = loop_poll / loop_cnt;
                uint64_t avg_coord_cycles = loop_coord / loop_cnt;
                uint64_t avg_pair_cycles = loop_pair / loop_cnt;
                double avg_loop_us = static_cast<double>(ticks_cycles_to_ns(avg_loop_cycles)) / params::timing::NS_TO_US_DIVISOR;
                double avg_poll_us = static_cast<double>(ticks_cycles_to_ns(avg_poll_cycles)) / params::timing::NS_TO_US_DIVISOR;
                double avg_coord_us = static_cast<double>(ticks_cycles_to_ns(avg_coord_cycles)) / params::timing::NS_TO_US_DIVISOR;
                double avg_pair_us = static_cast<double>(ticks_cycles_to_ns(avg_pair_cycles)) / params::timing::NS_TO_US_DIVISOR;
                double max_loop_us = static_cast<double>(ticks_cycles_to_ns(loop_max)) / params::timing::NS_TO_US_DIVISOR;
                double active_pct = params::tuning::PERCENTAGE_SCALE * (double)loop_active / (double)loop_cnt;
                fprintf(stderr, "🔄 Main loop: avg=%.1fμs max=%.1fμs | poll=%.1fμs coord=%.1fμs pair=%.1fμs | active=%.1f%%\n",
                        avg_loop_us,
                        max_loop_us,
                        avg_poll_us,
                        avg_coord_us,
                        avg_pair_us,
                        active_pct);
            }

            // T3 Fast Path metrics
            if (hft_eval::g_pair_arb_enabled) {
                uint64_t t3_verified = g_t3_signals_verified.load(std::memory_order_relaxed);
                uint64_t t3_rejected = g_t3_signals_rejected.load(std::memory_order_relaxed);
                uint64_t t3_queue_lat_sum = g_t3_queue_latency_sum_cycles.load(std::memory_order_relaxed);
                uint64_t t3_queue_lat_cnt = g_t3_queue_latency_count.load(std::memory_order_relaxed);
                uint64_t t3_queue_lat_max = g_t3_queue_latency_max_cycles.load(std::memory_order_relaxed);
                uint64_t t3_verify_sum = g_t3_verify_latency_sum_cycles.load(std::memory_order_relaxed);
                uint64_t t3_verify_cnt = g_t3_verify_latency_count.load(std::memory_order_relaxed);
                uint64_t t3_queue_max = g_t3_queue_depth_max.load(std::memory_order_relaxed);

                uint64_t avg_queue_cycles = t3_queue_lat_cnt > 0 ? (t3_queue_lat_sum / t3_queue_lat_cnt) : 0;
                uint64_t avg_verify_cycles = t3_verify_cnt > 0 ? (t3_verify_sum / t3_verify_cnt) : 0;
                double avg_queue_lat_us = t3_queue_lat_cnt > 0
                    ? static_cast<double>(ticks_cycles_to_ns(avg_queue_cycles)) / params::timing::NS_TO_US_DIVISOR
                    : 0.0;
                double avg_verify_ns = t3_verify_cnt > 0
                    ? static_cast<double>(ticks_cycles_to_ns(avg_verify_cycles))
                    : 0.0;
                double max_queue_ms = static_cast<double>(ticks_cycles_to_ns(t3_queue_lat_max)) / params::timing::NS_TO_MS_DIVISOR;

                fprintf(stderr, "⚡ T3 PairArb: verified=%llu rejected=%llu | queue_lat=%.1fμs (max=%.1fms) | verify=%.0fns | q_depth_max=%llu\n",
                        (unsigned long long)t3_verified,
                        (unsigned long long)t3_rejected,
                        avg_queue_lat_us,
                        max_queue_ms,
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

            last_stats_print_cycles = now;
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
            // Tier 3: Avoid nanosleep in hot loop for deterministic latency
            if (params::tuning::IDLE_BACKOFF_SLEEP_NS > 0) {
                struct timespec ts = {0, params::tuning::IDLE_BACKOFF_SLEEP_NS};
                nanosleep(&ts, nullptr);
            } else {
                sched_yield();
            }
        }
    }

    fprintf(stderr, "🔄 Shutting down gracefully...\n");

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
    // STOP ORDER SOCKET EXECUTOR (before venue disconnect)
    // ==========================================================================
    if (order_exec_running) {
        fprintf(stderr, "⚡ Stopping OrderSocketExecutor...\n");
        order_socket_executor_adapter_stop();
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
