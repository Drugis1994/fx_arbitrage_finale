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
#include "utils/ringbuffer.h"
#include "engine/results.h"
#include "utils/ticks.h"
#include "engine/routes.h"
#include "trading_bot.h"
#include "arb_coordinator.h"
#include "pair_arb_planner.h"
#include "instrument_registry.h"
#include "config/config.h"
#include "venue/venue_symbol_normalizer.h"
#include "venue/venue_stream.h"
#include "binance_adapter.h"
#include "binance_fix/binance_fix_adapter.h"
#include "kraken_adapter.h"
#include "coinbase_adapter.h"
#include "bybit_adapter.h"
#include "okx_adapter.h"
#include "gateio_adapter.h"
#include "kucoin_adapter.h"
#include "cpu_affinity.h"
#include "tsc_timer.h"
#include "core/utils/timer.h"
#include "adapters/common/http_client.h"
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

// =============================================================================
// Global State
// =============================================================================

static runtime_ctx *g_ctx = nullptr;

// Graceful shutdown flag
static std::atomic<bool> g_shutdown_requested{false};
static std::atomic<bool> g_kill_switch_handled{false};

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
        void *bt[64];
        int n = backtrace(bt, 64);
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

// Wrapper for connect_venue_stream that passes g_ctx
static int connect_venue(VenueCtx &v) {
    return connect_venue_stream(v, g_ctx);
}

static bool startup_reconcile_venue(VenueCtx &v, bool require_open_orders) {
    if (!v.stream) {
        fprintf(stderr, "⚠️  reconcile: %s missing stream\n", v.name.c_str());
        return false;
    }

    bool ok = true;
    uint64_t now = ticks_now_ns();

    if (!v.stream->get_balances) {
        fprintf(stderr, "⚠️  reconcile: %s missing get_balances\n", v.name.c_str());
        ok = false;
    } else {
        std::array<venue_balance_t, 256> balances{};
        size_t n_out = 0;
        int rc = v.stream->get_balances(v.stream, balances.data(), balances.size(), &n_out);
        if (rc != 0) {
            fprintf(stderr, "⚠️  reconcile: %s get_balances failed\n", v.name.c_str());
            ok = false;
        } else {
            for (size_t i = 0; i < n_out; ++i) {
                const auto &bal = balances[i];
                uint64_t ts = bal.ts_local ? bal.ts_local : now;
                balance_cache_update(v.id, bal.currency, bal.free, bal.locked, ts);
                double total = bal.total > 0.0 ? bal.total : (bal.free + bal.locked);
                inventory_ledger_on_balance(v.id, bal.currency, total, ts);
            }
        }
    }

    if (require_open_orders) {
        if (!v.stream->get_open_orders) {
            fprintf(stderr, "⚠️  reconcile: %s missing get_open_orders (fail-closed)\n", v.name.c_str());
            ok = false;
        } else {
            std::array<venue_order_t, 256> orders{};
            size_t n_out = 0;
            int rc = v.stream->get_open_orders(v.stream, orders.data(), orders.size(), &n_out);
            if (rc != 0) {
                fprintf(stderr, "⚠️  reconcile: %s get_open_orders failed (fail-closed)\n", v.name.c_str());
                ok = false;
            } else {
                for (size_t i = 0; i < n_out; ++i) {
                    const auto &ord = orders[i];
                    if (!ord.order_id[0] && !ord.client_order_id[0])
                        continue;
                    adapter::OrderEvent ev{};
                    ev.venue_id = v.id;
                    ev.type = adapter::OrderEventType::SNAPSHOT;
                    if (ord.client_order_id[0]) ev.client_order_id = ord.client_order_id;
                    if (ord.order_id[0]) ev.venue_order_id = ord.order_id;
                    if (ord.symbol[0]) ev.symbol = ord.symbol;
                    ev.side = static_cast<int8_t>(order_side_from_str(ord.side));
                    ev.filled_qty = ord.filled;
                    if (ord.size > 0.0 && ord.filled >= 0.0) {
                        double rem = ord.size - ord.filled;
                        if (rem > 0.0) ev.remaining_qty = rem;
                    }
                    if (ord.avg_price > 0.0) ev.avg_price = ord.avg_price;
                    else if (ord.price > 0.0) ev.avg_price = ord.price;
                    ev.ts_ns_local = ord.ts_local ? static_cast<int64_t>(ord.ts_local)
                                                  : static_cast<int64_t>(now);
                    on_order_event(ev, nullptr);
                }
            }
        }
    }

    return ok;
}

// capture_stage_snapshot, log_stage_delta, and all quote/edge counters
// are now in loop/statistics.h (stats:: namespace)
// Event callbacks (on_quote, on_balance, on_error, on_status) are in
// events/hft_eval.h (hft_eval:: namespace)

// =============================================================================
// Main
// =============================================================================

int main(int argc, char *argv[]) {
    setvbuf(stdout, NULL, _IONBF, 0);
    setvbuf(stderr, NULL, _IONBF, 0);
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
    if (tsc_init() == 0) {
        fprintf(stderr, "✓ TSC timer: calibrated and ready\n");
    } else {
        fprintf(stderr, "⚠️  TSC timer initialization failed\n");
    }

    // Load config - command line arg takes priority over CONFIG_PATH env var
    AppConfig cfg;
    const char *cfg_path = (argc > 1) ? argv[1] : getenv("CONFIG_PATH");
    if (load_config(cfg, cfg_path) != 0) {
        fprintf(stderr, "Failed to load config\n");
        return 1;
    }
    g_max_edge_bps = cfg.max_edge_bps;
    if (cfg.max_route_age_ms > 0.0) {
        g_max_route_age_ns = static_cast<uint64_t>(cfg.max_route_age_ms * 1e6);
    } else if (cfg.max_snap_age_ms > 0.0) {
        g_max_route_age_ns = static_cast<uint64_t>(cfg.max_snap_age_ms * 1e6);
    }

    const char *trade_log_env = getenv("TRADE_LOG_CSV");
    const char *trade_log_path = (trade_log_env && *trade_log_env) ? trade_log_env : "data/trade_log.csv";
    if (trade_log_env && (strcmp(trade_log_env, "off") == 0 || strcmp(trade_log_env, "0") == 0)) {
        fprintf(stderr, "🧾 Trade log: disabled (TRADE_LOG_CSV=%s)\n", trade_log_env);
    } else {
        trade_log_init(trade_log_path);
        fprintf(stderr, "🧾 Trade log: %s\n", trade_log_path);
    }

    const char *order_journal_env = getenv("ORDER_JOURNAL_CSV");
    const char *order_journal_path = (order_journal_env && *order_journal_env)
        ? order_journal_env : "data/order_journal.csv";
    if (order_journal_env && (strcmp(order_journal_env, "off") == 0 || strcmp(order_journal_env, "0") == 0)) {
        fprintf(stderr, "📘 Order journal: disabled (ORDER_JOURNAL_CSV=%s)\n", order_journal_env);
    } else {
        order_journal_init(order_journal_path);
        fprintf(stderr, "📘 Order journal: %s\n", order_journal_path);
    }

    // ==========================================================================
    // TRADING MODE BANNER AND SAFETY CHECK
    // ==========================================================================
    bool readonly = (cfg.mode == TradingMode::READONLY);
    if (readonly) {
        fprintf(stderr, "\n");
        fprintf(stderr, "╔═══════════════════════════════════════════════════════════════╗\n");
        fprintf(stderr, "║              READONLY MODE ACTIVE                             ║\n");
        fprintf(stderr, "║  Mainnet feeds only; order execution is disabled.            ║\n");
        fprintf(stderr, "║  No live trading will be attempted.                          ║\n");
        fprintf(stderr, "╚═══════════════════════════════════════════════════════════════╝\n");
        fprintf(stderr, "\n");
    } else {
        // PRODUCTION MODE - require explicit confirmation
        fprintf(stderr, "\n");
        fprintf(stderr, "╔═══════════════════════════════════════════════════════════════╗\n");
        fprintf(stderr, "║          PRODUCTION MODE - LIVE TRADING                       ║\n");
        fprintf(stderr, "║  Orders will execute on REAL exchanges with REAL funds!      ║\n");
        fprintf(stderr, "║  Set mode=readonly in config to disable order execution.     ║\n");
        fprintf(stderr, "╚═══════════════════════════════════════════════════════════════╝\n");
        fprintf(stderr, "\n");

        if (!cfg.confirm_production) {
            fprintf(stderr, "ERROR: Production mode requires explicit confirmation.\n");
            fprintf(stderr, "       Set confirm_production=true in the config file.\n");
            fprintf(stderr, "       Or set mode=readonly for safe read-only mode.\n");
            return 1;
        }
        fprintf(stderr, "confirm_production acknowledged - proceeding with LIVE TRADING\n\n");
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
    // HFT BALANCE CACHE
    // Initialize before venues for accurate balance tracking
    // ==========================================================================
    balance_cache_config_t balance_cfg = {
        .min_fetch_interval_ns = 1000000000ULL,    // 1 second
        .rate_limit_backoff_ns = 5000000000ULL,    // 5 seconds
        .stale_threshold_ns = 10000000000ULL,      // 10 seconds
        .min_balance_buffer = cfg.min_balance_buffer > 0 ? cfg.min_balance_buffer : 0.05,
        .auto_fetch_on_miss = 0
    };
    balance_cache_init(&balance_cfg);
    const char *ledger_env = getenv("INVENTORY_LEDGER_PATH");
    bool ledger_persist_enabled = true;
    if (ledger_env && (strcmp(ledger_env, "off") == 0 || strcmp(ledger_env, "0") == 0)) {
        ledger_persist_enabled = false;
    }
    const char *ledger_path = nullptr;
    if (ledger_persist_enabled) {
        ledger_path = (ledger_env && *ledger_env) ? ledger_env : "data/inventory_ledger.csv";
    }
    double ledger_secs = 5.0;
    const char *ledger_secs_env = getenv("INVENTORY_LEDGER_PERSIST_SECS");
    if (ledger_secs_env && *ledger_secs_env) {
        double parsed = strtod(ledger_secs_env, nullptr);
        if (parsed >= 0.0)
            ledger_secs = parsed;
    }
    uint64_t ledger_interval_ns = (ledger_persist_enabled && ledger_secs > 0.0)
                                  ? (uint64_t)(ledger_secs * 1e9)
                                  : 0;
    inventory_ledger_config_t inv_cfg = {
        .max_abs_diff = 1.0,
        .max_rel_diff = 0.01,
        .persist_path = ledger_path,
        .persist_interval_ns = ledger_interval_ns
    };
    inventory_ledger_init(&inv_cfg);
    fprintf(stderr, "✓ Balance cache: initialized (buffer=%.1f%%)\n",
            balance_cfg.min_balance_buffer * 100.0);
    if (ledger_persist_enabled) {
        fprintf(stderr, "📒 Inventory ledger: %s (persist %.1fs)\n",
                ledger_path ? ledger_path : "(auto)", ledger_secs);
    } else {
        fprintf(stderr, "📒 Inventory ledger: persistence disabled\n");
    }

    // ==========================================================================
    // HEALTH & METRICS INFRASTRUCTURE
    // Initialize before venues for accurate connectivity tracking
    // ==========================================================================
    metrics_init();  // Initialize global metric singletons

    // Configure health checker for our venue count
    health_checker_config_t health_cfg = health_checker_config_default();
    health_cfg.n_venues = cfg.venues.size();
    health_cfg.min_venues_connected = 1;  // Degraded if all venues down
    health_cfg.quote_stale_threshold_ns = 5ULL * 1000000000ULL;  // 5s stale threshold
    g_health_checker = new health::HealthChecker(&health_cfg);

    // Configure metrics exporter for Prometheus scraping
    metrics_exporter_config_t exporter_cfg = metrics_exporter_config_default();
    exporter_cfg.port = 9090;  // Default Prometheus port
    exporter_cfg.metrics_prefix = "arb";
    g_metrics_exporter = new health::MetricsExporter(&exporter_cfg);

    if (*g_health_checker && *g_metrics_exporter) {
        // Register health checks with exporter
        g_health_checker->register_all(g_metrics_exporter->handle());
        fprintf(stderr, "✓ Health & Metrics: initialized (port 9090)\n");
    } else {
        fprintf(stderr, "⚠️  Health & Metrics: initialization failed\n");
    }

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
    std::vector<VenueCtx> venues;
    for (const auto &v : cfg.venues) {
        venue_config_t vcfg = {};
        vcfg.venue_id = v.id;
        vcfg.rest_url = v.rest_url.empty() ? nullptr : v.rest_url.c_str();
        vcfg.ws_url = v.ws_url.empty() ? nullptr : v.ws_url.c_str();
        vcfg.api_key = v.api_key.empty() ? nullptr : v.api_key.c_str();
        vcfg.api_secret = v.api_secret.empty() ? nullptr : v.api_secret.c_str();
        vcfg.api_passphrase = v.api_passphrase.empty() ? nullptr : v.api_passphrase.c_str();
        vcfg.ed25519_private_key = v.ed25519_private_key.empty() ? nullptr : v.ed25519_private_key.c_str();
        vcfg.use_fix = v.use_fix ? 1 : 0;
        vcfg.ws_ping_interval_sec = v.ws_ping_interval_sec;
        vcfg.reconnect_delay_ms = 1000;
        vcfg.max_reconnect_attempts = 0;  // infinite
        vcfg.depth_levels = 5;
        vcfg.rate_limit_per_sec = v.rest_rate_per_sec > 0 ? v.rest_rate_per_sec : 10;
        vcfg.rate_limit_burst = v.rest_burst > 0 ? v.rest_burst : 20;
        // Per-venue IO: leave shared_ioc unset so adapter owns its io_context.

        venue_stream_t *stream = create_stream(v.type, &vcfg);
        if (!stream) {
            fprintf(stderr, "⚠️  Unknown adapter type %s for venue %s\n", v.type.c_str(), v.name.c_str());
            continue;
        }

        VenueCtx vctx;
        vctx.id = v.id;
        vctx.name = v.name;
        if (v.start_ccy.empty()) {
            fprintf(stderr, "ERROR: Venue %s missing start_ccy in instruments file\n",
                    v.name.c_str());
            stream->destroy(stream);
            instrument_registry_destroy(ireg);
            return 1;
        }
        vctx.start_ccy = v.start_ccy;
        vctx.stream = stream;
        vctx.fee_config = v.fees;  // Copy per-venue fee config
        if (v.instruments_explicit) {
            vctx.instruments = uniq(v.instruments);
        } else {
            vctx.instruments = uniq_instr;
        }
        if (vctx.instruments.empty()) {
            fprintf(stderr, "ERROR: Venue %s has no instruments to subscribe\n",
                    v.name.c_str());
            stream->destroy(stream);
            instrument_registry_destroy(ireg);
            return 1;
        }

        // Register instruments
        for (const auto &sym : vctx.instruments) {
            char canon[64];
            instrument_canonicalize(sym.c_str(), canon, sizeof(canon));
            instrument_register_pair(ireg, v.id, canon, sym.c_str());
        }

        // Ensure balance cache slot exists for this venue
        balance_cache_register_venue(vctx.id);

        venues.push_back(vctx);
        printf("✓ Created venue stream: %s (id=%d)\n", v.name.c_str(), v.id);
    }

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

    g_use_sync_eval = cfg.sync_eval;
    // Sync eval is preferred for HFT - engine processes ticks in <50ns
    // Async mode adds ~1-5μs overhead from ringbuffer + context switch
    fprintf(stderr, "✓ %s eval (%zu venues)\n", g_use_sync_eval ? "Sync" : "Async", venues.size());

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

    // PR5: Pre-register all venues BEFORE runtime_start() seals them
    for (const auto &v : venues) {
        std::vector<const char *> syms;
        for (const auto &s : v.instruments) syms.push_back(s.c_str());
        if (!runtime_register_venue_with_start(g_ctx, v.id, v.start_ccy.c_str(),
                                               syms.data(), (int)syms.size())) {
            fprintf(stderr, "⚠️  Failed to register venue %d (%s)\n", v.id, v.name.c_str());
        }
    }
    fprintf(stderr, "🧭 Per-venue start_ccy:\n");
    for (const auto &v : venues) {
        fprintf(stderr, "   %s (id=%d): %s\n", v.name.c_str(), v.id, v.start_ccy.c_str());
    }

    if (g_use_sync_eval && runtime_uses_global_engine(g_ctx) && venues.size() > 1) {
        fprintf(stderr,
                "⚠️  sync_eval with global engine + multi-venue is unsafe; forcing async. "
                "Use per-venue start_ccy to enable sync.\n");
        g_use_sync_eval = false;
    }

    engine_t *eng = runtime_engine(g_ctx);
    if (!eng) {
        fprintf(stderr, "engine_start failed\n");
        runtime_destroy(g_ctx);
        for (auto &v : venues) v.stream->destroy(v.stream);
        instrument_registry_destroy(ireg);
        return 1;
    }
    if (g_use_sync_eval) {
        // Sync eval requires engine thread OFF; seal venues only.
        runtime_seal_venues(g_ctx);
    } else {
        if (!runtime_start(g_ctx)) {
            fprintf(stderr, "engine_start failed\n");
            runtime_destroy(g_ctx);
            for (auto &v : venues) v.stream->destroy(v.stream);
            instrument_registry_destroy(ireg);
            return 1;
        }
    }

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
        int step_sec = cfg.staged_run_step_sec > 0 ? cfg.staged_run_step_sec : 20;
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
                uint64_t end_ns = start.ts_ns + static_cast<uint64_t>(step_sec) * 1000000000ULL;
                while (!g_shutdown_requested.load(std::memory_order_relaxed) && now_ns() < end_ns) {
                    std::this_thread::sleep_for(std::chrono::milliseconds(200));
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
    TradingConfig base_cfg = trading_config_default();
    base_cfg.min_edge_bps = cfg.min_edge_bps;
    base_cfg.max_edge_bps = cfg.max_edge_bps;
    base_cfg.max_notional_start = cfg.max_notional_per_leg;
    base_cfg.max_slip_bps = cfg.max_slip_bps;
    base_cfg.max_snap_age_ms = cfg.max_snap_age_ms;
    base_cfg.max_ingest_to_decision_ms = cfg.max_ingest_to_decision_ms;
    base_cfg.max_order_latency_ms = cfg.max_order_latency_ms;
    base_cfg.max_data_gap_ms = cfg.max_data_gap_ms;
    base_cfg.decision_min_interval_ns = cfg.decision_min_interval_ns;
    base_cfg.print_decisions = cfg.print_decisions;
    base_cfg.max_concurrent_orders = cfg.max_concurrent_orders;
    base_cfg.daily_loss_limit = cfg.daily_loss_limit;
    base_cfg.max_consecutive_fails = cfg.max_consecutive_fails;
    base_cfg.max_consecutive_slow = cfg.max_consecutive_slow;
    base_cfg.max_exit_cost_bps = cfg.max_exit_cost_bps;
    base_cfg.depth_factor = cfg.depth_factor;
    base_cfg.order_timeout_ns = cfg.order_timeout_ns;
    base_cfg.max_exit_slip_bps = cfg.max_exit_slip_bps;
    base_cfg.min_order_size_usd = cfg.min_order_size_usd;
    base_cfg.min_balance_buffer = cfg.min_balance_buffer;
    if (readonly) {
        base_cfg.max_notional_start = 0.0;  // Hard-disable trading in readonly mode
    }
    if (!arb_coordinator_init(&coord, g_ctx, ireg, start_ccy, &base_cfg)) {
        fprintf(stderr, "arb_coordinator_init failed\n");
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

    // Add trading bots for each venue and configure per-venue fees
    double max_taker_fee_bps = 0.0;  // Track max fee for pair arb config
    int venues_with_fees = 0;
    fprintf(stderr, "📈 Per-venue fee configuration:\n");
    for (auto &v : venues) {
        if (arb_coordinator_add_bot(&coord, v.name.c_str(), v.id, v.stream,
                                    v.start_ccy.c_str(), NULL)) {
            printf("✅ Added trading bot for venue %s (id=%d)\n", v.name.c_str(), v.id);

            // Determine fee: config override > API fetch > manual fallback
            double fee = 0.0;
            const char* fee_source = "none";

            if (v.fee_config.taker_bps > 0.0) {
                // Use config-specified fee
                fee = v.fee_config.taker_bps;
                fee_source = "config";
            } else if (v.stream->get_taker_fee_bps) {
                // Fetch from API
                fee = v.stream->get_taker_fee_bps(v.stream);
                fee_source = "API";
            } else if (cfg.manual_fee_bps > 0.0) {
                // Use global manual fallback
                fee = cfg.manual_fee_bps;
                fee_source = "manual";
            }

            if (fee > 0.0) {
                runtime_set_fee_bps_for_venue(g_ctx, v.id, fee);
                fprintf(stderr, "   %s (id=%d): %.2f bps (%s)\n", v.name.c_str(), v.id, fee, fee_source);
                venues_with_fees++;
                if (fee > max_taker_fee_bps) max_taker_fee_bps = fee;
            } else {
                fprintf(stderr, "   %s (id=%d): NOT SET ⚠️\n", v.name.c_str(), v.id);
            }
        } else {
            fprintf(stderr, "⚠️  Failed to add trading bot for venue %s\n", v.name.c_str());
        }
    }

    if (venues_with_fees == 0) {
        fprintf(stderr, "⚠️  Engine fees: NO VENUES CONFIGURED - route evaluation disabled\n");
    } else {
        fprintf(stderr, "📈 Engine: %d venues with per-venue fees (max=%.2f bps)\n", venues_with_fees, max_taker_fee_bps);
    }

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
        bool ok = startup_reconcile_venue(v, require_open_orders);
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

    printf("🔵 Event-driven streaming active... (Ctrl+C to stop)\n");

    // NOTE: Order Executor initialization moved to BEFORE io_context starts
    // to avoid OpenSSL contention between CURL and WebSocket SSL operations

    if (g_use_sync_eval) {
        fprintf(stderr, "⚡ SYNC EVAL MODE: ~80ns tick-to-decision + direct order send\n");
    } else {
        fprintf(stderr, "📊 ASYNC EVAL MODE: ~5-25μs tick-to-decision\n");
    }

    // ==========================================================================
    // START METRICS EXPORTER
    // Register custom metrics that read existing atomics (zero hot-path cost)
    // ==========================================================================
    if (g_metrics_exporter && *g_metrics_exporter) {
        // Register counters that read our existing atomics
        g_metrics_exporter->register_counter("quotes_received", "Total quotes received",
            [](void*) -> uint64_t { return g_quotes_received.load(std::memory_order_relaxed); }, nullptr);
        g_metrics_exporter->register_counter("ticks_evaluated", "Total ticks evaluated",
            [](void*) -> uint64_t { return g_sync_eval_count.load(std::memory_order_relaxed); }, nullptr);
        g_metrics_exporter->register_counter("opportunities_found", "Triangle arbitrage opportunities found",
            [](void*) -> uint64_t { return g_opportunities_found.load(std::memory_order_relaxed); }, nullptr);
        g_metrics_exporter->register_counter("opportunities_positive", "Opportunities with positive edge",
            [](void*) -> uint64_t { return g_positive_opportunities.load(std::memory_order_relaxed); }, nullptr);

        // Register gauges for latency stats
        g_metrics_exporter->register_gauge("latency_avg_ns", "Average tick-to-decision latency in nanoseconds",
            [](void*) -> double {
                uint64_t count = g_latency_count.load(std::memory_order_relaxed);
                if (count == 0) return 0.0;
                uint64_t sum = g_latency_sum_ns.load(std::memory_order_relaxed);
                return static_cast<double>(sum) / static_cast<double>(count);
            }, nullptr);
        g_metrics_exporter->register_gauge("latency_min_ns", "Minimum tick-to-decision latency",
            [](void*) -> double {
                uint64_t v = g_latency_min_ns.load(std::memory_order_relaxed);
                return v == UINT64_MAX ? 0.0 : static_cast<double>(v);
            }, nullptr);
        g_metrics_exporter->register_gauge("latency_max_ns", "Maximum tick-to-decision latency",
            [](void*) -> double { return static_cast<double>(g_latency_max_ns.load(std::memory_order_relaxed)); }, nullptr);

        // Start the HTTP server on background thread
        if (g_metrics_exporter->start()) {
            fprintf(stderr, "📊 Metrics exporter: started on port 9090 (/metrics, /health)\n");
        } else {
            fprintf(stderr, "⚠️  Metrics exporter: failed to start\n");
        }
    }

    // Main loop - poll for results and print stats
    uint64_t last_stats_print = now_ns();
    const uint64_t stats_interval_ns = 5000000000ULL;  // 5 seconds

    // Adaptive backoff for CPU efficiency during idle periods
    // Start with pure spin (minimal latency), progressively add sleep when idle
    uint32_t idle_count = 0;
    const uint32_t BACKOFF_THRESHOLD = 64;      // After 64 idle iterations, start sleeping
    const uint32_t BACKOFF_MAX = 1024;          // Cap idle counter to prevent overflow

    // Configure pair arb detection (cross-venue 2-leg arbitrage)
    // IMPORTANT: Never hardcode fees - require dynamic fee from venue or explicit config
    pair_arb_cfg pair_cfg{};
    pair_cfg.min_spread_bps = 5.0;      // 5 bps minimum net spread
    pair_cfg.max_age_ms = 100.0;        // Max 100ms quote age
    pair_cfg.quantity = 1.0;            // 1 unit of base currency
    pair_cfg.max_skew_ms = 200.0;       // Max 200ms timestamp skew between venues

    bool pair_arb_enabled = false;
    if (max_taker_fee_bps > 0.0) {
        pair_cfg.fee_bps = max_taker_fee_bps;
        pair_arb_enabled = true;
        fprintf(stderr, "📊 Pair arb: enabled (fee=%.2f bps from venue)\n", max_taker_fee_bps);
    } else if (cfg.manual_fee_bps > 0.0) {
        pair_cfg.fee_bps = cfg.manual_fee_bps;
        pair_arb_enabled = true;
        fprintf(stderr, "📊 Pair arb: enabled (fee=%.2f bps from config)\n", cfg.manual_fee_bps);
    } else {
        fprintf(stderr, "⚠️  Pair arb: DISABLED - no fees available (refusing to use hardcoded default)\n");
    }

    // Background balance poller (REST) - keeps balance_cache fresh for risk gates
    balance_thread = std::thread([&venues]() {
        std::unordered_map<int, uint64_t> last_fail_ns;
        const uint64_t log_interval_ns = 60000000000ULL;  // 60s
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
                        uint64_t ts = bal.ts_local ? bal.ts_local : now;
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
            std::this_thread::sleep_for(std::chrono::milliseconds(200));
        }
    });
    balance_thread_started = true;

    // Statistics for pair arb
    static std::atomic<uint64_t> g_pair_arb_found{0};

    // Deduplication for pair arb printing (only print changes)
    static std::string last_pair_arb_key;
    static uint64_t last_pair_arb_print_ns = 0;
    const uint64_t pair_arb_print_cooldown_ns = 1000000000ULL;  // 1 second cooldown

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
        size_t events_drained = order_bus::drain_all(64);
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
        // Unlike triangular arb (intra-venue), pair arb can cross venues
        // Only poll if fees are properly configured (never use hardcoded defaults)
        if (pair_arb_enabled) {
            uint64_t t0_pair = now_ns();
            pair_arb_result pair_results[64];
            size_t n_pair = runtime_poll_pair_arb(g_ctx, &pair_cfg, pair_results, 64);
            uint64_t pair_elapsed = now_ns() - t0_pair;
            g_loop_pair_arb_ns.fetch_add(pair_elapsed, std::memory_order_relaxed);

            if (n_pair > 0) {
                had_activity = true;
                g_pair_arb_found.fetch_add(n_pair, std::memory_order_relaxed);

                // Only print best opportunity, and only if changed or cooldown expired
                const auto &best = pair_results[0];  // Sorted by net_spread_bps descending
                char key[128];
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
                // TODO: Execute pair arb trades via arb_coordinator or dedicated executor
            }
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

            // Latency stats
            uint64_t lat_count = g_latency_count.load(std::memory_order_relaxed);
            uint64_t lat_sum = g_latency_sum_ns.load(std::memory_order_relaxed);
            uint64_t lat_min = g_latency_min_ns.load(std::memory_order_relaxed);
            uint64_t lat_max = g_latency_max_ns.load(std::memory_order_relaxed);
            double lat_avg = lat_count > 0 ? (double)lat_sum / lat_count : 0.0;

            uint64_t edge_buckets[EDGE_BUCKETS];
            for (int b = 0; b < EDGE_BUCKETS; ++b) {
                edge_buckets[b] = g_edge_buckets[b].load(std::memory_order_relaxed);
            }

            // Calculate p50/p99 approximations from buckets
            uint64_t buckets[8];
            for (int b = 0; b < 8; ++b) buckets[b] = g_latency_buckets[b].load(std::memory_order_relaxed);
            uint64_t bucket_total = 0;
            for (int b = 0; b < 8; ++b) bucket_total += buckets[b];

            // Find p50 and p99 bucket thresholds
            static const uint64_t bucket_thresh[] = {50, 100, 250, 500, 1000, 5000, 10000, UINT64_MAX};
            uint64_t p50_ns = 0, p99_ns = 0;
            uint64_t cumsum = 0;
            for (int b = 0; b < 8; ++b) {
                cumsum += buckets[b];
                if (p50_ns == 0 && cumsum >= bucket_total / 2) p50_ns = bucket_thresh[b];
                if (p99_ns == 0 && cumsum >= bucket_total * 99 / 100) p99_ns = bucket_thresh[b];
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
                    (unsigned long long)(g_max_route_age_ns / 1000000ULL));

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

            // IO context heartbeat and venue last-quote age for debugging
            uint64_t hb_count = g_ioc_heartbeat.load(std::memory_order_relaxed);
            uint64_t hb_last = g_ioc_last_heartbeat_ns.load(std::memory_order_relaxed);
            // Safe subtraction: avoid underflow when last > now (clock drift, NTP adjustment)
            uint64_t hb_age_ms = (hb_last > 0 && now >= hb_last) ? (now - hb_last) / 1000000ULL : 9999999;

            // Calculate age since last quote per venue (in ms)
            // Safe subtraction: avoid underflow when last > now
            auto quote_age_ms = [now](int venue_id) -> uint64_t {
                uint64_t last = g_last_quote_time[venue_id].load(std::memory_order_relaxed);
                return (last > 0 && now >= last) ? (now - last) / 1000000ULL : 9999999;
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

            fprintf(stderr, "⏱️  Latency: avg=%.0fns p50<=%lluns p99<=%lluns | min=%lluns max=%lluns\n",
                    lat_avg,
                    (unsigned long long)p50_ns,
                    (unsigned long long)p99_ns,
                    (unsigned long long)(lat_min == UINT64_MAX ? 0 : lat_min),
                    (unsigned long long)lat_max);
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
                double avg_loop_us = (double)loop_total / (double)loop_cnt / 1000.0;
                double avg_poll_us = (double)loop_poll / (double)loop_cnt / 1000.0;
                double avg_coord_us = (double)loop_coord / (double)loop_cnt / 1000.0;
                double avg_pair_us = (double)loop_pair / (double)loop_cnt / 1000.0;
                double active_pct = 100.0 * (double)loop_active / (double)loop_cnt;
                fprintf(stderr, "🔄 Main loop: avg=%.1fμs max=%.1fμs | poll=%.1fμs coord=%.1fμs pair=%.1fμs | active=%.1f%%\n",
                        avg_loop_us,
                        (double)loop_max / 1000.0,
                        avg_poll_us,
                        avg_coord_us,
                        avg_pair_us,
                        active_pct);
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

                    double best_edge_bps = (best_edge_x1e8 / 1e8) * BPS_SCALE;
                    double last_pnl = last_pnl_x100 / 100.0;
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

        // Always do at least a CPU hint (yield/pause)
        #if defined(__x86_64__) || defined(_M_X64)
            _mm_pause();
        #elif defined(__aarch64__)
            __asm__ __volatile__("yield" ::: "memory");
        #endif

        // After many idle iterations, add a short sleep to reduce CPU usage
        // This adds ~10μs latency during idle periods (acceptable since no activity)
        if (idle_count >= BACKOFF_THRESHOLD) {
            struct timespec ts = {0, 10000};  // 10μs
            nanosleep(&ts, nullptr);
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

    // Per-venue IO: each adapter owns its io_context and stops it in disconnect()
    fprintf(stderr, "⚡ Stopping venue adapters...\n");

    // Cleanup arb coordinator (frees trading bots and their caches)
    arb_coordinator_destroy(&coord);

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
