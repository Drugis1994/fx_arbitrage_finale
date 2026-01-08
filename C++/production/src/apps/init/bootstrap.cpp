// bootstrap.cpp - Application bootstrap and initialization
// Split from Run.cpp for modularity

#include "bootstrap.h"
#include "venue_init.h"
#include "../types.h"
#include "runtime/runtime.h"
#include "utils/units.h"
#include "balance_cache.h"
#include "inventory_ledger.h"
#include "health/health_check.h"
#include "health/metrics.h"
#include "trade_log.h"
#include "order_journal.h"
#include "instrument_registry.h"
#include "arb_coordinator.h"
#include "trading_bot.h"
#include "binance_adapter.h"
#include "kraken_adapter.h"
#include "coinbase_adapter.h"
#include "okx_adapter.h"
#include "pair_arb/pair_eval.h"
#include "utils/ticks.h"
#include "../loop/statistics.h"
#include "../events/hft_eval.h"
#include "config/params.h"
#include "apps/events/venue_id_mapper.h"
#include "utils/logger.h"
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cctype>
#include <atomic>

using namespace venue_init;
using namespace stats;
using namespace hft_eval;

namespace bootstrap {

// =============================================================================
// Trade Logging Setup
// =============================================================================

void init_trade_logging() {
    const char *trade_log_env = getenv("TRADE_LOG_CSV");
    if (!trade_log_env || !*trade_log_env ||
        strcmp(trade_log_env, "off") == 0 || strcmp(trade_log_env, "0") == 0) {
        fprintf(stderr, "🧾 Trade log: disabled\n");
    } else {
        trade_log_init(trade_log_env);
        fprintf(stderr, "🧾 Trade log: %s\n", trade_log_env);
    }

    const char *order_journal_env = getenv("ORDER_JOURNAL_CSV");
    if (!order_journal_env || !*order_journal_env ||
        strcmp(order_journal_env, "off") == 0 || strcmp(order_journal_env, "0") == 0) {
        fprintf(stderr, "📘 Order journal: disabled\n");
    } else {
        order_journal_init(order_journal_env);
        fprintf(stderr, "📘 Order journal: %s\n", order_journal_env);
    }
}

// =============================================================================
// Balance Infrastructure
// =============================================================================

bool init_balance_infrastructure(const AppConfig& cfg) {
    balance_cache_config_t balance_cfg = {
        .min_fetch_interval_ns = params::timing::BALANCE_MIN_FETCH_NS,
        .rate_limit_backoff_ns = params::timing::BALANCE_RATE_LIMIT_NS,
        .stale_threshold_ns = params::timing::BALANCE_STALE_THRESHOLD_NS,
        .min_balance_buffer = cfg.min_balance_buffer > 0 ? cfg.min_balance_buffer : params::risk::BALANCE_BUFFER_DEFAULT,
        .auto_fetch_on_miss = params::risk::BALANCE_AUTO_FETCH_ON_MISS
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
    double ledger_secs = params::timing::LEDGER_PERSIST_SECS;
    const char *ledger_secs_env = getenv("INVENTORY_LEDGER_PERSIST_SECS");
    if (ledger_secs_env && *ledger_secs_env) {
        double parsed = strtod(ledger_secs_env, nullptr);
        if (parsed >= 0.0)
            ledger_secs = parsed;
    }
    uint64_t ledger_interval_ns = (ledger_persist_enabled && ledger_secs > 0.0)
                                  ? (uint64_t)(ledger_secs * params::timing::NS_PER_SEC)
                                  : 0;
    uint64_t ledger_interval_cycles = ledger_interval_ns > 0
                                      ? ticks_ns_to_cycles(ledger_interval_ns)
                                      : 0;
    inventory_ledger_config_t inv_cfg = {
        .max_abs_diff = params::risk::MAX_ABS_DIFF,
        .max_rel_diff = params::risk::MAX_REL_DIFF,
        .persist_path = ledger_path,
        .persist_interval_cycles = ledger_interval_cycles
    };
    inventory_ledger_init(&inv_cfg);

    fprintf(stderr, "✓ Balance cache: initialized (buffer=%.1f%%)\n",
            balance_cfg.min_balance_buffer * params::tuning::PERCENTAGE_SCALE);
    if (ledger_persist_enabled) {
        fprintf(stderr, "📒 Inventory ledger: %s (persist %.1fs)\n",
                ledger_path ? ledger_path : "(auto)", ledger_secs);
    } else {
        fprintf(stderr, "📒 Inventory ledger: persistence disabled\n");
    }
    return true;
}

// =============================================================================
// Health & Metrics
// =============================================================================

void init_health_metrics(const AppConfig& cfg) {
    metrics_init();  // Initialize global metric singletons

    // Configure health checker for our venue count
    health_checker_config_t health_cfg = health_checker_config_default();
    health_cfg.n_venues = cfg.venues.size();
    health_cfg.min_venues_connected = params::health::MIN_VENUES_CONNECTED;
    health_cfg.quote_stale_threshold_ns = params::timing::QUOTE_STALE_NS;
    static std::vector<const char*> venue_names;
    venue_names.clear();
    venue_names.reserve(cfg.venues.size());
    for (const auto& v : cfg.venues) {
        venue_names.push_back(v.name.c_str());
    }
    health_cfg.venue_names = venue_names.empty() ? nullptr : venue_names.data();
    g_health_checker = new health::HealthChecker(&health_cfg);

    // Configure metrics exporter for Prometheus scraping
    metrics_exporter_config_t exporter_cfg = metrics_exporter_config_default();
    exporter_cfg.port = params::apps::METRICS_PORT;
    exporter_cfg.metrics_prefix = "arb";
    g_metrics_exporter = new health::MetricsExporter(&exporter_cfg);

    if (*g_health_checker && *g_metrics_exporter) {
        // Register health checks with exporter
        g_health_checker->register_all(g_metrics_exporter->handle());
        fprintf(stderr, "✓ Health & Metrics: initialized (port %d)\n", params::apps::METRICS_PORT);
    } else {
        fprintf(stderr, "⚠️  Health & Metrics: initialization failed\n");
    }
}

namespace {
    struct IngestDecisionVenueGaugeCtx {
        int venue_id;
        uint8_t kind;
    };

    constexpr uint8_t kIngestVenueAvg = 0;
    constexpr uint8_t kIngestVenueMin = 1;
    constexpr uint8_t kIngestVenueMax = 2;

    std::string sanitize_metric_suffix(const std::string& name) {
        std::string out;
        out.reserve(name.size());
        for (unsigned char ch : name) {
            if (std::isalnum(ch)) {
                out.push_back(static_cast<char>(std::tolower(ch)));
            } else {
                out.push_back('_');
            }
        }
        if (out.empty()) {
            out = "venue";
        }
        return out;
    }

    double ingest_to_decision_venue_gauge(void* ctx) {
        auto* gctx = static_cast<const IngestDecisionVenueGaugeCtx*>(ctx);
        if (!gctx) return 0.0;
        int v = gctx->venue_id;
        if (v < 0 || v >= MAX_VENUE_STATS) return 0.0;
        switch (gctx->kind) {
            case kIngestVenueAvg: {
                uint64_t count = g_ingest_to_decision_count_by_venue[v].load(std::memory_order_relaxed);
                if (count == 0) return 0.0;
                uint64_t sum_cycles = g_ingest_to_decision_sum_cycles_by_venue[v].load(std::memory_order_relaxed);
                return static_cast<double>(ticks_cycles_to_ns(sum_cycles / count));
            }
            case kIngestVenueMin: {
                uint64_t v_min = g_ingest_to_decision_min_cycles_by_venue[v].load(std::memory_order_relaxed);
                return v_min == 0 ? 0.0 : static_cast<double>(ticks_cycles_to_ns(v_min));
            }
            case kIngestVenueMax: {
                uint64_t v_max = g_ingest_to_decision_max_cycles_by_venue[v].load(std::memory_order_relaxed);
                return v_max == 0 ? 0.0 : static_cast<double>(ticks_cycles_to_ns(v_max));
            }
            default:
                return 0.0;
        }
    }
}  // namespace

void register_standard_metrics(const std::vector<VenueCtx>& venues) {
    if (!g_metrics_exporter || !*g_metrics_exporter) return;

    // Register counters that read our existing atomics
    g_metrics_exporter->register_counter("quotes_received", "Total quotes received",
        [](void*) -> uint64_t { return g_quotes_received.load(std::memory_order_relaxed); }, nullptr);
    g_metrics_exporter->register_counter("ticks_evaluated", "Total ticks evaluated",
        [](void*) -> uint64_t { return g_sync_eval_count.load(std::memory_order_relaxed); }, nullptr);
    g_metrics_exporter->register_counter("opportunities_found", "Triangle arbitrage opportunities found",
        [](void*) -> uint64_t { return g_opportunities_found.load(std::memory_order_relaxed); }, nullptr);
    g_metrics_exporter->register_counter("opportunities_positive", "Opportunities with positive edge",
        [](void*) -> uint64_t { return g_positive_opportunities.load(std::memory_order_relaxed); }, nullptr);

    g_metrics_exporter->register_counter("pair_arb_signals_queued", "Pair arb signals queued",
        [](void*) -> uint64_t {
            auto* cache = get_pair_arb_cache();
            return cache ? pair_arb_cache_signals_queued(cache) : 0;
        }, nullptr);
    g_metrics_exporter->register_counter("pair_arb_signals_dropped", "Pair arb signals dropped",
        [](void*) -> uint64_t {
            auto* cache = get_pair_arb_cache();
            return cache ? pair_arb_cache_signals_dropped(cache) : 0;
        }, nullptr);

    // Register gauges for latency stats
    g_metrics_exporter->register_gauge("latency_avg_ns", "Average tick-to-decision latency in nanoseconds",
        [](void*) -> double {
            uint64_t count = g_latency_count.load(std::memory_order_relaxed);
            if (count == 0) return 0.0;
            uint64_t sum_cycles = g_latency_sum_cycles.load(std::memory_order_relaxed);
            uint64_t avg_cycles = sum_cycles / count;
            return static_cast<double>(ticks_cycles_to_ns(avg_cycles));
        }, nullptr);
    g_metrics_exporter->register_gauge("latency_min_ns", "Minimum tick-to-decision latency",
        [](void*) -> double {
            uint64_t v = g_latency_min_cycles.load(std::memory_order_relaxed);
            return v == UINT64_MAX ? 0.0 : static_cast<double>(ticks_cycles_to_ns(v));
        }, nullptr);
    g_metrics_exporter->register_gauge("latency_max_ns", "Maximum tick-to-decision latency",
        [](void*) -> double {
            return static_cast<double>(ticks_cycles_to_ns(g_latency_max_cycles.load(std::memory_order_relaxed)));
        }, nullptr);

    g_metrics_exporter->register_gauge("ingest_to_decision_avg_ns", "Average ingest-to-decision latency in nanoseconds",
        [](void*) -> double {
            uint64_t count = g_ingest_to_decision_count.load(std::memory_order_relaxed);
            if (count == 0) return 0.0;
            uint64_t sum_cycles = g_ingest_to_decision_sum_cycles.load(std::memory_order_relaxed);
            uint64_t avg_cycles = sum_cycles / count;
            return static_cast<double>(ticks_cycles_to_ns(avg_cycles));
        }, nullptr);
    g_metrics_exporter->register_gauge("ingest_to_decision_min_ns", "Minimum ingest-to-decision latency",
        [](void*) -> double {
            uint64_t v = g_ingest_to_decision_min_cycles.load(std::memory_order_relaxed);
            return v == UINT64_MAX ? 0.0 : static_cast<double>(ticks_cycles_to_ns(v));
        }, nullptr);
    g_metrics_exporter->register_gauge("ingest_to_decision_max_ns", "Maximum ingest-to-decision latency",
        [](void*) -> double {
            return static_cast<double>(ticks_cycles_to_ns(g_ingest_to_decision_max_cycles.load(std::memory_order_relaxed)));
        }, nullptr);

    static std::vector<IngestDecisionVenueGaugeCtx> ingest_ctxs;
    static std::vector<std::string> ingest_metric_names;
    ingest_ctxs.clear();
    ingest_metric_names.clear();
    ingest_ctxs.reserve(venues.size() * 3);
    ingest_metric_names.reserve(venues.size() * 3);

    for (const auto& v : venues) {
        std::string suffix = sanitize_metric_suffix(v.name);
        suffix += "_id" + std::to_string(v.id);

        ingest_ctxs.push_back({v.id, kIngestVenueAvg});
        ingest_metric_names.push_back("ingest_to_decision_avg_ns_" + suffix);
        g_metrics_exporter->register_gauge(
            ingest_metric_names.back().c_str(),
            "Average ingest-to-decision latency per venue (ns)",
            ingest_to_decision_venue_gauge,
            &ingest_ctxs.back());

        ingest_ctxs.push_back({v.id, kIngestVenueMin});
        ingest_metric_names.push_back("ingest_to_decision_min_ns_" + suffix);
        g_metrics_exporter->register_gauge(
            ingest_metric_names.back().c_str(),
            "Minimum ingest-to-decision latency per venue (ns)",
            ingest_to_decision_venue_gauge,
            &ingest_ctxs.back());

        ingest_ctxs.push_back({v.id, kIngestVenueMax});
        ingest_metric_names.push_back("ingest_to_decision_max_ns_" + suffix);
        g_metrics_exporter->register_gauge(
            ingest_metric_names.back().c_str(),
            "Maximum ingest-to-decision latency per venue (ns)",
            ingest_to_decision_venue_gauge,
            &ingest_ctxs.back());
    }
}

bool start_metrics_server() {
    if (!g_metrics_exporter || !*g_metrics_exporter) return false;
    if (g_metrics_exporter->start()) {
        fprintf(stderr, "📊 Metrics exporter: started on port %d (/metrics, /health)\n", params::apps::METRICS_PORT);
        return true;
    }
    fprintf(stderr, "⚠️  Metrics exporter: failed to start\n");
    return false;
}

// =============================================================================
// Venue Creation
// =============================================================================

std::vector<VenueCtx> create_venues(
    const AppConfig& cfg,
    instrument_registry* ireg,
    const std::vector<std::string>& uniq_instr)
{
    std::vector<VenueCtx> venues;
    order_handler::VenueIdMapper::instance().reset();

    for (const auto &v : cfg.venues) {
        if (!order_handler::VenueIdMapper::instance().register_venue(v.name, v.id)) {
            fprintf(stderr, "⚠️  Venue ID mapping failed for %s (id=%d)\n",
                    v.name.c_str(), v.id);
        }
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
        vcfg.reconnect_delay_ms = params::apps::RECONNECT_DELAY_MS;
        vcfg.max_reconnect_attempts = params::apps::RECONNECT_MAX_ATTEMPTS;
        vcfg.depth_levels = params::buffers::DEPTH_LEVELS;
        vcfg.rate_limit_per_sec = v.rest_rate_per_sec;
        vcfg.rate_limit_burst = v.rest_burst;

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
            continue;
        }
        vctx.start_ccy = v.start_ccy;
        vctx.stream = stream;
        vctx.fee_config = v.fees;
        if (v.instruments_explicit) {
            vctx.instruments = uniq(v.instruments);
        } else {
            vctx.instruments = uniq_instr;
        }
        if (vctx.instruments.empty()) {
            fprintf(stderr, "ERROR: Venue %s has no instruments to subscribe\n",
                    v.name.c_str());
            stream->destroy(stream);
            continue;
        }

        // Register instruments
        for (const auto &sym : vctx.instruments) {
            char canon[params::buffers::CANONICAL_BUFFER_SIZE];
            instrument_canonicalize(sym.c_str(), canon, sizeof(canon));
            instrument_register_pair(ireg, v.id, canon, sym.c_str());
        }

        // Ensure balance cache slot exists for this venue
        balance_cache_register_venue(vctx.id);

        venues.push_back(vctx);
        printf("✓ Created venue stream: %s (id=%d)\n", v.name.c_str(), v.id);
    }

    return venues;
}

bool register_venues_with_runtime(
    const std::vector<VenueCtx>& venues,
    runtime_ctx* ctx)
{
    bool all_ok = true;
    for (const auto &v : venues) {
        std::vector<const char *> syms;
        for (const auto &s : v.instruments) syms.push_back(s.c_str());
        if (!runtime_register_venue_with_start(ctx, v.id, v.start_ccy.c_str(),
                                               syms.data(), (int)syms.size())) {
            fprintf(stderr, "⚠️  Failed to register venue %d (%s)\n", v.id, v.name.c_str());
            all_ok = false;
        }
    }
    fprintf(stderr, "🧭 Per-venue start_ccy:\n");
    for (const auto &v : venues) {
        fprintf(stderr, "   %s (id=%d): %s\n", v.name.c_str(), v.id, v.start_ccy.c_str());
    }
    return all_ok;
}

// =============================================================================
// Arb Coordinator Setup
// =============================================================================

double configure_arb_coordinator(
    ArbCoordinator* coord,
    const AppConfig& cfg,
    std::vector<VenueCtx>& venues,
    runtime_ctx* ctx,
    instrument_registry* ireg,
    const char* start_ccy,
    bool readonly)
{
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
    base_cfg.print_leg_details = cfg.print_leg_details;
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
    if (!arb_coordinator_init(coord, ctx, ireg, start_ccy, &base_cfg)) {
        fprintf(stderr, "arb_coordinator_init failed\n");
        return -1.0;
    }

    // Add trading bots for each venue and configure per-venue fees
    double max_taker_fee_bps = 0.0;
    int venues_with_fees = 0;
    fprintf(stderr, "📈 Per-venue fee configuration:\n");
    for (auto &v : venues) {
        if (arb_coordinator_add_bot(coord, v.name.c_str(), v.id, v.stream,
                                    v.start_ccy.c_str(), NULL)) {
            printf("✅ Added trading bot for venue %s (id=%d)\n", v.name.c_str(), v.id);

            // Determine fee: config override > API fetch > manual fallback
            double fee = 0.0;
            const char* fee_source = "none";

            if (v.fee_config.taker_bps > 0.0) {
                fee = v.fee_config.taker_bps;
                fee_source = "config";
            } else if (v.stream->get_taker_fee_bps) {
                fee = v.stream->get_taker_fee_bps(v.stream);
                fee_source = "API";
            }
            // No manual fallback - fees MUST come from config or API

            if (fee > 0.0) {
                runtime_set_fee_bps_for_venue(ctx, v.id, fee);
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

    return max_taker_fee_bps;
}

// =============================================================================
// Trading Mode Banner
// =============================================================================

bool validate_trading_mode(const AppConfig& cfg) {
    bool readonly = (cfg.mode == TradingMode::READONLY);
    if (readonly) {
        fprintf(stderr, "\n");
        fprintf(stderr, "╔═══════════════════════════════════════════════════════════════╗\n");
        fprintf(stderr, "║              READONLY MODE ACTIVE                             ║\n");
        fprintf(stderr, "║  Mainnet feeds only; order execution is disabled.            ║\n");
        fprintf(stderr, "║  No live trading will be attempted.                          ║\n");
        fprintf(stderr, "╚═══════════════════════════════════════════════════════════════╝\n");
        fprintf(stderr, "\n");
        return true;
    }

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
        return false;
    }
    fprintf(stderr, "confirm_production acknowledged - proceeding with LIVE TRADING\n\n");
    return true;
}

}  // namespace bootstrap
