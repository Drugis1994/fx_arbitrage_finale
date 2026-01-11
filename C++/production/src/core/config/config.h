#pragma once
#include <string>
#include <vector>
#include <cctype>
#include <cstdint>
#include "utils/units.h"
#include "config/params.h"

// Trading mode determines whether order execution is enabled.
enum class TradingMode {
    READONLY,   // Mainnet feeds only, no trading
    PRODUCTION  // Live trading - requires explicit confirmation
};

// Convert string to TradingMode (defaults to READONLY for safety)
inline TradingMode parse_trading_mode(const std::string& s) {
    std::string lower;
    lower.reserve(s.size());
    for (unsigned char c : s)
        lower.push_back(static_cast<char>(std::tolower(c)));
    if (lower == "production" || lower == "prod" || lower == "live" || lower == "mainnet")
        return TradingMode::PRODUCTION;
    if (lower == "readonly" || lower == "read-only" ||
        lower == "dry-run" || lower == "dryrun" || lower == "dry_run")
        return TradingMode::READONLY;
    return TradingMode::READONLY;  // Default to readonly for safety
}

// Per-venue fee configuration (0 = auto-fetch from API at runtime)
struct VenueFees {
    double taker_bps{0.0};  // Taker fee in basis points (used for arb)
    double maker_bps{0.0};  // Maker fee in basis points (reserved for future)
};

struct VenueConfig
{
    int id;
    std::string name;   // e.g., "binance", "kraken", "coinbase"
    std::string type;   // adapter type, e.g., "binance_native"
    std::string rest_url;
    std::string ws_url;
    std::string api_key;
    std::string api_secret;
    std::string api_passphrase;
    std::string ed25519_private_key;  // For Binance Ed25519 signing (faster than HMAC)
    bool use_fix{false};              // Use FIX API for order execution (Binance only, requires Ed25519)
    bool single_ws{false};            // Use a single WS connection for market+user (Coinbase)
    bool ws_compression{false};       // permessage-deflate (default off for HFT)
    std::string instruments_file; // per-venue availability list (authoritative)
    std::vector<std::string> instruments; // canonical list from file or inline
    bool instruments_explicit{false};
    std::string start_ccy;  // Starting currency for triangular arb (from #!start_ccy: in file)
    long snapshot_interval_ms{0};
    int ws_ping_interval_sec{params::network::DEFAULT_PING_SEC};
    int time_sync_interval_ms{params::timing::TIME_SYNC_INTERVAL_MS};
    bool log_time_drift{false};
    bool use_depth{false};
    int order_expire_ms{0};
    long stale_timeout_ms{params::timing::STALE_TIMEOUT_MS}; // consider feed stale after this
    // Risk overrides per venue (0 means inherit global or no limit)
    double max_notional_per_leg{0.0};
    int max_concurrent_orders{0};
    double max_slip_bps{0.0};
    int rest_rate_per_sec{0};
    int rest_burst{0};
    int ingress_rate_per_sec{params::buffers::INGRESS_RATE_DEFAULT};
    int ingress_burst{params::buffers::INGRESS_BURST_DEFAULT};
    bool http_verify_tls{true};
    bool http_verify_tls_set{false};
    bool http_verbose{false};
    bool http_verbose_set{false};
    VenueFees fees;  // Per-venue fee config (0 = auto-fetch)
};

// =============================================================================
// PRODUCTION INFRASTRUCTURE CONFIG
// =============================================================================

// Persistence configuration for WAL and checkpoints
struct PersistenceConfig {
    std::string wal_dir{"./data/wal"};
    std::string checkpoint_dir{"./data/checkpoints"};
    uint64_t checkpoint_interval_ns{params::health::STATE_CHECKPOINT_INTERVAL_NS};  // 60 seconds
    size_t max_wal_entries{params::health::STATE_MAX_WAL_ENTRIES};                  // 1M entries per WAL file
    size_t ring_capacity{params::health::STATE_RING_CAPACITY};                       // SPSC ring size
    bool sync_on_write{false};                        // fsync each write (slower but safer)
    bool enabled{true};                               // Enable persistence
};

// Monitoring/metrics configuration
struct MonitoringConfig {
    std::string bind_address{"0.0.0.0"};
    uint16_t metrics_port{params::apps::METRICS_PORT};
    size_t max_connections{params::health::MAX_METRICS_CONNECTIONS};
    std::string metrics_prefix{"arb"};
    bool enabled{true};                               // Enable metrics server
};

// Recovery configuration for startup reconciliation
struct RecoveryConfig {
    bool enabled{true};                               // Enable recovery on startup
    bool auto_cancel_orphans{false};                  // Cancel orphan orders automatically
    bool auto_resume_triangles{false};                // Resume incomplete triangles
    bool dry_run{false};                              // Log only, don't take action
    uint64_t max_orphan_age_ns{0};                    // Max age for orphans (0=all)
    uint64_t rest_timeout_ms{params::network::HTTP_REQUEST_TIMEOUT_MS};  // REST API timeout
};

// Health check configuration
struct HealthCheckConfig {
    size_t min_venues_connected{params::health::MIN_VENUES_CONNECTED};  // Min venues for healthy status
    uint64_t quote_stale_threshold_ns{params::timing::QUOTE_STALE_NS}; // 5 seconds
    uint64_t max_circuit_breaker_trips{params::health::MAX_CIRCUIT_TRIPS};  // Max trips before unhealthy
    size_t max_memory_bytes{0};                       // 0 = don't check
};

// Pair arb detection configuration (cross-venue 2-leg)
struct PairArbDetectionConfig {
    double min_spread_bps{params::risk::MIN_SPREAD_BPS};  // Minimum net spread to trigger
    double max_age_ms{params::timing::MAX_QUOTE_AGE_MS}; // Max quote age
    double max_skew_ms{params::timing::MAX_SKEW_MS};      // Max timestamp skew between venues
    double min_fill_ratio{params::risk::MIN_FILL_RATIO};  // Minimum fill ratio after depth sim
    bool check_balance{true};             // Check balance constraints
    double balance_buffer{params::risk::PAIR_DEPTH_BALANCE_BUFFER};  // Balance safety buffer (2%)
    bool use_expected_pnl{true};          // Use expected PnL for priority scoring
};

// Pair arb executor configuration (HFT 2-leg executor)
struct PairArbExecutorConfig {
    int sender_core{-1};                  // CPU core for sender thread (-1 = no pinning)
    int reconciler_core{-1};              // CPU core for reconciler (-1 = no pinning)
    uint64_t leg_timeout_ns{params::timing::LEG_ORDER_TIMEOUT_NS}; // 500ms per-leg timeout
    uint64_t total_timeout_ns{params::timing::BURST_TOTAL_TIMEOUT_NS}; // 2s total order timeout
    double max_imbalance_ratio{params::risk::PAIR_ARB_MAX_IMBALANCE_RATIO}; // Max imbalance before unwind
    bool use_market_exit{true};           // Use MARKET orders for exit/unwind
    bool log_all_orders{false};           // Log every order (verbose)
    int queue_size{params::buffers::BURST_REQUEST_QUEUE_SIZE};  // SPSC queue size
    int max_active{params::buffers::BURST_MAX_ACTIVE_LIMIT};    // Max concurrent executions
};

struct AppConfig
{
    // Trading mode: READONLY (default, safe) or PRODUCTION (requires confirmation)
    TradingMode mode{TradingMode::READONLY};
    bool confirm_production{false};

    // Production infrastructure
    PersistenceConfig persistence;
    MonitoringConfig monitoring;
    RecoveryConfig recovery;
    HealthCheckConfig health_check;

    // HFT Executor configuration
    PairArbDetectionConfig pair_arb_detection;
    PairArbExecutorConfig pair_arb_executor;

    std::vector<std::string> instruments; // union of per-venue lists (global instruments[] ignored)
    std::string start_ccy{"USD"};
    double min_edge_bps{params::risk::MIN_EDGE_BPS_UNSET};
    double max_edge_bps{params::risk::MAX_EDGE_BPS_UNSET};
    double max_notional_per_leg{params::risk::MAX_NOTIONAL_USD};
    int max_concurrent_orders{params::risk::MAX_CONCURRENT_ORDERS};
    double max_slip_bps{params::risk::MAX_SLIP_BPS_UNSET};
    double max_snap_age_ms{0.0};
    double max_route_age_ms{0.0};
    double max_ingest_to_decision_ms{0.0};
    double max_order_latency_ms{0.0};
    double max_data_gap_ms{0.0};
    uint64_t decision_min_interval_ns{NS_PER_MS};
    bool print_decisions{true};
    bool print_leg_details{params::apps::TRI_PRINT_LEG_DETAILS};
    double daily_loss_limit{params::risk::DAILY_LOSS_LIMIT_USD};
    int max_consecutive_fails{params::risk::MAX_CONSECUTIVE_FAILS};
    int max_consecutive_slow{params::risk::MAX_CONSECUTIVE_SLOW};
    double max_exit_cost_bps{params::risk::MAX_EXIT_COST_BPS};
    double depth_factor{params::risk::DEPTH_FACTOR};
    uint64_t order_timeout_ns{params::timing::ORDER_TIMEOUT_NS};
    double max_exit_slip_bps{params::risk::MAX_EXIT_SLIP_BPS};
    double min_order_size_usd{params::risk::MIN_ORDER_SIZE_USD};
    double min_balance_buffer{params::risk::PAIR_BALANCE_BUFFER};
    int ws_ping_interval_sec{params::network::DEFAULT_PING_SEC};
    int time_sync_interval_ms{params::timing::TIME_SYNC_INTERVAL_MS};
    bool log_time_drift{false};
    long stale_timeout_ms{params::timing::STALE_TIMEOUT_MS};
    int rest_rate_per_sec{0};
    int rest_burst{0};
    int ingress_rate_per_sec{params::buffers::INGRESS_RATE_DEFAULT};
    int ingress_burst{params::buffers::INGRESS_BURST_DEFAULT};
    bool http_verify_tls{true};
    bool http_verbose{false};
    bool sync_eval{true};
    bool sync_eval_set{false};
    bool staged_run{false};
    int staged_run_step_sec{params::timing::DEFAULT_STAGED_RUN_STEP_SEC};
    int staged_run_max_venues{0};
    std::vector<VenueConfig> venues;
};

// Loads config from JSON file (path_opt or CONFIG_PATH env).
// Secrets are expected via env (e.g., BINANCE_API_KEY/SECRET, etc.). Returns 0 on success.
int load_config(AppConfig &out, const char *path_opt);

// Loads .env into the process environment (used by tests/tools).
// Returns true if .env was found and loaded.
bool load_dotenv_env();
