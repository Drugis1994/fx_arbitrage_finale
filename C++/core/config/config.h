#pragma once
#include <string>
#include <vector>
#include <cctype>
#include <cstdint>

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
    if (lower == "readonly" || lower == "read-only")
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
    std::string instruments_file; // per-venue availability list (authoritative)
    std::vector<std::string> instruments; // canonical list from file or inline
    bool instruments_explicit{false};
    std::string start_ccy;  // Starting currency for triangular arb (from #!start_ccy: in file)
    long snapshot_interval_ms{0};
    int ws_ping_interval_sec{30};
    int time_sync_interval_ms{3000}; // how often to sync server time
    bool log_time_drift{false};
    bool use_depth{false};
    long stale_timeout_ms{5000}; // consider feed stale after this
    // Risk overrides per venue (0 means inherit global or no limit)
    double max_notional_per_leg{0.0};
    int max_concurrent_orders{0};
    double max_slip_bps{0.0};
    int rest_rate_per_sec{20};
    int rest_burst{40};
    int ingress_rate_per_sec{500};
    int ingress_burst{200};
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
    uint64_t checkpoint_interval_ns{60000000000ULL};  // 60 seconds
    size_t max_wal_entries{1000000};                  // 1M entries per WAL file
    size_t ring_capacity{4096};                       // SPSC ring size
    bool sync_on_write{false};                        // fsync each write (slower but safer)
    bool enabled{true};                               // Enable persistence
};

// Monitoring/metrics configuration
struct MonitoringConfig {
    std::string bind_address{"0.0.0.0"};
    uint16_t metrics_port{9090};
    size_t max_connections{8};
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
    uint64_t rest_timeout_ms{5000};                   // REST API timeout
};

// Health check configuration
struct HealthCheckConfig {
    size_t min_venues_connected{1};                   // Min venues for healthy status
    uint64_t quote_stale_threshold_ns{5000000000ULL}; // 5 seconds
    uint64_t max_circuit_breaker_trips{10};           // Max trips before unhealthy
    size_t max_memory_bytes{0};                       // 0 = don't check
};

// Pair arb detection configuration (cross-venue 2-leg)
struct PairArbDetectionConfig {
    double min_spread_bps{5.0};           // Minimum net spread to trigger
    double max_age_ms{100.0};             // Max quote age
    double max_skew_ms{200.0};            // Max timestamp skew between venues
    double min_fill_ratio{0.5};           // Minimum fill ratio after depth sim
    bool check_balance{true};             // Check balance constraints
    double balance_buffer{0.02};          // Balance safety buffer (2%)
    bool use_expected_pnl{true};          // Use expected PnL for priority scoring
};

// Pair arb executor configuration (HFT 2-leg executor)
struct PairArbExecutorConfig {
    int sender_core{-1};                  // CPU core for sender thread (-1 = no pinning)
    int reconciler_core{-1};              // CPU core for reconciler (-1 = no pinning)
    uint64_t leg_timeout_ns{500000000ULL}; // 500ms per-leg timeout
    uint64_t total_timeout_ns{2000000000ULL}; // 2s total order timeout
    double max_imbalance_ratio{0.3};      // Max imbalance before unwind
    bool use_market_exit{true};           // Use MARKET orders for exit/unwind
    bool log_all_orders{false};           // Log every order (verbose)
    int queue_size{64};                   // SPSC queue size
    int max_active{16};                   // Max concurrent executions
};

// Triangle burst executor configuration (HFT 3-leg executor)
struct BurstExecutorConfig {
    int sender_core{-1};                  // CPU core for sender thread
    int reconciler_core{-1};              // CPU core for reconciler
    uint64_t leg_timeout_ns{300000000ULL}; // 300ms per-leg timeout
    uint64_t burst_timeout_ns{1000000000ULL}; // 1s total burst timeout
    uint64_t unwind_timeout_ns{500000000ULL}; // 500ms unwind timeout
    double min_fill_ratio{0.8};           // Minimum fill ratio to continue
    double max_imbalance_ratio{0.2};      // Max imbalance before exit
    double max_exit_slippage_bps{50.0};   // Max slippage on exit orders
    bool use_market_exit{true};           // Use MARKET orders for exit
    bool enable_partial_unwind{true};     // Enable partial position unwind
    bool log_all_bursts{false};           // Log every burst (verbose)
    int queue_size{64};                   // SPSC queue size
    int max_active{8};                    // Max concurrent bursts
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
    BurstExecutorConfig burst_executor;

    std::vector<std::string> instruments; // union of per-venue lists (global instruments[] ignored)
    std::string start_ccy{"USD"};
    double min_edge_bps{-9999.0};
    double max_edge_bps{0.0};
    double max_notional_per_leg{5000.0};
    int max_concurrent_orders{5};
    double max_slip_bps{9999.0};
    double max_snap_age_ms{0.0};
    double max_route_age_ms{0.0};
    double max_ingest_to_decision_ms{0.0};
    double max_order_latency_ms{0.0};
    double max_data_gap_ms{0.0};
    uint64_t decision_min_interval_ns{1000000ULL};
    bool print_decisions{true};
    double daily_loss_limit{-500.0};
    int max_consecutive_fails{3};
    int max_consecutive_slow{3};
    double max_exit_cost_bps{50.0};
    double depth_factor{0.7};
    uint64_t order_timeout_ns{5000000000ULL};
    double max_exit_slip_bps{100.0};
    double min_order_size_usd{10.0};
    double min_balance_buffer{0.01};
    int ws_ping_interval_sec{30};
    int time_sync_interval_ms{3000};
    bool log_time_drift{false};
    long stale_timeout_ms{5000};
    int rest_rate_per_sec{20};
    int rest_burst{40};
    int ingress_rate_per_sec{500};
    int ingress_burst{200};
    bool http_verify_tls{true};
    bool http_verbose{false};
    double manual_fee_bps{0.0}; // manual fee override when no API credentials (training mode)
    bool sync_eval{true};
    bool sync_eval_set{false};
    bool staged_run{false};
    int staged_run_step_sec{20};
    int staged_run_max_venues{0};
    std::vector<VenueConfig> venues;
};

// Loads config from JSON file (path_opt or CONFIG_PATH env).
// Secrets are expected via env (e.g., BINANCE_API_KEY/SECRET, etc.). Returns 0 on success.
int load_config(AppConfig &out, const char *path_opt);

// Loads .env into the process environment (used by tests/tools).
// Returns true if .env was found and loaded.
bool load_dotenv_env();
