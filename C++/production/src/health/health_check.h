#pragma once
/**
 * health_check.h - Pre-built Health Check Components
 *
 * Purpose: Provide ready-to-use health checks for common system components.
 * These integrate with metrics_exporter for /health endpoint reporting.
 *
 * Built-in Checks:
 *   - Venue connectivity (per-venue and aggregate)
 *   - Data freshness (quote staleness detection)
 *   - Circuit breaker status
 *   - State store (WAL) health
 *   - Memory usage
 *
 * Usage:
 *   // Create health checker
 *   health_checker_t* checker = health_checker_create();
 *
 *   // Register with exporter
 *   health_checker_register_all(checker, exporter);
 *
 *   // In venue callbacks, update connectivity
 *   health_checker_set_venue_connected(checker, venue_id, true);
 *
 *   // In quote callbacks, record quote time
 *   health_checker_record_quote(checker, venue_id);
 */

#include "metrics_exporter.h"
#include <stdint.h>
#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// CONSTANTS
// NOTE: Must match params::health:: values (C API cannot use constexpr)
// =============================================================================

#define HEALTH_MAX_VENUES params::health::MAX_VENUES

// Default thresholds (NOTE: Must match params:: values)
#define HEALTH_DEFAULT_QUOTE_STALE_NS     params::timing::QUOTE_STALE_NS
#define HEALTH_DEFAULT_VENUE_MIN_CONNECTED params::health::MIN_VENUES_CONNECTED
#define HEALTH_DEFAULT_N_VENUES           params::health::DEFAULT_N_VENUES
#define HEALTH_DEFAULT_HEARTBEAT_STALE_NS params::timing::HEARTBEAT_STALE_NS
#define HEALTH_DEFAULT_MAX_CB_TRIPS       params::health::MAX_CIRCUIT_TRIPS
#define HEALTH_DEFAULT_CB_WINDOW_NS       params::risk::CIRCUIT_WINDOW_NS

// =============================================================================
// CONFIGURATION
// =============================================================================

typedef struct health_checker_config {
    // Venue settings
    size_t n_venues;                      // Number of venues to track
    const char** venue_names;             // Venue name strings (optional)
    size_t min_venues_connected;          // Minimum venues for HEALTHY (default: 1)

    // Data freshness (ns input; converted to cycles internally)
    uint64_t quote_stale_threshold_ns;    // Max time since last quote (default: 5s)
    uint64_t heartbeat_stale_threshold_ns;// Max time since last heartbeat (default: 30s)

    // Circuit breaker (ns input; converted to cycles internally)
    uint64_t max_circuit_breaker_trips;   // Max trips before UNHEALTHY (default: 10)
    uint64_t circuit_breaker_window_ns;   // Window for counting trips (default: 60s)

    // Memory (0 = don't check)
    size_t max_memory_bytes;              // Max RSS before DEGRADED
    size_t critical_memory_bytes;         // Max RSS before UNHEALTHY
} health_checker_config_t;

static inline health_checker_config_t health_checker_config_default(void) {
#ifdef __cplusplus
    health_checker_config_t cfg = {};
#else
    health_checker_config_t cfg = {0};
#endif
    cfg.n_venues = HEALTH_DEFAULT_N_VENUES;
    cfg.venue_names = NULL;
    cfg.min_venues_connected = HEALTH_DEFAULT_VENUE_MIN_CONNECTED;
    cfg.quote_stale_threshold_ns = HEALTH_DEFAULT_QUOTE_STALE_NS;
    cfg.heartbeat_stale_threshold_ns = HEALTH_DEFAULT_HEARTBEAT_STALE_NS;
    cfg.max_circuit_breaker_trips = HEALTH_DEFAULT_MAX_CB_TRIPS;
    cfg.circuit_breaker_window_ns = HEALTH_DEFAULT_CB_WINDOW_NS;
    cfg.max_memory_bytes = params::health::MEMORY_MAX_BYTES_DEFAULT;
    cfg.critical_memory_bytes = params::health::MEMORY_CRITICAL_BYTES_DEFAULT;
    return cfg;
}

// =============================================================================
// HEALTH CHECKER HANDLE
// =============================================================================

typedef struct health_checker health_checker_t;

// =============================================================================
// LIFECYCLE API
// =============================================================================

/**
 * Create a health checker.
 * @param cfg Configuration (NULL for defaults)
 * @return Handle or NULL on error
 */
health_checker_t* health_checker_create(const health_checker_config_t* cfg);

/**
 * Destroy health checker.
 */
void health_checker_destroy(health_checker_t* checker);

/**
 * Register all health checks with metrics exporter.
 * Convenience function that registers venues, data freshness, circuit breaker.
 *
 * @param checker Health checker handle
 * @param exporter Metrics exporter to register with
 * @return Number of checks registered
 */
int health_checker_register_all(health_checker_t* checker,
                                metrics_exporter_t* exporter);

// =============================================================================
// STATE UPDATE API (Call from hot path)
// =============================================================================

/**
 * Update venue connection status.
 * Thread-safe, ~1ns (relaxed atomic store).
 */
void health_checker_set_venue_connected(health_checker_t* checker,
                                        int venue_id, bool connected);

/**
 * Record a quote received from venue.
 * Updates last quote timestamp for freshness check.
 * Thread-safe, ~1ns.
 */
void health_checker_record_quote(health_checker_t* checker, int venue_id);

/**
 * Record a heartbeat from venue.
 * Thread-safe, ~1ns.
 */
void health_checker_record_heartbeat(health_checker_t* checker, int venue_id);

/**
 * Record a circuit breaker trip.
 * Thread-safe, ~2ns.
 */
void health_checker_record_circuit_breaker_trip(health_checker_t* checker);

/**
 * Set state store health.
 * Call from state store callbacks.
 */
void health_checker_set_state_store_healthy(health_checker_t* checker, bool healthy);

/**
 * Set recovery status.
 * @param status 0=not started, 1=in progress, 2=complete, -1=failed
 */
void health_checker_set_recovery_status(health_checker_t* checker, int status);

// =============================================================================
// QUERY API
// =============================================================================

/**
 * Get number of connected venues.
 */
int health_checker_connected_venues(health_checker_t* checker);

/**
 * Check if a specific venue is connected.
 */
bool health_checker_venue_connected(health_checker_t* checker, int venue_id);

/**
 * Get nanoseconds since last quote from venue.
 * Returns UINT64_MAX if never received.
 */
uint64_t health_checker_ns_since_quote(health_checker_t* checker, int venue_id);

/**
 * Get overall system health status.
 * Aggregates all checks.
 */
health_status_t health_checker_status(health_checker_t* checker);

/**
 * Get detailed health report.
 * @param out_json Buffer for JSON output
 * @param capacity Buffer capacity
 * @return Number of bytes written
 */
size_t health_checker_report(health_checker_t* checker,
                             char* out_json, size_t capacity);

// =============================================================================
// INDIVIDUAL CHECK CALLBACKS
// These can be registered separately with metrics_exporter_register_health_check
// =============================================================================

/**
 * Check venue connectivity.
 * Returns UNHEALTHY if fewer than min_venues_connected are up.
 */
void health_check_venues(void* ctx, health_result_t* result);

/**
 * Check data freshness.
 * Returns DEGRADED if any venue quote is stale, UNHEALTHY if all stale.
 */
void health_check_data_freshness(void* ctx, health_result_t* result);

/**
 * Check circuit breaker.
 * Returns UNHEALTHY if too many trips in window.
 */
void health_check_circuit_breaker(void* ctx, health_result_t* result);

/**
 * Check state store (WAL) health.
 * Returns DEGRADED if entries are being dropped.
 */
void health_check_state_store(void* ctx, health_result_t* result);

/**
 * Check memory usage.
 * Returns DEGRADED if approaching limit, UNHEALTHY if critical.
 */
void health_check_memory(void* ctx, health_result_t* result);

/**
 * Check recovery status.
 * Returns UNHEALTHY if recovery failed.
 */
void health_check_recovery(void* ctx, health_result_t* result);

#ifdef __cplusplus
}
#endif

// =============================================================================
// C++ CONVENIENCE
// =============================================================================

#ifdef __cplusplus
#include <string>
#include <memory>

namespace health {

class HealthChecker {
public:
    explicit HealthChecker(const health_checker_config_t* cfg = nullptr)
        : checker_(health_checker_create(cfg)) {}

    ~HealthChecker() {
        if (checker_) health_checker_destroy(checker_);
    }

    // Non-copyable
    HealthChecker(const HealthChecker&) = delete;
    HealthChecker& operator=(const HealthChecker&) = delete;

    // Movable
    HealthChecker(HealthChecker&& other) noexcept : checker_(other.checker_) {
        other.checker_ = nullptr;
    }
    HealthChecker& operator=(HealthChecker&& other) noexcept {
        if (this != &other) {
            if (checker_) health_checker_destroy(checker_);
            checker_ = other.checker_;
            other.checker_ = nullptr;
        }
        return *this;
    }

    int register_all(metrics_exporter_t* exporter) {
        return health_checker_register_all(checker_, exporter);
    }

    void set_venue_connected(int venue_id, bool connected) {
        health_checker_set_venue_connected(checker_, venue_id, connected);
    }

    void record_quote(int venue_id) {
        health_checker_record_quote(checker_, venue_id);
    }

    void record_heartbeat(int venue_id) {
        health_checker_record_heartbeat(checker_, venue_id);
    }

    void record_circuit_breaker_trip() {
        health_checker_record_circuit_breaker_trip(checker_);
    }

    void set_state_store_healthy(bool healthy) {
        health_checker_set_state_store_healthy(checker_, healthy);
    }

    void set_recovery_status(int status) {
        health_checker_set_recovery_status(checker_, status);
    }

    int connected_venues() const {
        return health_checker_connected_venues(checker_);
    }

    bool venue_connected(int venue_id) const {
        return health_checker_venue_connected(checker_, venue_id);
    }

    health_status_t status() const {
        return health_checker_status(checker_);
    }

    std::string report() const {
        char buf[params::health::HEALTH_REPORT_BUFFER_SIZE];
        size_t len = health_checker_report(checker_, buf, sizeof(buf));
        return std::string(buf, len);
    }

    health_checker_t* handle() { return checker_; }
    const health_checker_t* handle() const { return checker_; }
    explicit operator bool() const { return checker_ != nullptr; }

private:
    health_checker_t* checker_;
};

} // namespace health
#endif
