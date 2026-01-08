#pragma once
/**
 * metrics_exporter.h - HTTP Server for Prometheus Metrics & Health Endpoints
 *
 * Purpose: Expose system metrics in Prometheus format and health status for
 * load balancers and container orchestration (k8s, docker).
 *
 * Endpoints:
 *   GET /metrics      - Prometheus text format metrics
 *   GET /health       - JSON health status (200 if healthy, 503 if not)
 *   GET /health/live  - Liveness probe (process running)
 *   GET /health/ready - Readiness probe (venues connected, state recovered)
 *
 * Architecture:
 *   - Single-threaded poll-based HTTP server (no external dependencies)
 *   - Non-blocking socket I/O
 *   - Designed for minimal latency impact on main trading path
 *
 * Thread Safety:
 *   - Server runs on its own thread
 *   - Reads metrics atomically (relaxed ordering is fine for monitoring)
 */

#include <stdint.h>
#include <stddef.h>

#ifdef __cplusplus
#include "core/config/params.h"
#endif

#ifdef __cplusplus
extern "C" {
#endif

// =============================================================================
// CONFIGURATION
// =============================================================================

typedef struct metrics_exporter_config {
    const char* bind_address;     // Bind address (default: "0.0.0.0")
    uint16_t port;                // Port to listen on (default: 9090)
    size_t max_connections;       // Max concurrent connections (default: 8)
    uint64_t read_timeout_ms;     // Read timeout in ms (default: 1000)
    uint64_t write_timeout_ms;    // Write timeout in ms (default: 1000)
    const char* metrics_prefix;   // Metric name prefix (default: "arb")
} metrics_exporter_config_t;

// Default configuration
static inline metrics_exporter_config_t metrics_exporter_config_default(void) {
    metrics_exporter_config_t cfg = {};
    cfg.bind_address = "0.0.0.0";
    cfg.port = params::apps::METRICS_PORT;
    cfg.max_connections = params::health::MAX_METRICS_CONNECTIONS;
    cfg.read_timeout_ms = params::health::METRICS_READ_TIMEOUT_MS;
    cfg.write_timeout_ms = params::health::METRICS_WRITE_TIMEOUT_MS;
    cfg.metrics_prefix = "arb";
    return cfg;
}

// =============================================================================
// HEALTH CHECK CALLBACK
// =============================================================================

// Health status codes
typedef enum health_status {
    HEALTH_OK       = 0,   // Everything working normally
    HEALTH_DEGRADED = 1,   // Working but with issues (some venues down)
    HEALTH_UNHEALTHY = 2   // Critical failure (should not receive traffic)
} health_status_t;

// Health check result
typedef struct health_result {
    health_status_t status;
    char message[params::health::HEALTH_MESSAGE_SIZE];  // Human-readable status message
    uint64_t last_check_cycles;    // Timestamp of last check (cycles)
} health_result_t;

/**
 * Health check callback function.
 * @param ctx User context pointer
 * @param result Output result structure
 */
typedef void (*health_check_fn)(void* ctx, health_result_t* result);

// =============================================================================
// EXPORTER HANDLE
// =============================================================================

typedef struct metrics_exporter metrics_exporter_t;

// =============================================================================
// LIFECYCLE API
// =============================================================================

/**
 * Create a metrics exporter.
 * @param cfg Configuration (NULL for defaults)
 * @return Handle or NULL on error
 */
metrics_exporter_t* metrics_exporter_create(const metrics_exporter_config_t* cfg);

/**
 * Start the HTTP server (spawns background thread).
 * @param exporter Exporter handle
 * @return 1 on success, 0 on error
 */
int metrics_exporter_start(metrics_exporter_t* exporter);

/**
 * Stop the HTTP server.
 * @param exporter Exporter handle
 */
void metrics_exporter_stop(metrics_exporter_t* exporter);

/**
 * Destroy the exporter and free resources.
 * @param exporter Exporter handle
 */
void metrics_exporter_destroy(metrics_exporter_t* exporter);

// =============================================================================
// HEALTH CHECK REGISTRATION
// =============================================================================

/**
 * Register a health check callback.
 * Multiple callbacks can be registered; overall health is worst of all.
 *
 * @param exporter Exporter handle
 * @param name Component name (e.g., "binance", "circuit_breaker")
 * @param check_fn Callback function
 * @param ctx User context passed to callback
 * @return 1 on success, 0 if max checks reached
 */
int metrics_exporter_register_health_check(
    metrics_exporter_t* exporter,
    const char* name,
    health_check_fn check_fn,
    void* ctx
);

// =============================================================================
// CUSTOM METRICS
// =============================================================================

/**
 * Register a custom gauge metric.
 * The callback is called on each /metrics request.
 *
 * @param exporter Exporter handle
 * @param name Metric name (without prefix)
 * @param help Help text for metric
 * @param value_fn Callback to get current value
 * @param ctx User context
 * @return 1 on success, 0 if max custom metrics reached
 */
typedef double (*custom_gauge_fn)(void* ctx);

int metrics_exporter_register_gauge(
    metrics_exporter_t* exporter,
    const char* name,
    const char* help,
    custom_gauge_fn value_fn,
    void* ctx
);

/**
 * Register a custom counter metric.
 * Same as gauge but outputs as TYPE counter.
 */
typedef uint64_t (*custom_counter_fn)(void* ctx);

int metrics_exporter_register_counter(
    metrics_exporter_t* exporter,
    const char* name,
    const char* help,
    custom_counter_fn value_fn,
    void* ctx
);

// =============================================================================
// STATISTICS
// =============================================================================

typedef struct metrics_exporter_stats {
    uint64_t requests_total;       // Total HTTP requests received
    uint64_t requests_metrics;     // Requests to /metrics
    uint64_t requests_health;      // Requests to /health endpoints
    uint64_t requests_404;         // Not found responses
    uint64_t connections_accepted; // Total connections accepted
    uint64_t connections_active;   // Currently active connections
    uint64_t bytes_sent;           // Total bytes sent
    uint64_t last_request_cycles;      // Timestamp of last request (cycles)
} metrics_exporter_stats_t;

void metrics_exporter_get_stats(
    metrics_exporter_t* exporter,
    metrics_exporter_stats_t* out
);

// =============================================================================
// MANUAL HEALTH OVERRIDE
// =============================================================================

/**
 * Manually set health status (e.g., during graceful shutdown).
 * This overrides all health checks.
 */
void metrics_exporter_set_health_override(
    metrics_exporter_t* exporter,
    health_status_t status,
    const char* message
);

/**
 * Clear manual health override (return to check-based status).
 */
void metrics_exporter_clear_health_override(metrics_exporter_t* exporter);

// =============================================================================
// UTILITY
// =============================================================================

/**
 * Get string representation of health status.
 */
const char* health_status_name(health_status_t status);

/**
 * Get HTTP status code for health status.
 * HEALTH_OK -> 200, HEALTH_DEGRADED -> 200, HEALTH_UNHEALTHY -> 503
 */
int health_status_http_code(health_status_t status);

#ifdef __cplusplus
}
#endif

// =============================================================================
// C++ CONVENIENCE (Optional)
// =============================================================================

#ifdef __cplusplus
#include <string>
#include <functional>
#include <memory>

namespace health {

// RAII wrapper for metrics_exporter_t
class MetricsExporter {
public:
    explicit MetricsExporter(const metrics_exporter_config_t* cfg = nullptr)
        : exporter_(metrics_exporter_create(cfg)) {}

    ~MetricsExporter() {
        if (exporter_) {
            metrics_exporter_stop(exporter_);
            metrics_exporter_destroy(exporter_);
        }
    }

    // Non-copyable
    MetricsExporter(const MetricsExporter&) = delete;
    MetricsExporter& operator=(const MetricsExporter&) = delete;

    // Movable
    MetricsExporter(MetricsExporter&& other) noexcept : exporter_(other.exporter_) {
        other.exporter_ = nullptr;
    }
    MetricsExporter& operator=(MetricsExporter&& other) noexcept {
        if (this != &other) {
            if (exporter_) {
                metrics_exporter_stop(exporter_);
                metrics_exporter_destroy(exporter_);
            }
            exporter_ = other.exporter_;
            other.exporter_ = nullptr;
        }
        return *this;
    }

    bool start() { return metrics_exporter_start(exporter_) != 0; }
    void stop() { metrics_exporter_stop(exporter_); }

    bool register_health_check(const char* name, health_check_fn fn, void* ctx) {
        return metrics_exporter_register_health_check(exporter_, name, fn, ctx) != 0;
    }

    bool register_gauge(const char* name, const char* help,
                        custom_gauge_fn fn, void* ctx) {
        return metrics_exporter_register_gauge(exporter_, name, help, fn, ctx) != 0;
    }

    bool register_counter(const char* name, const char* help,
                          custom_counter_fn fn, void* ctx) {
        return metrics_exporter_register_counter(exporter_, name, help, fn, ctx) != 0;
    }

    void set_health_override(health_status_t status, const char* msg) {
        metrics_exporter_set_health_override(exporter_, status, msg);
    }

    void clear_health_override() {
        metrics_exporter_clear_health_override(exporter_);
    }

    metrics_exporter_stats_t stats() const {
        metrics_exporter_stats_t s;
        metrics_exporter_get_stats(exporter_, &s);
        return s;
    }

    metrics_exporter_t* handle() { return exporter_; }
    const metrics_exporter_t* handle() const { return exporter_; }
    explicit operator bool() const { return exporter_ != nullptr; }

private:
    metrics_exporter_t* exporter_;
};

} // namespace health
#endif // __cplusplus
