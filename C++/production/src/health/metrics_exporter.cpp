/**
 * metrics_exporter.cpp - HTTP Server for Prometheus Metrics & Health
 */

#include "metrics_exporter.h"
#include "metrics.h"
#include "utils/timer.h"
#include "utils/ticks.h"
#include "core/config/params.h"
#include "utils/logger.h"
#include "core/utils/thread_utils.h"

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <inttypes.h>
#include <atomic>
#include <thread>
#include <mutex>

// Platform-specific socket includes
#ifdef _WIN32
    #include <winsock2.h>
    #include <ws2tcpip.h>
    #pragma comment(lib, "ws2_32.lib")
    typedef SOCKET socket_t;
    #define INVALID_SOCK INVALID_SOCKET
    #define close_socket closesocket
    #define SOCK_ERRNO WSAGetLastError()
#else
    #include <sys/socket.h>
    #include <netinet/in.h>
    #include <netinet/tcp.h>
    #include <arpa/inet.h>
    #include <unistd.h>
    #include <fcntl.h>
    #include <poll.h>
    #include <errno.h>
    typedef int socket_t;
    #define INVALID_SOCK (-1)
    #define close_socket close
    #define SOCK_ERRNO errno
#endif

// =============================================================================
// CONSTANTS (from params.h)
// =============================================================================

static constexpr size_t MAX_HEALTH_CHECKS = params::health::MAX_HEALTH_CHECKS;
static constexpr size_t MAX_CUSTOM_GAUGES = params::health::MAX_CUSTOM_GAUGES;
static constexpr size_t MAX_CUSTOM_COUNTERS = params::health::MAX_CUSTOM_COUNTERS;
static constexpr size_t HTTP_BUFFER_SIZE = params::health::HTTP_BUFFER_SIZE;
static constexpr size_t RESPONSE_BUFFER_SIZE = params::health::RESPONSE_BUFFER_SIZE;

// =============================================================================
// INTERNAL STRUCTURES
// =============================================================================

struct health_check_entry {
    char name[params::buffers::TEMP_FORMAT_BUFFER];
    health_check_fn fn;
    void* ctx;
};

struct custom_gauge_entry {
    char name[params::buffers::TEMP_FORMAT_BUFFER];
    char help[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
    custom_gauge_fn fn;
    void* ctx;
};

struct custom_counter_entry {
    char name[params::buffers::TEMP_FORMAT_BUFFER];
    char help[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
    custom_counter_fn fn;
    void* ctx;
};

struct metrics_exporter {
    // Configuration
    metrics_exporter_config_t cfg;

    // Server socket
    socket_t listen_fd;
    std::atomic<bool> running;
    std::thread server_thread;

    // Health checks
    health_check_entry health_checks[MAX_HEALTH_CHECKS];
    size_t n_health_checks;
    std::mutex health_mutex;

    // Health override
    std::atomic<bool> health_override_active;
    health_status_t health_override_status;
    char health_override_message[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];

    // Custom metrics
    custom_gauge_entry custom_gauges[MAX_CUSTOM_GAUGES];
    size_t n_custom_gauges;
    custom_counter_entry custom_counters[MAX_CUSTOM_COUNTERS];
    size_t n_custom_counters;
    std::mutex metrics_mutex;

    // Statistics
    std::atomic<uint64_t> requests_total;
    std::atomic<uint64_t> requests_metrics;
    std::atomic<uint64_t> requests_health;
    std::atomic<uint64_t> requests_404;
    std::atomic<uint64_t> connections_accepted;
    std::atomic<uint64_t> connections_active;
    std::atomic<uint64_t> bytes_sent;
    std::atomic<uint64_t> last_request_cycles;
};

// =============================================================================
// UTILITY FUNCTIONS
// =============================================================================

const char* health_status_name(health_status_t status) {
    switch (status) {
        case HEALTH_OK: return "ok";
        case HEALTH_DEGRADED: return "degraded";
        case HEALTH_UNHEALTHY: return "unhealthy";
        default: return "unknown";
    }
}

int health_status_http_code(health_status_t status) {
    switch (status) {
        case HEALTH_OK: return params::http::STATUS_OK;
        case HEALTH_DEGRADED: return params::http::STATUS_OK;  // Still accepting traffic
        case HEALTH_UNHEALTHY: return params::http::STATUS_SERVICE_UNAVAILABLE;
        default: return params::http::STATUS_INTERNAL_ERROR;
    }
}

static bool set_socket_nonblocking(socket_t fd) {
#ifdef _WIN32
    unsigned long mode = 1;
    return ioctlsocket(fd, FIONBIO, &mode) == 0;
#else
    int flags = fcntl(fd, F_GETFL, 0);
    if (flags == -1) return false;
    return fcntl(fd, F_SETFL, flags | O_NONBLOCK) != -1;
#endif
}

static void set_socket_options(socket_t fd) {
    int one = 1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, (const char*)&one, sizeof(one));
    setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, (const char*)&one, sizeof(one));
}

// =============================================================================
// HTTP RESPONSE HELPERS
// =============================================================================

static int send_response(socket_t fd, int status, const char* content_type,
                         const char* body, size_t body_len) {
    char header[params::buffers::SIGN_BUFFER_SIZE];
    const char* status_text;
    switch (status) {
        case params::http::STATUS_OK: status_text = "OK"; break;
        case params::http::STATUS_NOT_FOUND: status_text = "Not Found"; break;
        case params::http::STATUS_SERVICE_UNAVAILABLE: status_text = "Service Unavailable"; break;
        case params::http::STATUS_METHOD_NOT_ALLOWED: status_text = "Method Not Allowed"; break;
        case params::http::STATUS_INTERNAL_ERROR: status_text = "Internal Error"; break;
        default: status_text = "Error"; break;
    }

    int header_len = snprintf(header, sizeof(header),
        "HTTP/1.1 %d %s\r\n"
        "Content-Type: %s\r\n"
        "Content-Length: %zu\r\n"
        "Connection: close\r\n"
        "\r\n",
        status, status_text, content_type, body_len);

    // Send header
    ssize_t sent = send(fd, header, header_len, 0);
    if (sent < 0) return -1;

    // Send body
    if (body_len > 0) {
        sent = send(fd, body, body_len, 0);
        if (sent < 0) return -1;
    }

    return (int)(header_len + body_len);
}

// =============================================================================
// METRICS FORMATTING
// =============================================================================

static size_t format_prometheus_metrics(metrics_exporter_t* exp, char* buf, size_t cap) {
    size_t pos = 0;
    const char* prefix = exp->cfg.metrics_prefix;
    auto* counters = metrics_counters();
    auto* gauges = metrics_gauges();
    auto* tick_lat = metrics_tick_latency();
    auto* order_lat = metrics_order_latency();

    #define APPEND(...) do { \
        int n = snprintf(buf + pos, cap - pos, __VA_ARGS__); \
        if (n > 0 && (size_t)n < cap - pos) pos += n; \
    } while(0)

    // Counters
    APPEND("# HELP %s_quotes_received_total Total quotes received\n", prefix);
    APPEND("# TYPE %s_quotes_received_total counter\n", prefix);
    APPEND("%s_quotes_received_total %" PRIu64 "\n\n", prefix,
           counters->quotes_received.load(std::memory_order_relaxed));

    APPEND("# HELP %s_ticks_processed_total Total ticks processed\n", prefix);
    APPEND("# TYPE %s_ticks_processed_total counter\n", prefix);
    APPEND("%s_ticks_processed_total %" PRIu64 "\n\n", prefix,
           counters->ticks_processed.load(std::memory_order_relaxed));

    APPEND("# HELP %s_opportunities_found_total Arbitrage opportunities found\n", prefix);
    APPEND("# TYPE %s_opportunities_found_total counter\n", prefix);
    APPEND("%s_opportunities_found_total %" PRIu64 "\n\n", prefix,
           counters->opportunities_found.load(std::memory_order_relaxed));

    APPEND("# HELP %s_opportunities_executed_total Opportunities executed\n", prefix);
    APPEND("# TYPE %s_opportunities_executed_total counter\n", prefix);
    APPEND("%s_opportunities_executed_total %" PRIu64 "\n\n", prefix,
           counters->opportunities_executed.load(std::memory_order_relaxed));

    APPEND("# HELP %s_orders_sent_total Orders sent to exchanges\n", prefix);
    APPEND("# TYPE %s_orders_sent_total counter\n", prefix);
    APPEND("%s_orders_sent_total %" PRIu64 "\n\n", prefix,
           counters->orders_sent.load(std::memory_order_relaxed));

    APPEND("# HELP %s_orders_filled_total Orders fully filled\n", prefix);
    APPEND("# TYPE %s_orders_filled_total counter\n", prefix);
    APPEND("%s_orders_filled_total %" PRIu64 "\n\n", prefix,
           counters->orders_filled.load(std::memory_order_relaxed));

    APPEND("# HELP %s_orders_rejected_total Orders rejected by exchange\n", prefix);
    APPEND("# TYPE %s_orders_rejected_total counter\n", prefix);
    APPEND("%s_orders_rejected_total %" PRIu64 "\n\n", prefix,
           counters->orders_rejected.load(std::memory_order_relaxed));

    APPEND("# HELP %s_circuit_breaker_trips_total Circuit breaker activations\n", prefix);
    APPEND("# TYPE %s_circuit_breaker_trips_total counter\n", prefix);
    APPEND("%s_circuit_breaker_trips_total %" PRIu64 "\n\n", prefix,
           counters->circuit_breaker_trips.load(std::memory_order_relaxed));

    APPEND("# HELP %s_order_event_dropped_total Order events dropped\n", prefix);
    APPEND("# TYPE %s_order_event_dropped_total counter\n", prefix);
    APPEND("%s_order_event_dropped_total %" PRIu64 "\n\n", prefix,
           counters->order_event_dropped_total.load(std::memory_order_relaxed));

    APPEND("# HELP %s_runtime_poll_results_dropped Results dropped during runtime_poll\n", prefix);
    APPEND("# TYPE %s_runtime_poll_results_dropped counter\n", prefix);
    APPEND("%s_runtime_poll_results_dropped %" PRIu64 "\n\n", prefix,
           counters->runtime_poll_results_dropped.load(std::memory_order_relaxed));

    APPEND("# HELP %s_result_age_dropped Results dropped due to age guard\n", prefix);
    APPEND("# TYPE %s_result_age_dropped counter\n", prefix);
    APPEND("%s_result_age_dropped %" PRIu64 "\n\n", prefix,
           counters->result_age_dropped.load(std::memory_order_relaxed));

    APPEND("# HELP %s_signal_staleness_dropped Signals dropped due to staleness\n", prefix);
    APPEND("# TYPE %s_signal_staleness_dropped counter\n", prefix);
    APPEND("%s_signal_staleness_dropped %" PRIu64 "\n\n", prefix,
           counters->signal_staleness_dropped.load(std::memory_order_relaxed));

    // Gauges
    APPEND("# HELP %s_active_orders Currently active orders\n", prefix);
    APPEND("# TYPE %s_active_orders gauge\n", prefix);
    APPEND("%s_active_orders %" PRId64 "\n\n", prefix,
           gauges->active_orders.load(std::memory_order_relaxed));

    APPEND("# HELP %s_active_triangles Currently executing triangles\n", prefix);
    APPEND("# TYPE %s_active_triangles gauge\n", prefix);
    APPEND("%s_active_triangles %" PRId64 "\n\n", prefix,
           gauges->active_triangles.load(std::memory_order_relaxed));

    APPEND("# HELP %s_connected_venues Number of connected venues\n", prefix);
    APPEND("# TYPE %s_connected_venues gauge\n", prefix);
    APPEND("%s_connected_venues %" PRId64 "\n\n", prefix,
           gauges->connected_venues.load(std::memory_order_relaxed));

    APPEND("# HELP %s_realized_pnl_cents Realized P&L in cents\n", prefix);
    APPEND("# TYPE %s_realized_pnl_cents gauge\n", prefix);
    APPEND("%s_realized_pnl_cents %" PRId64 "\n\n", prefix,
           gauges->realized_pnl_cents.load(std::memory_order_relaxed));

    APPEND("# HELP %s_uptime_seconds System uptime\n", prefix);
    APPEND("# TYPE %s_uptime_seconds gauge\n", prefix);
    APPEND("%s_uptime_seconds %" PRId64 "\n\n", prefix,
           gauges->uptime_seconds.load(std::memory_order_relaxed));

    // Tick latency histogram (bucket thresholds from params.h)
    APPEND("# HELP %s_tick_latency_ns Tick processing latency\n", prefix);
    APPEND("# TYPE %s_tick_latency_ns histogram\n", prefix);
    uint64_t cumulative = 0;
    for (int i = 0; i < params::tuning::TICK_LATENCY_BUCKET_COUNT; i++) {
        cumulative += tick_lat->buckets[i].load(std::memory_order_relaxed);
        APPEND("%s_tick_latency_ns_bucket{le=\"%" PRIu64 "\"} %" PRIu64 "\n", prefix,
               params::tuning::TICK_LATENCY_BUCKET_NS[i], cumulative);
    }
    APPEND("%s_tick_latency_ns_bucket{le=\"+Inf\"} %" PRIu64 "\n", prefix, cumulative);
    APPEND("%s_tick_latency_ns_sum %" PRIu64 "\n", prefix,
           tick_lat->sum_ns.load(std::memory_order_relaxed));
    APPEND("%s_tick_latency_ns_count %" PRIu64 "\n\n", prefix,
           tick_lat->count.load(std::memory_order_relaxed));

    // Order latency histogram (bucket thresholds from params.h)
    APPEND("# HELP %s_order_latency_ns Order round-trip latency\n", prefix);
    APPEND("# TYPE %s_order_latency_ns histogram\n", prefix);
    cumulative = 0;
    for (int i = 0; i < params::tuning::ORDER_LATENCY_BUCKET_COUNT; i++) {
        cumulative += order_lat->buckets[i].load(std::memory_order_relaxed);
        APPEND("%s_order_latency_ns_bucket{le=\"%" PRIu64 "\"} %" PRIu64 "\n", prefix,
               params::tuning::ORDER_LATENCY_BUCKET_NS[i], cumulative);
    }
    APPEND("%s_order_latency_ns_bucket{le=\"+Inf\"} %" PRIu64 "\n", prefix, cumulative);
    APPEND("%s_order_latency_ns_sum %" PRIu64 "\n", prefix,
           order_lat->sum_ns.load(std::memory_order_relaxed));
    APPEND("%s_order_latency_ns_count %" PRIu64 "\n\n", prefix,
           order_lat->count.load(std::memory_order_relaxed));

    // Per-venue metrics
    uint64_t now_cycles = ticks_now_cycles();

    APPEND("# HELP %s_venue_quotes_total Quotes received per venue\n", prefix);
    APPEND("# TYPE %s_venue_quotes_total counter\n", prefix);
    for (int i = 0; i < METRICS_MAX_VENUES && i < params::health::DEFAULT_N_VENUES; i++) {
        auto* v = metrics_venue(i);
        APPEND("%s_venue_quotes_total{venue=\"%s\"} %" PRIu64 "\n", prefix,
               params::health::DEFAULT_VENUE_NAMES[i],
               v->quotes_received.load(std::memory_order_relaxed));
    }
    APPEND("\n");

    APPEND("# HELP %s_venue_orders_sent_total Orders sent per venue\n", prefix);
    APPEND("# TYPE %s_venue_orders_sent_total counter\n", prefix);
    for (int i = 0; i < METRICS_MAX_VENUES && i < params::health::DEFAULT_N_VENUES; i++) {
        auto* v = metrics_venue(i);
        APPEND("%s_venue_orders_sent_total{venue=\"%s\"} %" PRIu64 "\n", prefix,
               params::health::DEFAULT_VENUE_NAMES[i],
               v->orders_sent.load(std::memory_order_relaxed));
    }
    APPEND("\n");

    APPEND("# HELP %s_venue_orders_filled_total Orders filled per venue\n", prefix);
    APPEND("# TYPE %s_venue_orders_filled_total counter\n", prefix);
    for (int i = 0; i < METRICS_MAX_VENUES && i < params::health::DEFAULT_N_VENUES; i++) {
        auto* v = metrics_venue(i);
        APPEND("%s_venue_orders_filled_total{venue=\"%s\"} %" PRIu64 "\n", prefix,
               params::health::DEFAULT_VENUE_NAMES[i],
               v->orders_filled.load(std::memory_order_relaxed));
    }
    APPEND("\n");

    APPEND("# HELP %s_venue_orders_rejected_total Orders rejected per venue\n", prefix);
    APPEND("# TYPE %s_venue_orders_rejected_total counter\n", prefix);
    for (int i = 0; i < METRICS_MAX_VENUES && i < params::health::DEFAULT_N_VENUES; i++) {
        auto* v = metrics_venue(i);
        APPEND("%s_venue_orders_rejected_total{venue=\"%s\"} %" PRIu64 "\n", prefix,
               params::health::DEFAULT_VENUE_NAMES[i],
               v->orders_rejected.load(std::memory_order_relaxed));
    }
    APPEND("\n");

    APPEND("# HELP %s_order_event_dropped_per_venue Order events dropped per venue\n", prefix);
    APPEND("# TYPE %s_order_event_dropped_per_venue counter\n", prefix);
    for (int i = 0; i < METRICS_MAX_VENUES && i < params::health::DEFAULT_N_VENUES; i++) {
        auto* v = metrics_venue(i);
        APPEND("%s_order_event_dropped_per_venue{venue=\"%s\"} %" PRIu64 "\n", prefix,
               params::health::DEFAULT_VENUE_NAMES[i],
               v->order_event_dropped.load(std::memory_order_relaxed));
    }
    APPEND("\n");

    APPEND("# HELP %s_venue_reconnects_total Reconnects per venue\n", prefix);
    APPEND("# TYPE %s_venue_reconnects_total counter\n", prefix);
    for (int i = 0; i < METRICS_MAX_VENUES && i < params::health::DEFAULT_N_VENUES; i++) {
        auto* v = metrics_venue(i);
        APPEND("%s_venue_reconnects_total{venue=\"%s\"} %" PRIu64 "\n", prefix,
               params::health::DEFAULT_VENUE_NAMES[i],
               v->reconnect_count.load(std::memory_order_relaxed));
    }
    APPEND("\n");

    APPEND("# HELP %s_venue_last_quote_ns Last observed quote timestamp (ns)\n", prefix);
    APPEND("# TYPE %s_venue_last_quote_ns gauge\n", prefix);
    for (int i = 0; i < METRICS_MAX_VENUES && i < params::health::DEFAULT_N_VENUES; i++) {
        auto* v = metrics_venue(i);
        uint64_t last_cycles = v->last_quote_cycles.load(std::memory_order_relaxed);
        uint64_t last_ns = last_cycles ? ticks_cycles_to_ns(last_cycles) : 0;
        APPEND("%s_venue_last_quote_ns{venue=\"%s\"} %" PRIu64 "\n", prefix,
               params::health::DEFAULT_VENUE_NAMES[i],
               last_ns);
    }
    APPEND("\n");

    APPEND("# HELP %s_venue_quote_age_ns Age since last quote (ns)\n", prefix);
    APPEND("# TYPE %s_venue_quote_age_ns gauge\n", prefix);
    for (int i = 0; i < METRICS_MAX_VENUES && i < params::health::DEFAULT_N_VENUES; i++) {
        auto* v = metrics_venue(i);
        uint64_t last_cycles = v->last_quote_cycles.load(std::memory_order_relaxed);
        uint64_t age_ns = 0;
        if (last_cycles > 0 && now_cycles >= last_cycles) {
            uint64_t age_cycles = now_cycles - last_cycles;
            age_ns = ticks_cycles_to_ns(age_cycles);
        }
        APPEND("%s_venue_quote_age_ns{venue=\"%s\"} %" PRIu64 "\n", prefix,
               params::health::DEFAULT_VENUE_NAMES[i], age_ns);
    }
    APPEND("\n");

    APPEND("# HELP %s_venue_connected Venue connection status (1=connected)\n", prefix);
    APPEND("# TYPE %s_venue_connected gauge\n", prefix);
    for (int i = 0; i < METRICS_MAX_VENUES && i < params::health::DEFAULT_N_VENUES; i++) {
        auto* v = metrics_venue(i);
        APPEND("%s_venue_connected{venue=\"%s\"} %d\n", prefix,
               params::health::DEFAULT_VENUE_NAMES[i],
               v->connected.load(std::memory_order_relaxed) ? 1 : 0);
    }
    APPEND("\n");

    // Custom gauges
    {
        std::lock_guard<std::mutex> lock(exp->metrics_mutex);
        for (size_t i = 0; i < exp->n_custom_gauges; i++) {
            auto& g = exp->custom_gauges[i];
            APPEND("# HELP %s_%s %s\n", prefix, g.name, g.help);
            APPEND("# TYPE %s_%s gauge\n", prefix, g.name);
            APPEND("%s_%s %f\n\n", prefix, g.name, g.fn(g.ctx));
        }
    }

    // Custom counters
    {
        std::lock_guard<std::mutex> lock(exp->metrics_mutex);
        for (size_t i = 0; i < exp->n_custom_counters; i++) {
            auto& c = exp->custom_counters[i];
            APPEND("# HELP %s_%s %s\n", prefix, c.name, c.help);
            APPEND("# TYPE %s_%s counter\n", prefix, c.name);
            APPEND("%s_%s %" PRIu64 "\n\n", prefix, c.name, c.fn(c.ctx));
        }
    }

    // Exporter stats
    APPEND("# HELP %s_exporter_requests_total HTTP requests to exporter\n", prefix);
    APPEND("# TYPE %s_exporter_requests_total counter\n", prefix);
    APPEND("%s_exporter_requests_total %" PRIu64 "\n", prefix,
           exp->requests_total.load(std::memory_order_relaxed));

    #undef APPEND
    return pos;
}

// =============================================================================
// HEALTH CHECK
// =============================================================================

static health_status_t aggregate_health(metrics_exporter_t* exp, char* details, size_t cap) {
    // Check override first
    if (exp->health_override_active.load(std::memory_order_relaxed)) {
        snprintf(details, cap, "{\"status\":\"%s\",\"message\":\"%s\",\"override\":true}",
                 health_status_name(exp->health_override_status),
                 exp->health_override_message);
        return exp->health_override_status;
    }

    health_status_t worst = HEALTH_OK;
    char checks_buf[params::health::HEALTH_REPORT_BUFFER_SIZE];
    size_t pos = 0;
    checks_buf[0] = '\0';

    bool first = true;
    {
        std::lock_guard<std::mutex> lock(exp->health_mutex);
        for (size_t i = 0; i < exp->n_health_checks; i++) {
            auto& check = exp->health_checks[i];
            health_result_t result;
            result.status = HEALTH_OK;
            result.message[0] = '\0';
            result.last_check_cycles = ticks_now_cycles();

            check.fn(check.ctx, &result);

            if (result.status > worst) {
                worst = result.status;
            }

            if (!first) {
                int n = snprintf(checks_buf + pos, sizeof(checks_buf) - pos, ",");
                if (n > 0 && static_cast<size_t>(n) < sizeof(checks_buf) - pos) {
                    pos += static_cast<size_t>(n);
                } else {
                    pos = sizeof(checks_buf) - 1;
                    break;
                }
            }
            first = false;
            int n = snprintf(checks_buf + pos, sizeof(checks_buf) - pos,
                "{\"name\":\"%s\",\"status\":\"%s\",\"message\":\"%s\"}",
                check.name, health_status_name(result.status), result.message);
            if (n > 0 && static_cast<size_t>(n) < sizeof(checks_buf) - pos) {
                pos += static_cast<size_t>(n);
            } else {
                pos = sizeof(checks_buf) - 1;
                break;
            }
        }
    }

    snprintf(details, cap, "{\"status\":\"%s\",\"checks\":[%s]}",
             health_status_name(worst), checks_buf);

    return worst;
}

// =============================================================================
// REQUEST HANDLING
// =============================================================================

static void handle_request(metrics_exporter_t* exp, socket_t client_fd,
                           const char* method, const char* path) {
    exp->requests_total.fetch_add(1, std::memory_order_relaxed);
    exp->last_request_cycles.store(ticks_now_cycles(), std::memory_order_relaxed);

    static char response_buf[RESPONSE_BUFFER_SIZE];
    int bytes_sent = 0;

    // Only handle GET
    if (strcmp(method, "GET") != 0) {
        const char* body = "Method not allowed";
        bytes_sent = send_response(client_fd, params::http::STATUS_METHOD_NOT_ALLOWED,
                                   "text/plain", body, strlen(body));
        goto done;
    }

    // Route handling
    if (strcmp(path, "/metrics") == 0) {
        exp->requests_metrics.fetch_add(1, std::memory_order_relaxed);
        size_t len = format_prometheus_metrics(exp, response_buf, sizeof(response_buf));
        bytes_sent = send_response(client_fd, params::http::STATUS_OK, "text/plain; charset=utf-8",
                                   response_buf, len);
    }
    else if (strcmp(path, "/health") == 0 || strcmp(path, "/health/ready") == 0) {
        exp->requests_health.fetch_add(1, std::memory_order_relaxed);
        health_status_t status = aggregate_health(exp, response_buf, sizeof(response_buf));
        bytes_sent = send_response(client_fd, health_status_http_code(status),
                                   "application/json", response_buf, strlen(response_buf));
    }
    else if (strcmp(path, "/health/live") == 0) {
        exp->requests_health.fetch_add(1, std::memory_order_relaxed);
        const char* body = "{\"status\":\"ok\",\"alive\":true}";
        bytes_sent = send_response(client_fd, params::http::STATUS_OK, "application/json", body, strlen(body));
    }
    else {
        exp->requests_404.fetch_add(1, std::memory_order_relaxed);
        const char* body = "Not Found";
        bytes_sent = send_response(client_fd, params::http::STATUS_NOT_FOUND, "text/plain", body, strlen(body));
    }

done:
    if (bytes_sent > 0) {
        exp->bytes_sent.fetch_add(bytes_sent, std::memory_order_relaxed);
    }
}

static bool parse_http_request(const char* buf, size_t len, char* method, char* path) {
    // Simple HTTP/1.x request line parser
    // Format: METHOD PATH HTTP/1.x\r\n
    size_t i = 0;

    // Parse method
    size_t method_start = 0;
    while (i < len && buf[i] != ' ') i++;
    if (i >= len || i > params::health::HTTP_METHOD_MAX_LEN) return false;
    memcpy(method, buf + method_start, i);
    method[i] = '\0';
    i++;

    // Parse path
    size_t path_start = i;
    while (i < len && buf[i] != ' ' && buf[i] != '?') i++;
    if (i >= len || i - path_start > params::health::HTTP_PATH_MAX_LEN) return false;
    memcpy(path, buf + path_start, i - path_start);
    path[i - path_start] = '\0';

    return true;
}

// =============================================================================
// SERVER THREAD
// =============================================================================

static void server_loop(metrics_exporter_t* exp) {
    thread_utils::set_thread_name("metrics");
    char recv_buf[HTTP_BUFFER_SIZE];
    char method[params::buffers::TIMESTAMP_BUFFER_SIZE];
    char path[params::buffers::LOG_LINE_BUFFER_SIZE];

    while (exp->running.load(std::memory_order_relaxed)) {
        struct pollfd pfd;
        pfd.fd = exp->listen_fd;
        pfd.events = POLLIN;

        int ret = poll(&pfd, 1, params::health::METRICS_POLL_INTERVAL_MS);
        if (ret <= 0) continue;

        struct sockaddr_in client_addr;
        socklen_t client_len = sizeof(client_addr);
        socket_t client_fd = accept(exp->listen_fd, (struct sockaddr*)&client_addr, &client_len);

        if (client_fd == INVALID_SOCK) continue;

        exp->connections_accepted.fetch_add(1, std::memory_order_relaxed);
        exp->connections_active.fetch_add(1, std::memory_order_relaxed);

        set_socket_nonblocking(client_fd);

        // Read request with timeout
        struct pollfd cpfd;
        cpfd.fd = client_fd;
        cpfd.events = POLLIN;

        ret = poll(&cpfd, 1, (int)exp->cfg.read_timeout_ms);
        if (ret > 0 && (cpfd.revents & POLLIN)) {
            ssize_t n = recv(client_fd, recv_buf, sizeof(recv_buf) - 1, 0);
            if (n > 0) {
                recv_buf[n] = '\0';
                if (parse_http_request(recv_buf, n, method, path)) {
                    handle_request(exp, client_fd, method, path);
                }
            }
        }

        close_socket(client_fd);
        exp->connections_active.fetch_sub(1, std::memory_order_relaxed);
    }
}

// =============================================================================
// PUBLIC API - LIFECYCLE
// =============================================================================

metrics_exporter_t* metrics_exporter_create(const metrics_exporter_config_t* cfg) {
    auto* exp = new metrics_exporter_t();

    if (cfg) {
        exp->cfg = *cfg;
    } else {
        exp->cfg = metrics_exporter_config_default();
    }

    exp->listen_fd = INVALID_SOCK;
    exp->running.store(false, std::memory_order_relaxed);
    exp->health_override_active.store(false, std::memory_order_relaxed);
    exp->n_health_checks = 0;
    exp->n_custom_gauges = 0;
    exp->n_custom_counters = 0;
    exp->health_override_status = HEALTH_OK;
    exp->health_override_message[0] = '\0';
    exp->requests_total.store(0, std::memory_order_relaxed);
    exp->requests_metrics.store(0, std::memory_order_relaxed);
    exp->requests_health.store(0, std::memory_order_relaxed);
    exp->requests_404.store(0, std::memory_order_relaxed);
    exp->connections_accepted.store(0, std::memory_order_relaxed);
    exp->connections_active.store(0, std::memory_order_relaxed);
    exp->bytes_sent.store(0, std::memory_order_relaxed);
    exp->last_request_cycles.store(0, std::memory_order_relaxed);

    memset(exp->health_checks, 0, sizeof(exp->health_checks));
    memset(exp->custom_gauges, 0, sizeof(exp->custom_gauges));
    memset(exp->custom_counters, 0, sizeof(exp->custom_counters));

    fprintf(stderr, "[metrics_exporter] Created (port %u)\n", exp->cfg.port);
    return exp;
}

int metrics_exporter_start(metrics_exporter_t* exp) {
    if (!exp || exp->running.load()) return 0;

#ifdef _WIN32
    WSADATA wsa;
    if (WSAStartup(MAKEWORD(2, 2), &wsa) != 0) {
        fprintf(stderr, "[metrics_exporter] WSAStartup failed\n");
        return 0;
    }
#endif

    // Create socket
    exp->listen_fd = socket(AF_INET, SOCK_STREAM, 0);
    if (exp->listen_fd == INVALID_SOCK) {
        fprintf(stderr, "[metrics_exporter] socket() failed: %d\n", SOCK_ERRNO);
        return 0;
    }

    set_socket_options(exp->listen_fd);
    set_socket_nonblocking(exp->listen_fd);

    // Bind
    struct sockaddr_in addr;
    memset(&addr, 0, sizeof(addr));
    addr.sin_family = AF_INET;
    addr.sin_port = htons(exp->cfg.port);

    if (inet_pton(AF_INET, exp->cfg.bind_address, &addr.sin_addr) <= 0) {
        addr.sin_addr.s_addr = INADDR_ANY;
    }

    if (bind(exp->listen_fd, (struct sockaddr*)&addr, sizeof(addr)) < 0) {
        fprintf(stderr, "[metrics_exporter] bind() failed: %d\n", SOCK_ERRNO);
        close_socket(exp->listen_fd);
        exp->listen_fd = INVALID_SOCK;
        return 0;
    }

    // Listen
    if (listen(exp->listen_fd, params::health::METRICS_LISTEN_BACKLOG) < 0) {
        fprintf(stderr, "[metrics_exporter] listen() failed: %d\n", SOCK_ERRNO);
        close_socket(exp->listen_fd);
        exp->listen_fd = INVALID_SOCK;
        return 0;
    }

    // Start server thread
    exp->running.store(true);
    exp->server_thread = std::thread(server_loop, exp);

    fprintf(stderr, "[metrics_exporter] Started on %s:%u\n",
            exp->cfg.bind_address, exp->cfg.port);
    return 1;
}

void metrics_exporter_stop(metrics_exporter_t* exp) {
    if (!exp || !exp->running.load()) return;

    exp->running.store(false);

    if (exp->server_thread.joinable()) {
        exp->server_thread.join();
    }

    if (exp->listen_fd != INVALID_SOCK) {
        close_socket(exp->listen_fd);
        exp->listen_fd = INVALID_SOCK;
    }

#ifdef _WIN32
    WSACleanup();
#endif

    fprintf(stderr, "[metrics_exporter] Stopped\n");
}

void metrics_exporter_destroy(metrics_exporter_t* exp) {
    if (!exp) return;
    metrics_exporter_stop(exp);
    delete exp;
}

// =============================================================================
// PUBLIC API - HEALTH CHECK REGISTRATION
// =============================================================================

int metrics_exporter_register_health_check(
    metrics_exporter_t* exp,
    const char* name,
    health_check_fn check_fn,
    void* ctx
) {
    if (!exp || !name || !check_fn) return 0;

    std::lock_guard<std::mutex> lock(exp->health_mutex);

    if (exp->n_health_checks >= MAX_HEALTH_CHECKS) {
        fprintf(stderr, "[metrics_exporter] Max health checks reached\n");
        return 0;
    }

    auto& entry = exp->health_checks[exp->n_health_checks++];
    strncpy(entry.name, name, sizeof(entry.name) - 1);
    entry.name[sizeof(entry.name) - 1] = '\0';
    entry.fn = check_fn;
    entry.ctx = ctx;

    fprintf(stderr, "[metrics_exporter] Registered health check: %s\n", name);
    return 1;
}

// =============================================================================
// PUBLIC API - CUSTOM METRICS
// =============================================================================

int metrics_exporter_register_gauge(
    metrics_exporter_t* exp,
    const char* name,
    const char* help,
    custom_gauge_fn value_fn,
    void* ctx
) {
    if (!exp || !name || !value_fn) return 0;

    std::lock_guard<std::mutex> lock(exp->metrics_mutex);

    if (exp->n_custom_gauges >= MAX_CUSTOM_GAUGES) return 0;

    auto& entry = exp->custom_gauges[exp->n_custom_gauges++];
    strncpy(entry.name, name, sizeof(entry.name) - 1);
    entry.name[sizeof(entry.name) - 1] = '\0';
    strncpy(entry.help, help ? help : "", sizeof(entry.help) - 1);
    entry.help[sizeof(entry.help) - 1] = '\0';
    entry.fn = value_fn;
    entry.ctx = ctx;

    return 1;
}

int metrics_exporter_register_counter(
    metrics_exporter_t* exp,
    const char* name,
    const char* help,
    custom_counter_fn value_fn,
    void* ctx
) {
    if (!exp || !name || !value_fn) return 0;

    std::lock_guard<std::mutex> lock(exp->metrics_mutex);

    if (exp->n_custom_counters >= MAX_CUSTOM_COUNTERS) return 0;

    auto& entry = exp->custom_counters[exp->n_custom_counters++];
    strncpy(entry.name, name, sizeof(entry.name) - 1);
    entry.name[sizeof(entry.name) - 1] = '\0';
    strncpy(entry.help, help ? help : "", sizeof(entry.help) - 1);
    entry.help[sizeof(entry.help) - 1] = '\0';
    entry.fn = value_fn;
    entry.ctx = ctx;

    return 1;
}

// =============================================================================
// PUBLIC API - STATISTICS
// =============================================================================

void metrics_exporter_get_stats(metrics_exporter_t* exp, metrics_exporter_stats_t* out) {
    if (!exp || !out) return;

    out->requests_total = exp->requests_total.load(std::memory_order_relaxed);
    out->requests_metrics = exp->requests_metrics.load(std::memory_order_relaxed);
    out->requests_health = exp->requests_health.load(std::memory_order_relaxed);
    out->requests_404 = exp->requests_404.load(std::memory_order_relaxed);
    out->connections_accepted = exp->connections_accepted.load(std::memory_order_relaxed);
    out->connections_active = exp->connections_active.load(std::memory_order_relaxed);
    out->bytes_sent = exp->bytes_sent.load(std::memory_order_relaxed);
    out->last_request_cycles = exp->last_request_cycles.load(std::memory_order_relaxed);
}

// =============================================================================
// PUBLIC API - HEALTH OVERRIDE
// =============================================================================

void metrics_exporter_set_health_override(
    metrics_exporter_t* exp,
    health_status_t status,
    const char* message
) {
    if (!exp) return;

    exp->health_override_status = status;
    if (message) {
        strncpy(exp->health_override_message, message,
                sizeof(exp->health_override_message) - 1);
        exp->health_override_message[sizeof(exp->health_override_message) - 1] = '\0';
    } else {
        exp->health_override_message[0] = '\0';
    }
    exp->health_override_active.store(true, std::memory_order_release);

    fprintf(stderr, "[metrics_exporter] Health override: %s - %s\n",
            health_status_name(status), message ? message : "");
}

void metrics_exporter_clear_health_override(metrics_exporter_t* exp) {
    if (!exp) return;
    exp->health_override_active.store(false, std::memory_order_release);
    fprintf(stderr, "[metrics_exporter] Health override cleared\n");
}
