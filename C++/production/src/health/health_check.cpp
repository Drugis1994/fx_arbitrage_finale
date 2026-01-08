/**
 * health_check.cpp - Health Check Implementation
 */

#include "health_check.h"
#include "metrics.h"
#include "utils/timer.h"
#include "utils/ticks.h"
#include "config/params.h"

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <inttypes.h>
#include <atomic>

#ifdef __APPLE__
#include <mach/mach.h>
#elif defined(__linux__)
#include <unistd.h>
#include <fstream>
#endif

// =============================================================================
// INTERNAL DATA STRUCTURES
// =============================================================================

struct venue_health {
    std::atomic<bool> connected;
    std::atomic<uint64_t> last_quote_cycles;
    std::atomic<uint64_t> last_heartbeat_cycles;
    char name[params::buffers::PAIR_STR_SIZE];
};

struct circuit_breaker_window {
    std::atomic<uint64_t> trip_timestamps[params::health::CB_RING_BUFFER_SIZE];  // Ring buffer of trip times
    std::atomic<size_t> head;
    std::atomic<size_t> count;
};

struct health_checker {
    health_checker_config_t cfg;
    uint64_t quote_stale_threshold_cycles;
    uint64_t heartbeat_stale_threshold_cycles;
    uint64_t circuit_breaker_window_cycles;

    // Venue health
    venue_health venues[HEALTH_MAX_VENUES];
    size_t n_venues;

    // Circuit breaker tracking
    circuit_breaker_window cb_window;

    // State store
    std::atomic<bool> state_store_healthy;

    // Recovery status: 0=not started, 1=in progress, 2=complete, -1=failed
    std::atomic<int> recovery_status;

    // Initialization timestamp
    uint64_t start_cycles;
};

// =============================================================================
// UTILITY
// =============================================================================

static size_t get_memory_usage_bytes() {
#ifdef __APPLE__
    struct mach_task_basic_info info;
    mach_msg_type_number_t size = MACH_TASK_BASIC_INFO_COUNT;
    if (task_info(mach_task_self(), MACH_TASK_BASIC_INFO,
                  (task_info_t)&info, &size) == KERN_SUCCESS) {
        return info.resident_size;
    }
    return 0;
#elif defined(__linux__)
    std::ifstream status("/proc/self/status");
    const char* prefix = "VmRSS:";
    const size_t prefix_len = strlen(prefix);
    std::string line;
    while (std::getline(status, line)) {
        if (line.compare(0, prefix_len, prefix) == 0) {
            size_t kb = 0;
            sscanf(line.c_str() + prefix_len, "%zu", &kb);
            return kb * params::tuning::BYTES_PER_KB;
        }
    }
    return 0;
#else
    return 0;
#endif
}

// =============================================================================
// LIFECYCLE
// =============================================================================

health_checker_t* health_checker_create(const health_checker_config_t* cfg) {
    auto* checker = new health_checker();
    memset(checker, 0, sizeof(*checker));

    if (cfg) {
        checker->cfg = *cfg;
    } else {
        checker->cfg = health_checker_config_default();
    }
    checker->quote_stale_threshold_cycles = ticks_ns_to_cycles(checker->cfg.quote_stale_threshold_ns);
    checker->heartbeat_stale_threshold_cycles = ticks_ns_to_cycles(checker->cfg.heartbeat_stale_threshold_ns);
    checker->circuit_breaker_window_cycles = ticks_ns_to_cycles(checker->cfg.circuit_breaker_window_ns);

    checker->n_venues = checker->cfg.n_venues;
    if (checker->n_venues > HEALTH_MAX_VENUES) {
        checker->n_venues = HEALTH_MAX_VENUES;
    }

    // Initialize venues
    for (size_t i = 0; i < checker->n_venues; i++) {
        checker->venues[i].connected.store(false, std::memory_order_relaxed);
        checker->venues[i].last_quote_cycles.store(0, std::memory_order_relaxed);
        checker->venues[i].last_heartbeat_cycles.store(0, std::memory_order_relaxed);

        const char* name = (checker->cfg.venue_names && checker->cfg.venue_names[i])
                           ? checker->cfg.venue_names[i]
                           : params::health::DEFAULT_VENUE_NAMES[i];
        strncpy(checker->venues[i].name, name, sizeof(checker->venues[i].name) - 1);
    }

    // Initialize circuit breaker window
    checker->cb_window.head.store(0, std::memory_order_relaxed);
    checker->cb_window.count.store(0, std::memory_order_relaxed);

    // Initialize state
    checker->state_store_healthy.store(true, std::memory_order_relaxed);
    checker->recovery_status.store(0, std::memory_order_relaxed);
    checker->start_cycles = ticks_now_cycles();

    fprintf(stderr, "[health_check] Created with %zu venues\n", checker->n_venues);
    return checker;
}

void health_checker_destroy(health_checker_t* checker) {
    if (checker) {
        delete checker;
    }
}

int health_checker_register_all(health_checker_t* checker,
                                metrics_exporter_t* exporter) {
    if (!checker || !exporter) return 0;

    int count = 0;

    if (metrics_exporter_register_health_check(exporter, "venues",
            health_check_venues, checker)) count++;

    if (metrics_exporter_register_health_check(exporter, "data_freshness",
            health_check_data_freshness, checker)) count++;

    if (metrics_exporter_register_health_check(exporter, "circuit_breaker",
            health_check_circuit_breaker, checker)) count++;

    if (metrics_exporter_register_health_check(exporter, "state_store",
            health_check_state_store, checker)) count++;

    if (checker->cfg.max_memory_bytes > 0) {
        if (metrics_exporter_register_health_check(exporter, "memory",
                health_check_memory, checker)) count++;
    }

    if (metrics_exporter_register_health_check(exporter, "recovery",
            health_check_recovery, checker)) count++;

    fprintf(stderr, "[health_check] Registered %d checks with exporter\n", count);
    return count;
}

// =============================================================================
// STATE UPDATE API
// =============================================================================

void health_checker_set_venue_connected(health_checker_t* checker,
                                        int venue_id, bool connected) {
    if (!checker || venue_id < 0 || (size_t)venue_id >= checker->n_venues) return;
    checker->venues[venue_id].connected.store(connected, std::memory_order_relaxed);

    // Update aggregate connected venue gauge
    int connected_count = 0;
    for (size_t i = 0; i < checker->n_venues; ++i) {
        if (checker->venues[i].connected.load(std::memory_order_relaxed)) {
            ++connected_count;
        }
    }
    metrics::set_connected_venues(connected_count);
}

void health_checker_record_quote(health_checker_t* checker, int venue_id) {
    if (!checker || venue_id < 0 || (size_t)venue_id >= checker->n_venues) return;
    checker->venues[venue_id].last_quote_cycles.store(ticks_now_cycles(), std::memory_order_relaxed);
}

void health_checker_record_heartbeat(health_checker_t* checker, int venue_id) {
    if (!checker || venue_id < 0 || (size_t)venue_id >= checker->n_venues) return;
    checker->venues[venue_id].last_heartbeat_cycles.store(ticks_now_cycles(), std::memory_order_relaxed);
}

void health_checker_record_circuit_breaker_trip(health_checker_t* checker) {
    if (!checker) return;

    auto& window = checker->cb_window;
    size_t head = window.head.fetch_add(1, std::memory_order_relaxed) % params::health::CB_RING_BUFFER_SIZE;
    window.trip_timestamps[head].store(ticks_now_cycles(), std::memory_order_relaxed);
    window.count.fetch_add(1, std::memory_order_relaxed);

    // Also update metrics
    metrics_counters()->circuit_breaker_trips.fetch_add(1, std::memory_order_relaxed);
}

void health_checker_set_state_store_healthy(health_checker_t* checker, bool healthy) {
    if (!checker) return;
    checker->state_store_healthy.store(healthy, std::memory_order_relaxed);
}

void health_checker_set_recovery_status(health_checker_t* checker, int status) {
    if (!checker) return;
    checker->recovery_status.store(status, std::memory_order_relaxed);
}

// =============================================================================
// QUERY API
// =============================================================================

int health_checker_connected_venues(health_checker_t* checker) {
    if (!checker) return 0;
    int count = 0;
    for (size_t i = 0; i < checker->n_venues; i++) {
        if (checker->venues[i].connected.load(std::memory_order_relaxed)) {
            count++;
        }
    }
    return count;
}

bool health_checker_venue_connected(health_checker_t* checker, int venue_id) {
    if (!checker || venue_id < 0 || (size_t)venue_id >= checker->n_venues) {
        return false;
    }
    return checker->venues[venue_id].connected.load(std::memory_order_relaxed);
}

uint64_t health_checker_ns_since_quote(health_checker_t* checker, int venue_id) {
    if (!checker || venue_id < 0 || (size_t)venue_id >= checker->n_venues) {
        return UINT64_MAX;
    }
    uint64_t last = checker->venues[venue_id].last_quote_cycles.load(std::memory_order_relaxed);
    if (last == 0) return UINT64_MAX;
    uint64_t now = ticks_now_cycles();
    if (now <= last) return 0;
    return tsc_to_ns(now - last);
}

health_status_t health_checker_status(health_checker_t* checker) {
    if (!checker) return HEALTH_UNHEALTHY;

    health_result_t result;
    health_status_t worst = HEALTH_OK;

    // Check venues
    health_check_venues(checker, &result);
    if (result.status > worst) worst = result.status;

    // Check data freshness
    health_check_data_freshness(checker, &result);
    if (result.status > worst) worst = result.status;

    // Check circuit breaker
    health_check_circuit_breaker(checker, &result);
    if (result.status > worst) worst = result.status;

    // Check state store
    health_check_state_store(checker, &result);
    if (result.status > worst) worst = result.status;

    // Check recovery
    health_check_recovery(checker, &result);
    if (result.status > worst) worst = result.status;

    // Check memory if configured
    if (checker->cfg.max_memory_bytes > 0) {
        health_check_memory(checker, &result);
        if (result.status > worst) worst = result.status;
    }

    return worst;
}

size_t health_checker_report(health_checker_t* checker, char* out_json, size_t capacity) {
    if (!checker || !out_json || capacity == 0) return 0;

    size_t pos = 0;

    #define APPEND(...) do { \
        int n = snprintf(out_json + pos, capacity - pos, __VA_ARGS__); \
        if (n > 0 && (size_t)n < capacity - pos) pos += n; \
    } while(0)

    health_status_t overall = health_checker_status(checker);

    uint64_t now_cycles = ticks_now_cycles();
    uint64_t uptime_ns = (now_cycles > checker->start_cycles)
        ? tsc_to_ns(now_cycles - checker->start_cycles)
        : 0;
    APPEND("{\"status\":\"%s\",\"uptime_ns\":%" PRIu64 ",\"checks\":{",
           health_status_name(overall), uptime_ns);

    // Venues
    APPEND("\"venues\":{\"connected\":%d,\"total\":%zu,\"details\":[",
           health_checker_connected_venues(checker), checker->n_venues);
    for (size_t i = 0; i < checker->n_venues; i++) {
        if (i > 0) APPEND(",");
        APPEND("{\"name\":\"%s\",\"connected\":%s}",
               checker->venues[i].name,
               checker->venues[i].connected.load(std::memory_order_relaxed) ? "true" : "false");
    }
    APPEND("]},");

    // Circuit breaker
    size_t cb_trips = checker->cb_window.count.load(std::memory_order_relaxed);
    APPEND("\"circuit_breaker\":{\"trips\":%zu,\"max\":%" PRIu64 "},",
           cb_trips, checker->cfg.max_circuit_breaker_trips);

    // State store
    APPEND("\"state_store\":{\"healthy\":%s},",
           checker->state_store_healthy.load(std::memory_order_relaxed) ? "true" : "false");

    // Recovery
    int recovery = checker->recovery_status.load(std::memory_order_relaxed);
    const char* recovery_str = (recovery == 0) ? "not_started" :
                               (recovery == 1) ? "in_progress" :
                               (recovery == 2) ? "complete" : "failed";
    APPEND("\"recovery\":{\"status\":\"%s\"}", recovery_str);

    APPEND("}}");

    #undef APPEND
    return pos;
}

// =============================================================================
// INDIVIDUAL CHECK CALLBACKS
// =============================================================================

void health_check_venues(void* ctx, health_result_t* result) {
    auto* checker = static_cast<health_checker_t*>(ctx);
    result->last_check_cycles = ticks_now_cycles();

    if (!checker) {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message), "No health checker");
        return;
    }

    int connected = health_checker_connected_venues(checker);
    size_t min_required = checker->cfg.min_venues_connected;

    if ((size_t)connected >= min_required) {
        result->status = HEALTH_OK;
        snprintf(result->message, sizeof(result->message),
                 "%d/%zu venues connected", connected, checker->n_venues);
    } else if (connected > 0) {
        result->status = HEALTH_DEGRADED;
        snprintf(result->message, sizeof(result->message),
                 "Only %d/%zu venues (need %zu)", connected, checker->n_venues, min_required);
    } else {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message),
                 "No venues connected");
    }
}

void health_check_data_freshness(void* ctx, health_result_t* result) {
    auto* checker = static_cast<health_checker_t*>(ctx);
    result->last_check_cycles = ticks_now_cycles();

    if (!checker) {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message), "No health checker");
        return;
    }

    uint64_t now = ticks_now_cycles();
    uint64_t threshold = checker->quote_stale_threshold_cycles;
    int fresh_count = 0;
    int stale_count = 0;
    int connected_count = 0;

    for (size_t i = 0; i < checker->n_venues; i++) {
        if (!checker->venues[i].connected.load(std::memory_order_relaxed)) {
            continue;
        }
        connected_count++;

        uint64_t last = checker->venues[i].last_quote_cycles.load(std::memory_order_relaxed);
        if (last == 0) {
            stale_count++;
        } else if (now >= last && now - last > threshold) {
            stale_count++;
        } else {
            fresh_count++;
        }
    }

    if (connected_count == 0) {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message), "No connected venues");
    } else if (stale_count == 0) {
        result->status = HEALTH_OK;
        snprintf(result->message, sizeof(result->message),
                 "All %d venues have fresh data", fresh_count);
    } else if (fresh_count > 0) {
        result->status = HEALTH_DEGRADED;
        snprintf(result->message, sizeof(result->message),
                 "%d stale, %d fresh venues", stale_count, fresh_count);
    } else {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message),
                 "All %d connected venues have stale data", connected_count);
    }
}

void health_check_circuit_breaker(void* ctx, health_result_t* result) {
    auto* checker = static_cast<health_checker_t*>(ctx);
    result->last_check_cycles = ticks_now_cycles();

    if (!checker) {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message), "No health checker");
        return;
    }

    // Count trips in window
    uint64_t now = ticks_now_cycles();
    uint64_t window = checker->circuit_breaker_window_cycles;
    size_t recent_trips = 0;

    auto& cb_window = checker->cb_window;
    size_t total = cb_window.count.load(std::memory_order_relaxed);
    size_t check_count = (total < params::health::CB_RING_BUFFER_SIZE) ? total : params::health::CB_RING_BUFFER_SIZE;

    for (size_t i = 0; i < check_count; i++) {
        uint64_t ts = cb_window.trip_timestamps[i].load(std::memory_order_relaxed);
        // Safe subtraction: ensure now >= ts before computing age
        if (ts > 0 && now >= ts && now - ts < window) {
            recent_trips++;
        }
    }

    uint64_t max_trips = checker->cfg.max_circuit_breaker_trips;

    if (recent_trips == 0) {
        result->status = HEALTH_OK;
        snprintf(result->message, sizeof(result->message), "No trips in window");
    } else if (recent_trips < max_trips / params::health::CB_WARN_DIVISOR) {
        result->status = HEALTH_OK;
        snprintf(result->message, sizeof(result->message),
                 "%zu trips (threshold: %" PRIu64 ")", recent_trips, max_trips);
    } else if (recent_trips < max_trips) {
        result->status = HEALTH_DEGRADED;
        snprintf(result->message, sizeof(result->message),
                 "%zu trips approaching limit (%" PRIu64 ")", recent_trips, max_trips);
    } else {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message),
                 "%zu trips exceeded limit (%" PRIu64 ")", recent_trips, max_trips);
    }
}

void health_check_state_store(void* ctx, health_result_t* result) {
    auto* checker = static_cast<health_checker_t*>(ctx);
    result->last_check_cycles = ticks_now_cycles();

    if (!checker) {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message), "No health checker");
        return;
    }

    // Check state store healthy flag
    bool healthy = checker->state_store_healthy.load(std::memory_order_relaxed);

    // Also check WAL entry drops from global metrics
    auto* counters = metrics_counters();
    uint64_t dropped = counters->wal_entries_dropped.load(std::memory_order_relaxed);

    if (healthy && dropped == 0) {
        result->status = HEALTH_OK;
        snprintf(result->message, sizeof(result->message), "WAL healthy");
    } else if (healthy) {
        result->status = HEALTH_DEGRADED;
        snprintf(result->message, sizeof(result->message),
                 "WAL healthy but %" PRIu64 " entries dropped", dropped);
    } else {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message),
                 "WAL unhealthy, %" PRIu64 " entries dropped", dropped);
    }
}

void health_check_memory(void* ctx, health_result_t* result) {
    auto* checker = static_cast<health_checker_t*>(ctx);
    result->last_check_cycles = ticks_now_cycles();

    if (!checker) {
        result->status = HEALTH_OK;
        snprintf(result->message, sizeof(result->message), "Memory check disabled");
        return;
    }

    size_t usage = get_memory_usage_bytes();
    size_t max = checker->cfg.max_memory_bytes;
    size_t critical = checker->cfg.critical_memory_bytes;

    if (max == 0) {
        result->status = HEALTH_OK;
        snprintf(result->message, sizeof(result->message),
                 "Using %zu MB", usage / params::tuning::BYTES_PER_MB);
        return;
    }

    double usage_pct = (static_cast<double>(usage) * params::health::PERCENT_SCALE)
                       / static_cast<double>(max);

    if (critical > 0 && usage >= critical) {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message),
                 "Critical: %zu MB (%.1f%%)", usage / params::tuning::BYTES_PER_MB, usage_pct);
    } else if (usage >= max) {
        result->status = HEALTH_UNHEALTHY;
        snprintf(result->message, sizeof(result->message),
                 "Exceeded: %zu MB (%.1f%%)", usage / params::tuning::BYTES_PER_MB, usage_pct);
    } else if (usage_pct > params::health::MEMORY_WARNING_PCT) {
        result->status = HEALTH_DEGRADED;
        snprintf(result->message, sizeof(result->message),
                 "High: %zu MB (%.1f%%)", usage / params::tuning::BYTES_PER_MB, usage_pct);
    } else {
        result->status = HEALTH_OK;
        snprintf(result->message, sizeof(result->message),
                 "OK: %zu MB (%.1f%%)", usage / params::tuning::BYTES_PER_MB, usage_pct);
    }
}

void health_check_recovery(void* ctx, health_result_t* result) {
    auto* checker = static_cast<health_checker_t*>(ctx);
    result->last_check_cycles = ticks_now_cycles();

    if (!checker) {
        result->status = HEALTH_OK;
        snprintf(result->message, sizeof(result->message), "No recovery check");
        return;
    }

    int status = checker->recovery_status.load(std::memory_order_relaxed);

    switch (status) {
        case 0:  // Not started
            result->status = HEALTH_OK;
            snprintf(result->message, sizeof(result->message), "Recovery not needed");
            break;
        case 1:  // In progress
            result->status = HEALTH_DEGRADED;
            snprintf(result->message, sizeof(result->message), "Recovery in progress");
            break;
        case 2:  // Complete
            result->status = HEALTH_OK;
            snprintf(result->message, sizeof(result->message), "Recovery complete");
            break;
        case -1:  // Failed
        default:
            result->status = HEALTH_UNHEALTHY;
            snprintf(result->message, sizeof(result->message), "Recovery failed");
            break;
    }
}
