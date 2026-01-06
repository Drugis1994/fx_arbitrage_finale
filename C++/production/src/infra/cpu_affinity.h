#pragma once

#include <stdint.h>
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

/**
 * CPU Affinity & Thread Pinning
 *
 * Purpose: Pin threads to specific CPU cores for deterministic latency.
 *
 * Benefits:
 * - Eliminates context switch overhead (1-10μs per switch)
 * - Maximizes L1/L2/L3 cache locality (no cache line migration)
 * - Predictable latency (no random core migration)
 * - Reduces jitter (less OS scheduler interference)
 *
 * Performance Impact:
 * - Without pinning: p99 latency 10-50μs (context switches)
 * - With pinning: p99 latency 2-5μs (stable)
 * - Latency variance: 10x reduction
 *
 * Thread Topology for HFT:
 * - Core 0: Ingestion thread (WebSocket/market data)
 * - Core 1: Engine thread (arbitrage detection)
 * - Core 2: Execution thread (order placement)
 * - Core 3+: Venue-specific threads
 *
 * Critical Rules:
 * 1. Pin EARLY (before heavy computation starts)
 * 2. Pin to PHYSICAL cores (avoid hyperthreads on same core)
 * 3. Reserve cores for system (don't use core 0 for latency-critical work)
 * 4. Check success (pinning may fail due to permissions)
 */

/**
 * CPU affinity info structure.
 */
typedef struct {
    int cpu_id;               // Logical CPU ID (0-based)
    int core_id;              // Physical core ID
    int package_id;           // CPU package/socket ID
    int is_hyperthread;       // 1 if this is a hyperthread, 0 if physical core
    int is_performance_core;  // 1 if P-core (Apple Silicon), 0 if E-core, -1 if unknown
} cpu_info_t;

/**
 * CPU topology (discovered at runtime).
 */
typedef struct {
    int num_cpus;             // Total logical CPUs (includes hyperthreads)
    int num_physical_cores;   // Physical cores only
    int num_packages;         // Number of CPU sockets
    int num_performance_cores; // P-cores (Apple Silicon), 0 if not detected
    int num_efficiency_cores;  // E-cores (Apple Silicon), 0 if not detected
    cpu_info_t *cpus;         // Array of CPU info (size = num_cpus)
} cpu_topology_t;

/**
 * Discover CPU topology.
 *
 * Returns NULL on failure. Caller must free with cpu_topology_free().
 *
 * Platform support:
 * - Linux: /sys/devices/system/cpu/
 * - macOS: sysctl hw.physicalcpu / hw.logicalcpu
 */
cpu_topology_t *cpu_topology_discover(void);

/**
 * Free CPU topology structure.
 */
void cpu_topology_free(cpu_topology_t *topo);

/**
 * Pin current thread to specific CPU core.
 *
 * Returns:
 * - 0 on success
 * - -1 on failure (check errno)
 *
 * Platform support:
 * - Linux: sched_setaffinity()
 * - macOS: thread_policy_set() (limited, best-effort)
 *
 * Example:
 *   if (cpu_pin_thread(2) != 0) {
 *       fprintf(stderr, "Failed to pin to CPU 2: %s\n", strerror(errno));
 *   }
 */
int cpu_pin_thread(int cpu_id);

/**
 * Check if CPU pinning is available on this platform.
 *
 * Returns:
 * - true if supported
 * - false if not supported (e.g., restricted platform)
 */
bool cpu_pinning_supported(void);

/**
 * Get recommended CPU for given thread role.
 *
 * Uses heuristics to suggest optimal CPU placement:
 * - Avoid core 0 (OS uses it heavily)
 * - Prefer physical cores over hyperthreads
 * - Distribute across packages if multi-socket
 *
 * thread_role:
 * - 0: Ingestion thread
 * - 1: Engine thread
 * - 2: Execution thread
 * - 3+: Auxiliary threads
 *
 * Returns:
 * - Recommended CPU ID
 * - -1 if topology unavailable
 */
int cpu_recommend_for_role(const cpu_topology_t *topo, int thread_role);

/**
 * Set global CPU topology (used by library components).
 *
 * Args:
 * - topo: Topology to set (NULL to clear)
 *
 * Thread-safety: Not thread-safe. Call once at startup before creating threads.
 */
void cpu_topology_set_global(cpu_topology_t *topo);

/**
 * Get global CPU topology.
 *
 * Returns:
 * - Global topology pointer (may be NULL if not initialized)
 */
cpu_topology_t *cpu_topology_get_global(void);

/**
 * Set thread QoS hint for Apple Silicon (M1/M2/M3).
 *
 * On Apple Silicon, this requests the scheduler to prefer:
 * - high_performance=true: P-cores (performance cores)
 * - high_performance=false: E-cores (efficiency cores)
 *
 * On other platforms, this is a no-op.
 *
 * Use for latency-critical threads (engine, execution).
 *
 * Returns:
 * - 0 on success or no-op
 * - -1 on failure
 */
int cpu_set_qos_hint(bool high_performance);

/**
 * Pin current thread to optimal core for latency-critical work.
 *
 * Combines:
 * - CPU pinning (cpu_pin_thread)
 * - QoS hints (cpu_set_qos_hint)
 *
 * thread_role: Same as cpu_recommend_for_role()
 *
 * Returns:
 * - Pinned CPU ID on success
 * - -1 on failure
 */
int cpu_pin_latency_critical(int thread_role);

#ifdef __cplusplus
}
#endif
