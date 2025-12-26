#pragma once

#include <stddef.h>
#include <stdint.h>
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

/**
 * NUMA (Non-Uniform Memory Access) Aware Allocation
 *
 * Purpose: Allocate memory on same NUMA node as thread for optimal access latency
 *
 * Performance Impact:
 * - Local memory access:  ~70ns  (same NUMA node)
 * - Remote memory access: ~140ns (different NUMA node)
 * - Speedup: 2x for memory-intensive operations
 *
 * Platform Support:
 * - Linux: Full NUMA support via libnuma
 * - macOS: Graceful fallback to standard malloc (unified memory)
 * - Windows: Can be added with GetNumaNodeProcessorMask API
 *
 * When NUMA Matters:
 * - Multi-socket servers (2+ CPUs)
 * - Large memory footprint (>1GB per thread)
 * - Frequent memory access in hot path
 *
 * When NUMA Doesn't Matter:
 * - Single-socket systems (most desktops/laptops)
 * - Apple Silicon (unified memory architecture)
 * - Small allocations (<1MB)
 *
 * Critical Rules:
 * 1. Call numa_init() once at startup
 * 2. Pin threads to CPUs BEFORE allocating (affects node detection)
 * 3. Free with numa_free(), not standard free()
 * 4. Check numa_available() before assuming NUMA benefits
 *
 * Example Usage:
 *   numa_init();
 *
 *   if (numa_available()) {
 *       // Pin thread to CPU
 *       cpu_pin_thread(2);
 *
 *       // Allocate on local NUMA node
 *       void *buf = numa_alloc_local(1024 * 1024);  // 1MB
 *
 *       // ... use buffer ...
 *
 *       numa_free(buf, 1024 * 1024);
 *   } else {
 *       // Fall back to standard malloc
 *       void *buf = malloc(1024 * 1024);
 *       free(buf);
 *   }
 */

/**
 * NUMA topology information.
 */
typedef struct {
    int num_nodes;              // Number of NUMA nodes (0 if NUMA disabled)
    int *cpus_per_node;         // CPUs per node (array of size num_nodes)
    int **cpu_to_node_map;      // CPU ID → NUMA node mapping
} numa_topology_t;

/**
 * Initialize NUMA subsystem.
 *
 * Detects NUMA topology and configures allocator.
 * Safe to call multiple times (idempotent).
 *
 * Returns:
 * - 0 on success (NUMA available)
 * - -1 if NUMA not available (will fall back to standard malloc)
 *
 * Platform behavior:
 * - Linux: Detects NUMA via /sys/devices/system/node/
 * - macOS: Returns -1 (unified memory, no NUMA benefit)
 */
int numa_init(void);

/**
 * Check if NUMA is available and beneficial.
 *
 * Returns:
 * - true if NUMA available (multi-node system)
 * - false if not available or single-node (use standard malloc instead)
 */
bool numa_available(void);

/**
 * Get NUMA topology information.
 *
 * Returns:
 * - Pointer to topology structure (read-only)
 * - NULL if NUMA not available
 *
 * Lifetime: Valid until numa_cleanup() or program exit.
 */
const numa_topology_t *numa_get_topology(void);

/**
 * Get NUMA node for current thread.
 *
 * Determines which NUMA node the current thread is running on
 * (based on CPU affinity).
 *
 * Returns:
 * - NUMA node ID (0-based)
 * - -1 if NUMA not available or thread not pinned
 */
int numa_get_current_node(void);

/**
 * Allocate memory on local NUMA node.
 *
 * Allocates memory on same NUMA node as current thread.
 * Falls back to standard malloc if NUMA not available.
 *
 * Args:
 * - size: Bytes to allocate
 *
 * Returns:
 * - Pointer to allocated memory
 * - NULL on failure
 *
 * MUST be freed with numa_free(), not standard free().
 */
void *numa_alloc_local(size_t size);

/**
 * Allocate memory on specific NUMA node.
 *
 * Allocates memory on specified NUMA node regardless of thread affinity.
 * Useful for pre-allocation on specific nodes.
 *
 * Args:
 * - size: Bytes to allocate
 * - node: NUMA node ID (0-based)
 *
 * Returns:
 * - Pointer to allocated memory
 * - NULL on failure or invalid node
 *
 * MUST be freed with numa_free(), not standard free().
 */
void *numa_alloc_on_node(size_t size, int node);

/**
 * Free NUMA-allocated memory.
 *
 * Frees memory allocated by numa_alloc_local() or numa_alloc_on_node().
 *
 * Args:
 * - ptr: Pointer to memory
 * - size: Original allocation size (required for some NUMA APIs)
 *
 * Safe to call with NULL ptr (no-op).
 */
void numa_free(void *ptr, size_t size);

/**
 * Get statistics about NUMA allocations.
 */
typedef struct {
    uint64_t total_allocations;     // Total alloc calls
    uint64_t total_frees;            // Total free calls
    uint64_t bytes_allocated;        // Current allocated bytes
    uint64_t local_allocations;      // Allocs on local node
    uint64_t remote_allocations;     // Allocs on remote node
    uint64_t fallback_allocations;   // Fallback to malloc
} numa_stats_t;

/**
 * Get NUMA allocation statistics.
 *
 * Args:
 * - out: Pointer to stats structure to fill
 */
void numa_get_stats(numa_stats_t *out);

/**
 * Cleanup NUMA subsystem.
 *
 * Frees internal topology structures.
 * Should be called at program exit (optional, OS will clean up anyway).
 */
void numa_cleanup(void);

#ifdef __cplusplus
}
#endif
