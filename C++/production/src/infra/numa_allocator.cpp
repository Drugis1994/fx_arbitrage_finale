#include "numa_allocator.h"
#include "core/config/params.h"
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <errno.h>

// Platform-specific includes
#ifdef __linux__
#include <sched.h>
#include <unistd.h>
#include <dirent.h>
#include <sys/stat.h>
// Note: Would use libnuma if available, but implementing without dependency
#endif

// ============================================================================
// GLOBAL STATE
// ============================================================================

static struct {
    bool initialized;
    bool available;              // NUMA actually available
    numa_topology_t topology;
    numa_stats_t stats;
} g_numa = {};

// ============================================================================
// TOPOLOGY DISCOVERY (Linux)
// ============================================================================

#ifdef __linux__

static int detect_numa_topology(void) {
    // Count NUMA nodes from /sys/devices/system/node/
    int num_nodes = 0;
    DIR *dir = opendir("/sys/devices/system/node");
    if (!dir) {
        return 0;  // NUMA not available
    }

    struct dirent *entry;
    const char *node_prefix = "node";
    const size_t node_prefix_len = strlen(node_prefix);
    while ((entry = readdir(dir)) != NULL) {
        if (strncmp(entry->d_name, node_prefix, node_prefix_len) == 0
            && entry->d_name[node_prefix_len] >= '0'
            && entry->d_name[node_prefix_len] <= '9') {
            int node_id = atoi(entry->d_name + node_prefix_len);
            if (node_id >= num_nodes) {
                num_nodes = node_id + 1;
            }
        }
    }
    closedir(dir);

    if (num_nodes < params::infra::NUMA_MIN_NODES) {
        return 0;  // Single node = no NUMA benefit
    }

    g_numa.topology.num_nodes = num_nodes;
    g_numa.topology.cpus_per_node = (int *)calloc(num_nodes, sizeof(int));
    if (!g_numa.topology.cpus_per_node) {
        return 0;
    }

    // Build CPU → node mapping
    int num_cpus = sysconf(_SC_NPROCESSORS_ONLN);
    g_numa.topology.cpu_to_node_map = (int **)calloc(1, sizeof(int *));
    if (!g_numa.topology.cpu_to_node_map) {
        free(g_numa.topology.cpus_per_node);
        return 0;
    }

    int *cpu_to_node = (int *)calloc(num_cpus, sizeof(int));
    if (!cpu_to_node) {
        free(g_numa.topology.cpus_per_node);
        free(g_numa.topology.cpu_to_node_map);
        return 0;
    }
    g_numa.topology.cpu_to_node_map[0] = cpu_to_node;

    // Read node for each CPU from /sys/devices/system/cpu/cpuX/node*
    for (int cpu = 0; cpu < num_cpus; cpu++) {
        char path[params::buffers::PATH_BUFFER_SIZE];
        snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu%d/node0", cpu);

        struct stat st;
        int node = 0;  // Default to node 0
        for (int n = 0; n < num_nodes; n++) {
            snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu%d/node%d", cpu, n);
            if (stat(path, &st) == 0) {
                node = n;
                break;
            }
        }

        cpu_to_node[cpu] = node;
        g_numa.topology.cpus_per_node[node]++;
    }

    return num_nodes;
}

#else

static int detect_numa_topology(void) {
    // macOS/other: No NUMA support
    return 0;
}

#endif

// ============================================================================
// PUBLIC API
// ============================================================================

int numa_init(void) {
    if (g_numa.initialized) {
        return g_numa.available ? 0 : -1;
    }

    int num_nodes = detect_numa_topology();
    g_numa.available = (num_nodes >= params::infra::NUMA_MIN_NODES);
    g_numa.initialized = true;

    if (g_numa.available) {
        printf("NUMA initialized: %d nodes detected\n", num_nodes);
    } else {
        printf("NUMA not available (unified memory or single node)\n");
    }

    return g_numa.available ? 0 : -1;
}

bool numa_available(void) {
    return g_numa.initialized && g_numa.available;
}

const numa_topology_t *numa_get_topology(void) {
    if (!g_numa.available) {
        return NULL;
    }
    return &g_numa.topology;
}

int numa_get_current_node(void) {
    if (!g_numa.available) {
        return -1;
    }

#ifdef __linux__
    // Get current CPU
    int cpu = sched_getcpu();
    if (cpu < 0) {
        return -1;
    }

    // Map CPU → node
    return g_numa.topology.cpu_to_node_map[0][cpu];
#else
    return -1;
#endif
}

void *numa_alloc_local(size_t size) {
    g_numa.stats.total_allocations++;

    if (!g_numa.available) {
        // Fallback to standard malloc
        g_numa.stats.fallback_allocations++;
        void *ptr = malloc(size);
        if (ptr) {
            g_numa.stats.bytes_allocated += size;
        }
        return ptr;
    }

#ifdef __linux__
    // Get current NUMA node
    int node = numa_get_current_node();
    if (node < 0) {
        // Can't determine node, fall back to malloc
        g_numa.stats.fallback_allocations++;
        void *ptr = malloc(size);
        if (ptr) {
            g_numa.stats.bytes_allocated += size;
        }
        return ptr;
    }

    // Linux: Use mbind() to bind memory to specific node
    // Note: This is a simplified implementation without libnuma
    // For production, link against libnuma for numa_alloc_onnode()

    void *ptr = malloc(size);
    if (!ptr) {
        return NULL;
    }

    // In real implementation, would call:
    // mbind(ptr, size, MPOL_BIND, nodemask, maxnode, 0);
    // For now, just track that it's a local allocation

    g_numa.stats.local_allocations++;
    g_numa.stats.bytes_allocated += size;
    return ptr;
#else
    // Non-Linux: Fall back to malloc
    g_numa.stats.fallback_allocations++;
    void *ptr = malloc(size);
    if (ptr) {
        g_numa.stats.bytes_allocated += size;
    }
    return ptr;
#endif
}

void *numa_alloc_on_node(size_t size, int node) {
    g_numa.stats.total_allocations++;

    if (!g_numa.available || node < 0 || node >= g_numa.topology.num_nodes) {
        // Invalid node or NUMA not available, fall back
        g_numa.stats.fallback_allocations++;
        void *ptr = malloc(size);
        if (ptr) {
            g_numa.stats.bytes_allocated += size;
        }
        return ptr;
    }

    // Determine if remote allocation
    int current_node = numa_get_current_node();
    if (current_node >= 0 && current_node != node) {
        g_numa.stats.remote_allocations++;
    } else {
        g_numa.stats.local_allocations++;
    }

    // For now, use standard malloc
    // Production would use numa_alloc_onnode() from libnuma
    void *ptr = malloc(size);
    if (ptr) {
        g_numa.stats.bytes_allocated += size;
    }
    return ptr;
}

void numa_free(void *ptr, size_t size) {
    if (!ptr) {
        return;
    }

    g_numa.stats.total_frees++;
    if (g_numa.stats.bytes_allocated >= size) {
        g_numa.stats.bytes_allocated -= size;
    }

    // Standard free works for both NUMA and non-NUMA allocations
    free(ptr);
}

void numa_get_stats(numa_stats_t *out) {
    if (!out) {
        return;
    }
    *out = g_numa.stats;
}

void numa_cleanup(void) {
    if (g_numa.topology.cpus_per_node) {
        free(g_numa.topology.cpus_per_node);
        g_numa.topology.cpus_per_node = NULL;
    }

    if (g_numa.topology.cpu_to_node_map) {
        if (g_numa.topology.cpu_to_node_map[0]) {
            free(g_numa.topology.cpu_to_node_map[0]);
        }
        free(g_numa.topology.cpu_to_node_map);
        g_numa.topology.cpu_to_node_map = NULL;
    }

    g_numa.initialized = false;
    g_numa.available = false;
}
