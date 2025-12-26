#include "cpu_affinity.h"
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <errno.h>

// Global CPU topology (shared across library)
static cpu_topology_t *g_cpu_topology = NULL;

// Platform-specific includes
#ifdef __linux__
#include <sched.h>
#include <unistd.h>
#include <sys/sysinfo.h>
#include <dirent.h>
#elif defined(__APPLE__)
#include <sys/sysctl.h>
#include <sys/types.h>
#include <sys/qos.h>  // QoS classes for Apple Silicon P-core preference
#include <mach/thread_policy.h>
#include <mach/thread_act.h>
#include <pthread.h>
#endif

// ============================================================================
// TOPOLOGY DISCOVERY
// ============================================================================

#ifdef __linux__

cpu_topology_t *cpu_topology_discover(void) {
    cpu_topology_t *topo = (cpu_topology_t *)calloc(1, sizeof(*topo));
    if (!topo) return NULL;

    // Get number of CPUs
    topo->num_cpus = get_nprocs();
    if (topo->num_cpus <= 0) {
        free(topo);
        return NULL;
    }

    // Allocate CPU info array
    topo->cpus = (cpu_info_t *)calloc(topo->num_cpus, sizeof(cpu_info_t));
    if (!topo->cpus) {
        free(topo);
        return NULL;
    }

    // Read topology from /sys/devices/system/cpu/
    int physical_cores = 0;
    int packages = 0;

    for (int cpu = 0; cpu < topo->num_cpus; cpu++) {
        topo->cpus[cpu].cpu_id = cpu;

        // Read core ID
        char path[256];
        snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu%d/topology/core_id", cpu);
        FILE *f = fopen(path, "r");
        if (f) {
            fscanf(f, "%d", &topo->cpus[cpu].core_id);
            fclose(f);
        }

        // Read package/socket ID
        snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu%d/topology/physical_package_id", cpu);
        f = fopen(path, "r");
        if (f) {
            fscanf(f, "%d", &topo->cpus[cpu].package_id);
            if (topo->cpus[cpu].package_id + 1 > packages) {
                packages = topo->cpus[cpu].package_id + 1;
            }
            fclose(f);
        }

        // Read thread siblings to detect hyperthreading
        snprintf(path, sizeof(path), "/sys/devices/system/cpu/cpu%d/topology/thread_siblings_list", cpu);
        f = fopen(path, "r");
        if (f) {
            char siblings[256];
            if (fgets(siblings, sizeof(siblings), f)) {
                // If first sibling ID < current CPU ID, this is a hyperthread
                int first_sibling;
                sscanf(siblings, "%d", &first_sibling);
                topo->cpus[cpu].is_hyperthread = (first_sibling < cpu) ? 1 : 0;
                if (!topo->cpus[cpu].is_hyperthread) {
                    physical_cores++;
                }
            }
            fclose(f);
        }
    }

    topo->num_physical_cores = physical_cores;
    topo->num_packages = packages;

    return topo;
}

#elif defined(__APPLE__)

cpu_topology_t *cpu_topology_discover(void) {
    cpu_topology_t *topo = (cpu_topology_t *)calloc(1, sizeof(*topo));
    if (!topo) return NULL;

    // Get number of logical CPUs
    size_t len = sizeof(int);
    if (sysctlbyname("hw.logicalcpu", &topo->num_cpus, &len, NULL, 0) != 0) {
        free(topo);
        return NULL;
    }

    // Get number of physical cores
    if (sysctlbyname("hw.physicalcpu", &topo->num_physical_cores, &len, NULL, 0) != 0) {
        topo->num_physical_cores = topo->num_cpus;
    }

    topo->num_packages = 1;  // macOS doesn't expose this easily

    // Allocate CPU info array
    topo->cpus = (cpu_info_t *)calloc(topo->num_cpus, sizeof(cpu_info_t));
    if (!topo->cpus) {
        free(topo);
        return NULL;
    }

    // Simple heuristic: first N CPUs are physical, rest are hyperthreads
    for (int cpu = 0; cpu < topo->num_cpus; cpu++) {
        topo->cpus[cpu].cpu_id = cpu;
        topo->cpus[cpu].core_id = cpu % topo->num_physical_cores;
        topo->cpus[cpu].package_id = 0;
        topo->cpus[cpu].is_hyperthread = (cpu >= topo->num_physical_cores) ? 1 : 0;
    }

    return topo;
}

#else

cpu_topology_t *cpu_topology_discover(void) {
    errno = ENOSYS;
    return NULL;
}

#endif

void cpu_topology_free(cpu_topology_t *topo) {
    if (!topo) return;
    free(topo->cpus);
    free(topo);
}

// ============================================================================
// THREAD PINNING
// ============================================================================

#ifdef __linux__

int cpu_pin_thread(int cpu_id) {
    cpu_set_t cpuset;
    CPU_ZERO(&cpuset);
    CPU_SET(cpu_id, &cpuset);

    return sched_setaffinity(0, sizeof(cpuset), &cpuset);
}

bool cpu_pinning_supported(void) {
    return true;
}

#elif defined(__APPLE__)

int cpu_pin_thread(int cpu_id) {
    // macOS thread affinity is advisory and limited
    // Use thread_policy_set with THREAD_AFFINITY_POLICY

    thread_affinity_policy_data_t policy = {cpu_id};
    thread_port_t thread = pthread_mach_thread_np(pthread_self());

    kern_return_t result = thread_policy_set(
        thread,
        THREAD_AFFINITY_POLICY,
        (thread_policy_t)&policy,
        THREAD_AFFINITY_POLICY_COUNT);

    return (result == KERN_SUCCESS) ? 0 : -1;
}

bool cpu_pinning_supported(void) {
    // Supported but limited (advisory only)
    return true;
}

#else

int cpu_pin_thread(int cpu_id) {
    (void)cpu_id;
    errno = ENOSYS;
    return -1;
}

bool cpu_pinning_supported(void) {
    return false;
}

#endif

// ============================================================================
// TOPOLOGY-AWARE RECOMMENDATIONS
// ============================================================================

int cpu_recommend_for_role(const cpu_topology_t *topo, int thread_role) {
    if (!topo || topo->num_cpus == 0) {
        return -1;
    }

    // Find physical cores only (avoid hyperthreads)
    int *physical_cpus = (int *)malloc(topo->num_cpus * sizeof(int));
    if (!physical_cpus) return -1;

    int num_physical = 0;
    for (int i = 0; i < topo->num_cpus; i++) {
        if (!topo->cpus[i].is_hyperthread) {
            physical_cpus[num_physical++] = topo->cpus[i].cpu_id;
        }
    }

    if (num_physical == 0) {
        free(physical_cpus);
        return -1;
    }

    // Strategy: Avoid CPU 0 (OS uses it), distribute others
    int recommended;

    switch (thread_role) {
    case 0:  // Ingestion thread - needs CPU 1 (close to CPU 0 for network interrupts)
        recommended = (num_physical > 1) ? physical_cpus[1] : physical_cpus[0];
        break;

    case 1:  // Engine thread - needs CPU 2 (dedicated for computation)
        recommended = (num_physical > 2) ? physical_cpus[2] : physical_cpus[0];
        break;

    case 2:  // Execution thread - needs CPU 3 (separate from engine)
        recommended = (num_physical > 3) ? physical_cpus[3] : physical_cpus[0];
        break;

    default:  // Auxiliary threads - round-robin on remaining CPUs
        int idx = 4 + (thread_role - 3);
        recommended = physical_cpus[idx % num_physical];
        break;
    }

    free(physical_cpus);
    return recommended;
}

// ============================================================================
// GLOBAL TOPOLOGY MANAGEMENT
// ============================================================================

void cpu_topology_set_global(cpu_topology_t *topo) {
    g_cpu_topology = topo;
}

cpu_topology_t *cpu_topology_get_global(void) {
    return g_cpu_topology;
}

// ============================================================================
// QOS HINTS (Apple Silicon)
// ============================================================================

#ifdef __APPLE__

int cpu_set_qos_hint(bool high_performance) {
    // Use pthread_set_qos_class_self_np for Apple Silicon P-core preference
    // QOS_CLASS_USER_INTERACTIVE: Highest priority, prefers P-cores
    // QOS_CLASS_BACKGROUND: Lowest priority, prefers E-cores

    qos_class_t qos = high_performance ? QOS_CLASS_USER_INTERACTIVE : QOS_CLASS_BACKGROUND;
    int ret = pthread_set_qos_class_self_np(qos, 0);
    return (ret == 0) ? 0 : -1;
}

#else

int cpu_set_qos_hint(bool /*high_performance*/) {
    // No-op on non-Apple platforms
    return 0;
}

#endif

// ============================================================================
// COMBINED LATENCY-CRITICAL PINNING
// ============================================================================

int cpu_pin_latency_critical(int thread_role) {
    // Set QoS hint first (for Apple Silicon)
    cpu_set_qos_hint(true);

    // Get global topology
    cpu_topology_t *topo = cpu_topology_get_global();
    if (!topo) {
        return -1;
    }

    // Get recommended CPU for this role
    int cpu_id = cpu_recommend_for_role(topo, thread_role);
    if (cpu_id < 0) {
        return -1;
    }

    // Pin to the recommended CPU
    if (cpu_pin_thread(cpu_id) != 0) {
        return -1;
    }

    return cpu_id;
}
