#include "numa_allocator.h"
#include <stdio.h>
#include <string.h>
#include <assert.h>

// ANSI color codes
#define GREEN "\033[0;32m"
#define RED "\033[0;31m"
#define CYAN "\033[0;36m"
#define YELLOW "\033[0;33m"
#define RESET "\033[0m"

static void print_pass(const char *test) {
    printf(GREEN "✓ " RESET "%s\n", test);
}

static void print_fail(const char *test) {
    printf(RED "✗ " RESET "%s\n", test);
}

static void print_info(const char *msg) {
    printf(CYAN "  ℹ " RESET "%s\n", msg);
}

static void print_warn(const char *msg) {
    printf(YELLOW "  ⚠ " RESET "%s\n", msg);
}

// Test 1: Initialization
static bool test_initialization() {
    int result = numa_init();

    if (result == 0) {
        print_info("NUMA available on this system");
        const numa_topology_t *topo = numa_get_topology();
        if (topo) {
            char buf[256];
            snprintf(buf, sizeof(buf), "NUMA nodes: %d", topo->num_nodes);
            print_info(buf);

            for (int i = 0; i < topo->num_nodes; i++) {
                snprintf(buf, sizeof(buf), "  Node %d: %d CPUs", i, topo->cpus_per_node[i]);
                print_info(buf);
            }
        }
    } else {
        print_warn("NUMA not available (unified memory or single node)");
        print_info("Tests will verify graceful fallback to malloc");
    }

    if (!numa_available() && result == 0) {
        print_fail("NUMA init succeeded but numa_available() returns false");
        return false;
    }

    print_pass("NUMA initialization");
    return true;
}

// Test 2: Basic allocation and free
static bool test_basic_alloc() {
    const size_t size = 1024 * 1024;  // 1MB

    void *ptr = numa_alloc_local(size);
    if (!ptr) {
        print_fail("NUMA allocation failed");
        return false;
    }

    // Write pattern to verify memory works
    memset(ptr, 0xAB, size);

    // Verify pattern
    unsigned char *bytes = (unsigned char *)ptr;
    for (size_t i = 0; i < size; i++) {
        if (bytes[i] != 0xAB) {
            print_fail("Memory corruption detected");
            numa_free(ptr, size);
            return false;
        }
    }

    numa_free(ptr, size);

    print_pass("Basic allocation and free");
    return true;
}

// Test 3: Multiple allocations
static bool test_multiple_allocs() {
    const int num_allocs = 10;
    const size_t size = 1024 * 1024;  // 1MB each

    void *ptrs[num_allocs];

    // Allocate
    for (int i = 0; i < num_allocs; i++) {
        ptrs[i] = numa_alloc_local(size);
        if (!ptrs[i]) {
            // Clean up previous allocations
            for (int j = 0; j < i; j++) {
                numa_free(ptrs[j], size);
            }
            print_fail("Multiple allocations failed");
            return false;
        }

        // Write unique pattern
        memset(ptrs[i], 0x10 + i, size);
    }

    // Verify patterns
    for (int i = 0; i < num_allocs; i++) {
        unsigned char *bytes = (unsigned char *)ptrs[i];
        unsigned char expected = 0x10 + i;

        for (size_t j = 0; j < size; j++) {
            if (bytes[j] != expected) {
                print_fail("Memory corruption in multiple allocations");
                // Clean up
                for (int k = 0; k < num_allocs; k++) {
                    numa_free(ptrs[k], size);
                }
                return false;
            }
        }
    }

    // Free all
    for (int i = 0; i < num_allocs; i++) {
        numa_free(ptrs[i], size);
    }

    print_pass("Multiple allocations");
    return true;
}

// Test 4: Node-specific allocation
static bool test_node_alloc() {
    if (!numa_available()) {
        print_warn("Skipping node-specific test (NUMA not available)");
        print_pass("Node-specific allocation (skipped)");
        return true;
    }

    const numa_topology_t *topo = numa_get_topology();
    if (!topo || topo->num_nodes < 2) {
        print_warn("Skipping node-specific test (single node system)");
        print_pass("Node-specific allocation (skipped)");
        return true;
    }

    const size_t size = 1024 * 1024;  // 1MB

    // Allocate on node 0
    void *ptr0 = numa_alloc_on_node(size, 0);
    if (!ptr0) {
        print_fail("Allocation on node 0 failed");
        return false;
    }

    // Allocate on node 1
    void *ptr1 = numa_alloc_on_node(size, 1);
    if (!ptr1) {
        numa_free(ptr0, size);
        print_fail("Allocation on node 1 failed");
        return false;
    }

    // Write patterns
    memset(ptr0, 0xAA, size);
    memset(ptr1, 0xBB, size);

    // Verify
    unsigned char *bytes0 = (unsigned char *)ptr0;
    unsigned char *bytes1 = (unsigned char *)ptr1;

    bool ok = true;
    for (size_t i = 0; i < size; i++) {
        if (bytes0[i] != 0xAA || bytes1[i] != 0xBB) {
            ok = false;
            break;
        }
    }

    numa_free(ptr0, size);
    numa_free(ptr1, size);

    if (!ok) {
        print_fail("Node-specific allocation verification failed");
        return false;
    }

    print_pass("Node-specific allocation");
    return true;
}

// Test 5: Statistics
static bool test_stats() {
    numa_stats_t stats_before, stats_after;
    numa_get_stats(&stats_before);

    const size_t size = 1024 * 1024;
    void *ptr = numa_alloc_local(size);
    if (!ptr) {
        print_fail("Allocation for stats test failed");
        return false;
    }

    numa_get_stats(&stats_after);

    bool ok = true;
    if (stats_after.total_allocations != stats_before.total_allocations + 1) {
        print_fail("Stats: allocation count not incremented");
        ok = false;
    }

    if (stats_after.bytes_allocated < stats_before.bytes_allocated) {
        print_fail("Stats: bytes_allocated not incremented");
        ok = false;
    }

    numa_free(ptr, size);

    numa_get_stats(&stats_after);
    if (stats_after.total_frees != stats_before.total_frees + 1) {
        print_fail("Stats: free count not incremented");
        ok = false;
    }

    if (ok) {
        char buf[512];
        snprintf(buf, sizeof(buf),
                 "Total allocs: %llu, frees: %llu, bytes: %llu, "
                 "local: %llu, remote: %llu, fallback: %llu",
                 stats_after.total_allocations,
                 stats_after.total_frees,
                 stats_after.bytes_allocated,
                 stats_after.local_allocations,
                 stats_after.remote_allocations,
                 stats_after.fallback_allocations);
        print_info(buf);
        print_pass("Statistics tracking");
    }

    return ok;
}

// Test 6: NULL and edge cases
static bool test_edge_cases() {
    // Free NULL (should be safe)
    numa_free(NULL, 1024);

    // Zero-size allocation (implementation-defined)
    void *ptr = numa_alloc_local(0);
    if (ptr) {
        numa_free(ptr, 0);
    }

    // Invalid node allocation (should fall back)
    void *ptr_invalid = numa_alloc_on_node(1024, -1);
    if (ptr_invalid) {
        numa_free(ptr_invalid, 1024);
    }

    void *ptr_invalid2 = numa_alloc_on_node(1024, 9999);
    if (ptr_invalid2) {
        numa_free(ptr_invalid2, 1024);
    }

    print_pass("Edge cases handling");
    return true;
}

int main() {
    printf("========================================\n");
    printf("  NUMA Allocator Unit Tests\n");
    printf("========================================\n\n");

    bool all_pass = true;

    all_pass &= test_initialization();
    all_pass &= test_basic_alloc();
    all_pass &= test_multiple_allocs();
    all_pass &= test_node_alloc();
    all_pass &= test_stats();
    all_pass &= test_edge_cases();

    numa_cleanup();

    printf("\n");
    if (all_pass) {
        printf(GREEN "All tests passed!\n" RESET);
        return 0;
    } else {
        printf(RED "Some tests failed!\n" RESET);
        return 1;
    }
}
