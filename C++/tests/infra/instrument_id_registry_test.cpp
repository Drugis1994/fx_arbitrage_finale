#include "instrument_id_registry.h"
#include "common/test_framework.h"
#include <assert.h>
#include <string.h>

// Use rdtsc from test_framework.h
#define rdtsc test_rdtsc

// Test 1: Basic register and lookup
static void test_basic_register_lookup(void) {
    instrument_id_registry_t *reg = instrument_id_registry_create();
    assert(reg != NULL);

    // Register some instruments
    instrument_id_t id1 = instrument_id_register(reg, "BTC/USD");
    instrument_id_t id2 = instrument_id_register(reg, "ETH/USD");
    instrument_id_t id3 = instrument_id_register(reg, "BTC/ETH");

    // Should get sequential IDs
    assert(id1 == 0);
    assert(id2 == 1);
    assert(id3 == 2);

    // Lookup should work
    assert(instrument_id_lookup(reg, "BTC/USD") == 0);
    assert(instrument_id_lookup(reg, "ETH/USD") == 1);
    assert(instrument_id_lookup(reg, "BTC/ETH") == 2);

    // Reverse lookup
    assert(strcmp(instrument_id_get_name(reg, 0), "BTC/USD") == 0);
    assert(strcmp(instrument_id_get_name(reg, 1), "ETH/USD") == 0);
    assert(strcmp(instrument_id_get_name(reg, 2), "BTC/ETH") == 0);

    // Count
    assert(instrument_id_count(reg) == 3);

    instrument_id_registry_destroy(reg);
    TEST_PASS("Basic register and lookup");
}

// Test 2: Duplicate registration (should return existing ID)
static void test_duplicate_registration(void) {
    instrument_id_registry_t *reg = instrument_id_registry_create();
    assert(reg != NULL);

    instrument_id_t id1 = instrument_id_register(reg, "BTC/USD");
    instrument_id_t id2 = instrument_id_register(reg, "BTC/USD");  // Duplicate

    assert(id1 == id2);  // Should return same ID
    assert(instrument_id_count(reg) == 1);  // Count should still be 1

    instrument_id_registry_destroy(reg);
    TEST_PASS("Duplicate registration");
}

// Test 3: Lookup failure (instrument not registered)
static void test_lookup_failure(void) {
    instrument_id_registry_t *reg = instrument_id_registry_create();
    assert(reg != NULL);

    instrument_id_register(reg, "BTC/USD");

    // Lookup non-existent instrument
    instrument_id_t id = instrument_id_lookup(reg, "DOGE/USD");
    assert(id == INSTRUMENT_ID_INVALID);

    instrument_id_registry_destroy(reg);
    TEST_PASS("Lookup failure");
}

// Test 4: Reverse lookup with invalid ID
static void test_reverse_lookup_invalid(void) {
    instrument_id_registry_t *reg = instrument_id_registry_create();
    assert(reg != NULL);

    instrument_id_register(reg, "BTC/USD");

    // Invalid IDs
    assert(instrument_id_get_name(reg, -1) == NULL);
    assert(instrument_id_get_name(reg, 999) == NULL);

    instrument_id_registry_destroy(reg);
    TEST_PASS("Reverse lookup with invalid ID");
}

// Test 5: Rehashing (register many instruments)
static void test_rehashing(void) {
    instrument_id_registry_t *reg = instrument_id_registry_create();
    assert(reg != NULL);

    // Register 1000 instruments (will trigger multiple rehashes)
    char instrument[64];
    for (int i = 0; i < 1000; i++) {
        snprintf(instrument, sizeof(instrument), "INST_%d/USD", i);
        instrument_id_t id = instrument_id_register(reg, instrument);
        assert(id == i);
    }

    // Verify all lookups still work
    for (int i = 0; i < 1000; i++) {
        snprintf(instrument, sizeof(instrument), "INST_%d/USD", i);
        instrument_id_t id = instrument_id_lookup(reg, instrument);
        assert(id == i);
    }

    assert(instrument_id_count(reg) == 1000);

    instrument_id_registry_destroy(reg);
    TEST_PASS("Rehashing (1000 instruments)");
}

// Test 6: Reserve capacity
static void test_reserve_capacity(void) {
    instrument_id_registry_t *reg = instrument_id_registry_create();
    assert(reg != NULL);

    // Reserve space for 500 instruments
    int ret = instrument_id_reserve(reg, 500);
    assert(ret == 0);

    size_t capacity_before = instrument_id_capacity(reg);
    assert(capacity_before >= 500);

    // Register 100 instruments (should not require reallocation)
    for (int i = 0; i < 100; i++) {
        char instrument[64];
        snprintf(instrument, sizeof(instrument), "INST_%d", i);
        instrument_id_register(reg, instrument);
    }

    size_t capacity_after = instrument_id_capacity(reg);
    assert(capacity_after == capacity_before);  // No reallocation

    instrument_id_registry_destroy(reg);
    TEST_PASS("Reserve capacity");
}

// Test 7: Statistics tracking
static void test_statistics(void) {
    instrument_id_registry_t *reg = instrument_id_registry_create();
    assert(reg != NULL);

    // Register some instruments
    instrument_id_register(reg, "BTC/USD");
    instrument_id_register(reg, "ETH/USD");

    // Perform lookups
    instrument_id_lookup(reg, "BTC/USD");
    instrument_id_lookup(reg, "ETH/USD");
    instrument_id_lookup(reg, "DOGE/USD");  // Failed lookup

    instrument_id_stats_t stats;
    instrument_id_get_stats(reg, &stats);

    assert(stats.count == 2);
    // instrument_id_register() performs a lookup for duplicates.
    assert(stats.total_lookups == 5);
    assert(stats.failed_lookups == 3);

    TEST_INFO("Hash collisions: %zu", stats.hash_collisions);
    TEST_INFO("Total lookups: %zu", stats.total_lookups);
    TEST_INFO("Failed lookups: %zu", stats.failed_lookups);

    instrument_id_registry_destroy(reg);
    TEST_PASS("Statistics tracking");
}

// Test 8: Performance benchmark (lookup latency)
static void test_performance(void) {
    instrument_id_registry_t *reg = instrument_id_registry_create();
    assert(reg != NULL);

    // Register 1000 instruments
    char instrument[64];
    for (int i = 0; i < 1000; i++) {
        snprintf(instrument, sizeof(instrument), "INST_%d/USD", i);
        instrument_id_register(reg, instrument);
    }

    const int iterations = 100000;

    // Warmup
    for (int i = 0; i < 100; i++) {
        instrument_id_lookup(reg, "INST_500/USD");
    }

    // Benchmark lookup
    uint64_t start = rdtsc();
    for (int i = 0; i < iterations; i++) {
        snprintf(instrument, sizeof(instrument), "INST_%d/USD", i % 1000);
        instrument_id_t id = instrument_id_lookup(reg, instrument);
        (void)id;  // Prevent optimization
    }
    uint64_t end = rdtsc();

    uint64_t cycles_per_lookup = (end - start) / iterations;

    TEST_INFO("Lookup latency: ~%llu cycles (~%.1f ns @ 3GHz)",
              (unsigned long long)cycles_per_lookup,
              cycles_per_lookup / 3.0);

    // Benchmark reverse lookup (ID → name)
    start = rdtsc();
    for (int i = 0; i < iterations; i++) {
        const char *name = instrument_id_get_name(reg, i % 1000);
        (void)name;
    }
    end = rdtsc();

    uint64_t cycles_per_reverse = (end - start) / iterations;

    TEST_INFO("Reverse lookup latency: ~%llu cycles (~%.1f ns @ 3GHz)",
              (unsigned long long)cycles_per_reverse,
              cycles_per_reverse / 3.0);

    if (cycles_per_lookup < 10) {
        TEST_INFO("Performance: EXCELLENT (<3ns target met)");
    } else if (cycles_per_lookup < 30) {
        TEST_INFO("Performance: GOOD (<10ns)");
    } else {
        TEST_INFO("Performance: ACCEPTABLE (~%.1fns)", cycles_per_lookup / 3.0);
    }

    instrument_id_registry_destroy(reg);
    TEST_PASS("Performance benchmark");
}

// Test 9: Edge cases
static void test_edge_cases(void) {
    instrument_id_registry_t *reg = instrument_id_registry_create();
    assert(reg != NULL);

    // NULL instrument
    assert(instrument_id_register(reg, NULL) == INSTRUMENT_ID_INVALID);
    assert(instrument_id_lookup(reg, NULL) == INSTRUMENT_ID_INVALID);

    // Empty string
    assert(instrument_id_register(reg, "") == INSTRUMENT_ID_INVALID);
    assert(instrument_id_lookup(reg, "") == INSTRUMENT_ID_INVALID);

    // Very long instrument name
    char long_name[1000];
    memset(long_name, 'A', sizeof(long_name) - 1);
    long_name[sizeof(long_name) - 1] = '\0';

    instrument_id_t id = instrument_id_register(reg, long_name);
    assert(id != INSTRUMENT_ID_INVALID);
    assert(instrument_id_lookup(reg, long_name) == id);

    instrument_id_registry_destroy(reg);
    TEST_PASS("Edge cases");
}

// Test 10: Case sensitivity
static void test_case_sensitivity(void) {
    instrument_id_registry_t *reg = instrument_id_registry_create();
    assert(reg != NULL);

    instrument_id_t id1 = instrument_id_register(reg, "BTC/USD");
    instrument_id_t id2 = instrument_id_register(reg, "btc/usd");
    instrument_id_t id3 = instrument_id_register(reg, "BTC/usd");

    // Should get different IDs (case-sensitive)
    assert(id1 != id2);
    assert(id1 != id3);
    assert(id2 != id3);

    assert(instrument_id_count(reg) == 3);

    instrument_id_registry_destroy(reg);
    TEST_PASS("Case sensitivity");
}

int main(void) {
    printf("\n");
    printf("========================================\n");
    printf("  Instrument ID Registry Unit Tests\n");
    printf("========================================\n\n");

    test_basic_register_lookup();
    test_duplicate_registration();
    test_lookup_failure();
    test_reverse_lookup_invalid();
    test_rehashing();
    test_reserve_capacity();
    test_statistics();
    test_edge_cases();
    test_case_sensitivity();
    test_performance();

    printf("\n");
    printf(COLOR_GREEN "All tests passed!" COLOR_RESET "\n\n");

    return 0;
}
