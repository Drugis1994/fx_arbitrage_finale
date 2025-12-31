/**
 * hmac_bench.cpp - HMAC Signing Performance Benchmark
 *
 * Compares:
 * 1. Slow path: HMAC() from OpenSSL (allocates per call)
 * 2. Fast path: HmacSha256Signer (EVP_MAC context reuse)
 * 3. Ultra-fast path: UltraFastHmacSha256 (IPAD/OPAD pre-computation)
 *
 * Expected results on Apple Silicon:
 * - Slow path: ~400-600ns
 * - Fast path: ~100-150ns
 * - Ultra-fast: ~60-80ns
 */

#include <cstdio>
#include <cstdint>
#include <chrono>
#include <string>
#include <string_view>

// Include all HMAC implementations
#include "adapters/common/auth/hmac_sha256.h"  // Slow path
#include "adapters/common/auth/hmac_fast.h"    // Fast path
#include "adapters/common/auth/hmac_ultra.h"   // Ultra-fast path
#include "infra/tsc_timer.h"

// Test configuration
constexpr int WARMUP_ITERATIONS = 1000;
constexpr int BENCH_ITERATIONS = 100000;

// Typical order signing payload (Binance format)
constexpr char TEST_KEY[] = "your_api_secret_key_here_32bytes!";
constexpr char TEST_PAYLOAD[] = "apiKey=abc123&newClientOrderId=order_001&quantity=0.001&side=BUY&symbol=BTCUSDT&timestamp=1703123456789&type=MARKET";

// Prevent compiler from optimizing away the result
static volatile char sink;

void escape(const char* p) {
    sink = *p;
}

// =============================================================================
// Benchmark: Slow Path (HMAC() from OpenSSL)
// =============================================================================
uint64_t bench_slow_path() {
    std::string key(TEST_KEY);
    std::string payload(TEST_PAYLOAD);

    // Warmup
    for (int i = 0; i < WARMUP_ITERATIONS; ++i) {
        auto sig = auth::hmac_sha256_hex(key, payload);
        escape(sig.c_str());
    }

    // Benchmark
    uint64_t start = tsc_cycles();
    for (int i = 0; i < BENCH_ITERATIONS; ++i) {
        auto sig = auth::hmac_sha256_hex(key, payload);
        escape(sig.c_str());
    }
    uint64_t end = tsc_cycles();

    return (end - start) / BENCH_ITERATIONS;
}

// =============================================================================
// Benchmark: Fast Path (EVP_MAC context reuse)
// =============================================================================
uint64_t bench_fast_path() {
    std::string_view key(TEST_KEY);
    std::string_view payload(TEST_PAYLOAD);

    // Initialize signer
    auth::HmacSha256Signer signer(key);

    // Warmup
    for (int i = 0; i < WARMUP_ITERATIONS; ++i) {
        auto sig = signer.sign_hex(payload);
        escape(sig.data());
    }

    // Benchmark
    uint64_t start = tsc_cycles();
    for (int i = 0; i < BENCH_ITERATIONS; ++i) {
        auto sig = signer.sign_hex(payload);
        escape(sig.data());
    }
    uint64_t end = tsc_cycles();

    return (end - start) / BENCH_ITERATIONS;
}

// =============================================================================
// Benchmark: EVP Ultra Path (EVP_MAC context reset)
// =============================================================================
uint64_t bench_evp_ultra_path() {
    std::string_view key(TEST_KEY);
    std::string_view payload(TEST_PAYLOAD);

    // Initialize signer with EVP context caching
    auth::UltraFastHmacSha256 signer(key);
    signer.warmup();

    // Warmup
    for (int i = 0; i < WARMUP_ITERATIONS; ++i) {
        auto sig = signer.sign_hex(payload);
        escape(sig.data());
    }

    // Benchmark
    uint64_t start = tsc_cycles();
    for (int i = 0; i < BENCH_ITERATIONS; ++i) {
        auto sig = signer.sign_hex(payload);
        escape(sig.data());
    }
    uint64_t end = tsc_cycles();

    return (end - start) / BENCH_ITERATIONS;
}

// =============================================================================
// Benchmark: True IPAD/OPAD Pre-computation (THE FASTEST)
// =============================================================================
uint64_t bench_true_ipad_opad_path() {
    std::string_view key(TEST_KEY);
    std::string_view payload(TEST_PAYLOAD);

    // Initialize signer with true IPAD/OPAD pre-computation
    auth::TrueIpadOpadHmac signer(key);
    signer.warmup();

    // Warmup
    for (int i = 0; i < WARMUP_ITERATIONS; ++i) {
        auto sig = signer.sign_hex(payload);
        escape(sig.data());
    }

    // Benchmark
    uint64_t start = tsc_cycles();
    for (int i = 0; i < BENCH_ITERATIONS; ++i) {
        auto sig = signer.sign_hex(payload);
        escape(sig.data());
    }
    uint64_t end = tsc_cycles();

    return (end - start) / BENCH_ITERATIONS;
}

// =============================================================================
// Benchmark: Thread-Local Ultra-Fast Path
// =============================================================================
uint64_t bench_ultra_tls_path() {
    std::string_view key(TEST_KEY);
    std::string_view payload(TEST_PAYLOAD);

    // Warmup (also initializes thread-local signer)
    auth::warmup_hmac_ultra(key);
    for (int i = 0; i < WARMUP_ITERATIONS; ++i) {
        auto sig = auth::hmac_sha256_hex_ultra(key, payload);
        escape(sig.data());
    }

    // Benchmark
    uint64_t start = tsc_cycles();
    for (int i = 0; i < BENCH_ITERATIONS; ++i) {
        auto sig = auth::hmac_sha256_hex_ultra(key, payload);
        escape(sig.data());
    }
    uint64_t end = tsc_cycles();

    return (end - start) / BENCH_ITERATIONS;
}

// =============================================================================
// Benchmark: Base64 Output (OKX/KuCoin style)
// =============================================================================
uint64_t bench_ultra_b64_path() {
    std::string_view key(TEST_KEY);
    std::string_view payload(TEST_PAYLOAD);

    // Initialize signer
    auth::UltraFastHmacSha256B64 signer(key);
    signer.warmup();

    // Warmup
    for (int i = 0; i < WARMUP_ITERATIONS; ++i) {
        auto sig = signer.sign_b64(payload);
        escape(sig.data());
    }

    // Benchmark
    uint64_t start = tsc_cycles();
    for (int i = 0; i < BENCH_ITERATIONS; ++i) {
        auto sig = signer.sign_b64(payload);
        escape(sig.data());
    }
    uint64_t end = tsc_cycles();

    return (end - start) / BENCH_ITERATIONS;
}

// =============================================================================
// Main
// =============================================================================
int main() {
    // Initialize TSC timer
    tsc_init();

    printf("=== HMAC-SHA256 Signing Benchmark ===\n");
    printf("Iterations: %d (warmup: %d)\n", BENCH_ITERATIONS, WARMUP_ITERATIONS);
    printf("Payload size: %zu bytes\n\n", sizeof(TEST_PAYLOAD) - 1);

    // Get TSC frequency for ns conversion
    double ns_per_cycle = tsc_ns_per_cycle();
    printf("TSC frequency: %.2f GHz\n\n", tsc_frequency_hz() / 1e9);

    // Run benchmarks
    printf("Running benchmarks...\n\n");

    uint64_t slow_cycles = bench_slow_path();
    uint64_t fast_cycles = bench_fast_path();
    uint64_t evp_ultra_cycles = bench_evp_ultra_path();
    uint64_t true_ipad_cycles = bench_true_ipad_opad_path();
    uint64_t ultra_tls_cycles = bench_ultra_tls_path();
    uint64_t ultra_b64_cycles = bench_ultra_b64_path();

    // Convert to nanoseconds
    double slow_ns = slow_cycles * ns_per_cycle;
    double fast_ns = fast_cycles * ns_per_cycle;
    double evp_ultra_ns = evp_ultra_cycles * ns_per_cycle;
    double true_ipad_ns = true_ipad_cycles * ns_per_cycle;
    double ultra_tls_ns = ultra_tls_cycles * ns_per_cycle;
    double ultra_b64_ns = ultra_b64_cycles * ns_per_cycle;

    // Print results
    printf("Results:\n");
    printf("┌─────────────────────────────┬─────────────┬─────────────┬───────────────┐\n");
    printf("│ Implementation              │ Cycles      │ Latency     │ vs Slow       │\n");
    printf("├─────────────────────────────┼─────────────┼─────────────┼───────────────┤\n");
    printf("│ Slow (HMAC())               │ %8llu    │ %7.1f ns  │ 1.0x          │\n",
           (unsigned long long)slow_cycles, slow_ns);
    printf("│ Fast (EVP_MAC reuse)        │ %8llu    │ %7.1f ns  │ %.1fx faster  │\n",
           (unsigned long long)fast_cycles, fast_ns, slow_ns / fast_ns);
    printf("│ EVP Ultra (ctx reset)       │ %8llu    │ %7.1f ns  │ %.1fx faster  │\n",
           (unsigned long long)evp_ultra_cycles, evp_ultra_ns, slow_ns / evp_ultra_ns);
    printf("│ TRUE IPAD/OPAD ★            │ %8llu    │ %7.1f ns  │ %.1fx faster  │\n",
           (unsigned long long)true_ipad_cycles, true_ipad_ns, slow_ns / true_ipad_ns);
    printf("│ Ultra TLS (thread-local)    │ %8llu    │ %7.1f ns  │ %.1fx faster  │\n",
           (unsigned long long)ultra_tls_cycles, ultra_tls_ns, slow_ns / ultra_tls_ns);
    printf("│ Ultra B64 (OKX/KuCoin)      │ %8llu    │ %7.1f ns  │ %.1fx faster  │\n",
           (unsigned long long)ultra_b64_cycles, ultra_b64_ns, slow_ns / ultra_b64_ns);
    printf("└─────────────────────────────┴─────────────┴─────────────┴───────────────┘\n");

    // Verify correctness
    printf("\nVerifying correctness...\n");
    std::string slow_sig = auth::hmac_sha256_hex(TEST_KEY, TEST_PAYLOAD);

    auth::UltraFastHmacSha256 evp_signer(TEST_KEY);
    std::string evp_sig(evp_signer.sign_hex(TEST_PAYLOAD));

    auth::TrueIpadOpadHmac true_signer(TEST_KEY);
    std::string true_sig(true_signer.sign_hex(TEST_PAYLOAD));

    bool all_match = (slow_sig == evp_sig) && (slow_sig == true_sig);
    if (all_match) {
        printf("✓ All signatures match: %s\n", slow_sig.c_str());
    } else {
        printf("✗ MISMATCH!\n");
        printf("  Slow (reference): %s\n", slow_sig.c_str());
        printf("  EVP Ultra:        %s\n", evp_sig.c_str());
        printf("  TRUE IPAD/OPAD:   %s\n", true_sig.c_str());
        return 1;
    }

    return 0;
}
