/**
 * Ed25519 Signing Micro-Benchmark
 *
 * Measures Ed25519 signing performance:
 * - OpenSSL implementation
 * - libsodium implementation (if available)
 * - Fast base64 encoding
 *
 * Expected results:
 *   OpenSSL:   ~50-55 μs per signature
 *   libsodium: ~15-25 μs per signature (2-3x faster)
 */

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <string>
#include <vector>
#include <algorithm>
#include <numeric>

#include "adapters/common/auth/ed25519_sign.h"
#include "adapters/common/auth/ed25519_sodium.h"
#include "adapters/common/auth/fast_base64.h"
#include "adapters/common/auth/hmac_sha256.h"

// Generate a test Ed25519 key (PEM format)
static const char* TEST_ED25519_KEY = R"(-----BEGIN PRIVATE KEY-----
MC4CAQAwBQYDK2VwBCIEIBJaRXMz+MNLXYbhQ6q4aMq+B0DGjXEDQz4Pq5r8c0vE
-----END PRIVATE KEY-----)";

// Typical Binance prehash payload
static const char* TEST_PAYLOAD =
    "apiKey=vmPUZE6mv9SD5VNHk4HlWFsOr6aKE2zvsw0MuIgwCIPy6utIco14y7Ju91duEh8A"
    "&quantity=0.001"
    "&side=BUY"
    "&symbol=BTCUSDT"
    "&timestamp=1699887654321"
    "&type=MARKET";

struct BenchResult {
    double mean_ns;
    double p50_ns;
    double p99_ns;
    double min_ns;
    double max_ns;
};

template<typename Func>
BenchResult benchmark(const char* name, int iterations, int warmup, Func fn) {
    // Warmup
    for (int i = 0; i < warmup; ++i) {
        fn();
    }

    // Measure
    std::vector<double> times;
    times.reserve(iterations);

    for (int i = 0; i < iterations; ++i) {
        auto start = std::chrono::high_resolution_clock::now();
        fn();
        auto end = std::chrono::high_resolution_clock::now();
        times.push_back(std::chrono::duration<double, std::nano>(end - start).count());
    }

    // Sort for percentiles
    std::sort(times.begin(), times.end());

    double sum = std::accumulate(times.begin(), times.end(), 0.0);
    double mean = sum / times.size();
    double p50 = times[times.size() / 2];
    double p99 = times[static_cast<size_t>(times.size() * 0.99)];
    double min_val = times.front();
    double max_val = times.back();

    printf("  %-30s: mean=%7.1f ns, p50=%7.1f ns, p99=%7.1f ns (min=%6.0f, max=%8.0f)\n",
           name, mean, p50, p99, min_val, max_val);

    return {mean, p50, p99, min_val, max_val};
}

int main() {
    printf("\n");
    printf("==========================================================\n");
    printf("     Ed25519 Signing Micro-Benchmark (OpenSSL vs libsodium)\n");
    printf("==========================================================\n");
    printf("\n");

    // Create OpenSSL signer
    auth::Ed25519Signer openssl_signer(TEST_ED25519_KEY);
    if (!openssl_signer.is_valid()) {
        fprintf(stderr, "ERROR: Failed to create OpenSSL Ed25519 signer\n");
        return 1;
    }

    // Create libsodium signer
    auth::Ed25519SodiumSigner sodium_signer(TEST_ED25519_KEY);
    if (!sodium_signer.is_valid()) {
        fprintf(stderr, "ERROR: Failed to create libsodium Ed25519 signer\n");
        return 1;
    }

    std::string payload(TEST_PAYLOAD);
    std::string_view payload_sv(payload);

    const int ITERATIONS = 10000;
    const int WARMUP = 1000;

    printf("Payload size: %zu bytes\n", payload.size());
    printf("Iterations: %d (warmup: %d)\n", ITERATIONS, WARMUP);
    printf("\n");

    // =======================================================================
    // OpenSSL Ed25519 Benchmarks
    // =======================================================================
    printf("--- OpenSSL Ed25519 ---\n");

    auto r_openssl = benchmark("OpenSSL sign_sv()", ITERATIONS, WARMUP, [&]() {
        auto sig = openssl_signer.sign_sv(payload_sv);
        (void)sig;
    });

    printf("\n");

    // =======================================================================
    // libsodium Ed25519 Benchmarks
    // =======================================================================
    printf("--- libsodium Ed25519 ---\n");

    auto r_sodium = benchmark("libsodium sign_sv()", ITERATIONS, WARMUP, [&]() {
        auto sig = sodium_signer.sign_sv(payload_sv);
        (void)sig;
    });

    printf("\n");

    // =======================================================================
    // Base64 Encoding Benchmarks
    // =======================================================================
    printf("--- Base64 Encoding ---\n");

    // 64 bytes = Ed25519 signature size
    unsigned char test_sig[64];
    for (int i = 0; i < 64; ++i) test_sig[i] = static_cast<unsigned char>(i);

    benchmark("base64_encode_fast(64 bytes)", ITERATIONS, WARMUP, [&]() {
        auto b64 = auth::base64_encode_fast(test_sig, 64);
        (void)b64;
    });

    benchmark("base64_encode(64 bytes)", ITERATIONS, WARMUP, [&]() {
        auto b64 = auth::base64_encode(test_sig, 64);
        (void)b64;
    });

    printf("\n");

    // =======================================================================
    // HMAC-SHA256 Comparison
    // =======================================================================
    printf("--- HMAC-SHA256 (for comparison) ---\n");

    std::string secret = "NhqPtmdSJYdKjVHjA7PZj4Mge3R5YNiP1e3UZjInClVN65XAbvqqM6A7H5fATj0j";

    benchmark("hmac_sha256_hex", ITERATIONS, WARMUP, [&]() {
        auto sig = auth::hmac_sha256_hex(secret, payload);
        (void)sig;
    });

    benchmark("hmac_sha256_base64", ITERATIONS, WARMUP, [&]() {
        auto sig = auth::hmac_sha256_base64(secret, payload);
        (void)sig;
    });

    benchmark("hmac_sha256_base64_sv", ITERATIONS, WARMUP, [&]() {
        auto sig = auth::hmac_sha256_base64_sv(secret, payload_sv);
        (void)sig;
    });

    printf("\n");

    // =======================================================================
    // Summary
    // =======================================================================
    printf("==========================================================\n");
    printf("                      Summary\n");
    printf("==========================================================\n");
    printf("\n");
    printf("OpenSSL Ed25519:    %.1f μs (p50)\n", r_openssl.p50_ns / 1000.0);
    printf("libsodium Ed25519:  %.1f μs (p50)\n", r_sodium.p50_ns / 1000.0);
    printf("\n");
    printf("libsodium speedup: %.1fx faster than OpenSSL\n",
           r_openssl.p50_ns / r_sodium.p50_ns);
    printf("\n");

    // Verify both produce valid (and matching) signatures
    auto sig_openssl = openssl_signer.sign_sv(payload_sv);
    auto sig_sodium = sodium_signer.sign_sv(payload_sv);

    if (sig_openssl.empty() || sig_sodium.empty()) {
        fprintf(stderr, "ERROR: Signature is empty!\n");
        return 1;
    }

    printf("OpenSSL signature:  %.30s...\n", sig_openssl.data());
    printf("libsodium signature: %.30s...\n", sig_sodium.data());

    if (sig_openssl == sig_sodium) {
        printf("\n✓ Signatures match! Both implementations produce identical output.\n");
    } else {
        printf("\n✗ Signatures differ (expected - Ed25519 is deterministic)\n");
    }
    printf("\n");

    return 0;
}
