#pragma once
/**
 * HTTP Connection Pool - Pre-warmed connections for HFT
 *
 * Purpose: Eliminate TCP handshake + TLS negotiation latency (~50-100ms)
 * by keeping connections alive and ready.
 *
 * Performance:
 * - Cold request: ~50-150ms (DNS + TCP + TLS + HTTP)
 * - Warm request: ~5-20ms (HTTP only, connection reused)
 * - With pool: ~5-10ms (pre-established connection)
 *
 * Usage:
 *   HttpPool pool;
 *   pool.add_host("https://api.binance.com", 2);  // 2 connections
 *   pool.warmup();  // Pre-connect
 *
 *   // In hot path:
 *   HttpResponse resp;
 *   pool.post("https://api.binance.com/api/v3/order", headers, payload, resp);
 */

#include <string>
#include <vector>
#include <array>
#include <memory>
#include <mutex>
#include <atomic>
#include <cstring>
#include <unordered_map>
#include <curl/curl.h>
#include "core/config/params.h"

struct HttpResponse;  // Forward declare from http_client.h

struct HttpPoolOptions {
    long connect_timeout_ms = params::network::HTTP_POOL_CONNECT_MS;
    long request_timeout_ms = params::network::HTTP_POOL_REQUEST_MS;
    bool verify_tls = true;
    int connections_per_host = params::network::HTTP_POOL_CONNECTIONS;
};

class HttpPool {
public:
    HttpPool();
    ~HttpPool();

    // Add a host to the pool (call before warmup)
    void add_host(const std::string& base_url,
                  int num_connections = params::network::HTTP_POOL_CONNECTIONS);

    // Pre-establish connections to all hosts
    // Returns number of successful connections
    int warmup();

    // Send request using pooled connection
    // Returns 0 on success, curl error code on failure
    int get(const std::string& url, const std::vector<std::string>& headers,
            HttpResponse& resp);

    int post(const std::string& url, const std::vector<std::string>& headers,
             const std::string& payload, HttpResponse& resp);

    // Statistics
    uint64_t requests_total() const { return requests_total_; }
    uint64_t requests_reused() const { return requests_reused_; }
    double avg_latency_ms() const;

private:
    static constexpr int MAX_HANDLES_PER_HOST = params::network::MAX_HANDLES_PER_HOST;

    // Lock-free host pool using atomic bitset
    struct alignas(params::tuning::CACHE_LINE) HostPool {
        std::string base_url;
        std::array<CURL*, MAX_HANDLES_PER_HOST> handles{};
        int num_handles = 0;
        // Atomic bitmap: bit i = 1 means handle[i] is available
        std::atomic<uint16_t> available{0};

        // Lock-free acquire: CAS to clear a bit
        // Returns slot index (0-15) or -1 if all in use
        int acquire_slot() noexcept {
            uint16_t mask = available.load(std::memory_order_relaxed);
            while (mask != 0) {
                int slot = __builtin_ctz(mask);  // Find first set bit
                uint16_t new_mask = mask & ~(1u << slot);
                if (available.compare_exchange_weak(mask, new_mask,
                        std::memory_order_acquire, std::memory_order_relaxed)) {
                    return slot;
                }
                // CAS failed, mask updated to current value, retry
            }
            return -1;  // All handles in use
        }

        // Lock-free release: CAS to set a bit
        void release_slot(int slot) noexcept {
            if (slot < 0 || slot >= MAX_HANDLES_PER_HOST) return;
            uint16_t bit = 1u << slot;
            uint16_t old_mask = available.load(std::memory_order_relaxed);
            while (!available.compare_exchange_weak(old_mask, old_mask | bit,
                    std::memory_order_release, std::memory_order_relaxed)) {
                // CAS failed, old_mask updated, retry
            }
        }
    };

    struct AcquireResult {
        CURL* handle = nullptr;
        int slot = -1;  // -1 if temporary handle (not from pool)
    };

    AcquireResult acquire(const std::string& host);
    void release(const std::string& host, CURL* handle, int slot);
    std::string extract_host(const std::string& url);

    std::unordered_map<std::string, std::unique_ptr<HostPool>> pools_;
    std::mutex pools_mtx_;  // Only for pool creation, not hot path
    HttpPoolOptions options_;

    // === HOT PATH OPTIMIZATION: Lock-free pool lookup after warmup ===
    // After warmup(), pool map is stable - cache raw pointers for O(1) access
    static constexpr size_t HOST_CACHE_SIZE = params::network::HOST_CACHE_SIZE;
    struct CachedHost {
        const char* host_ptr = nullptr;  // Points into pools_ key (stable after warmup)
        size_t host_len = 0;
        HostPool* pool = nullptr;        // Raw pointer (stable after warmup)
    };
    std::array<CachedHost, HOST_CACHE_SIZE> host_cache_{};
    std::atomic<size_t> host_cache_count_{0};
    std::atomic<bool> cache_sealed_{false};  // True after warmup

    // Lock-free cache lookup (hot path)
    HostPool* find_cached_pool(const std::string& host) const noexcept {
        if (!cache_sealed_.load(std::memory_order_acquire)) return nullptr;
        const size_t count = host_cache_count_.load(std::memory_order_relaxed);
        for (size_t i = 0; i < count; ++i) {
            const auto& cached = host_cache_[i];
            if (cached.host_len == host.size() &&
                std::memcmp(cached.host_ptr, host.data(), host.size()) == 0) {
                return cached.pool;
            }
        }
        return nullptr;
    }

    // Statistics
    std::atomic<uint64_t> requests_total_{0};
    std::atomic<uint64_t> requests_reused_{0};
    std::atomic<uint64_t> total_latency_us_{0};
};
