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
#include <memory>
#include <mutex>
#include <atomic>
#include <unordered_map>
#include <curl/curl.h>

struct HttpResponse;  // Forward declare from http_client.h

struct HttpPoolOptions {
    long connect_timeout_ms = 5000;
    long request_timeout_ms = 10000;
    bool verify_tls = true;
    int connections_per_host = 2;
};

class HttpPool {
public:
    HttpPool();
    ~HttpPool();

    // Add a host to the pool (call before warmup)
    void add_host(const std::string& base_url, int num_connections = 2);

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
    struct HostPool {
        std::string base_url;
        std::vector<CURL*> handles;
        std::vector<bool> in_use;
        std::mutex mtx;
    };

    CURL* acquire(const std::string& host);
    void release(const std::string& host, CURL* handle);
    std::string extract_host(const std::string& url);

    std::unordered_map<std::string, std::unique_ptr<HostPool>> pools_;
    std::mutex pools_mtx_;
    HttpPoolOptions options_;

    // Statistics
    std::atomic<uint64_t> requests_total_{0};
    std::atomic<uint64_t> requests_reused_{0};
    std::atomic<uint64_t> total_latency_us_{0};
};
