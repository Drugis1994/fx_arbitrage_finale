#include "http_pool.h"
#include "../adapters/common/http/http_client.h"
#include <chrono>
#include <cstring>

// Write callback for curl
static size_t write_callback(char* ptr, size_t size, size_t nmemb, void* userdata) {
    std::string* buf = static_cast<std::string*>(userdata);
    buf->append(ptr, size * nmemb);
    return size * nmemb;
}

HttpPool::HttpPool() {
    curl_global_init(CURL_GLOBAL_ALL);
}

HttpPool::~HttpPool() {
    // Clean up all handles
    std::lock_guard<std::mutex> lock(pools_mtx_);
    for (auto& [host, pool] : pools_) {
        for (CURL* h : pool->handles) {
            if (h) curl_easy_cleanup(h);
        }
    }
    pools_.clear();
}

void HttpPool::add_host(const std::string& base_url, int num_connections) {
    std::string host = extract_host(base_url);

    std::lock_guard<std::mutex> lock(pools_mtx_);
    if (pools_.find(host) != pools_.end()) return;  // Already added

    auto pool = std::make_unique<HostPool>();
    pool->base_url = base_url;
    pool->num_handles = std::min(num_connections, MAX_HANDLES_PER_HOST);
    // handles array already zero-initialized

    pools_[host] = std::move(pool);
}

int HttpPool::warmup() {
    int success = 0;

    std::lock_guard<std::mutex> lock(pools_mtx_);
    for (auto& [host, pool] : pools_) {
        uint16_t available_mask = 0;
        for (int i = 0; i < pool->num_handles; i++) {
            if (pool->handles[i]) {
                available_mask |= (1u << i);  // Already initialized
                continue;
            }

            CURL* h = curl_easy_init();
            if (!h) continue;

            // Configure for connection reuse
            curl_easy_setopt(h, CURLOPT_TCP_KEEPALIVE, 1L);
            curl_easy_setopt(h, CURLOPT_TCP_KEEPIDLE, 30L);
            curl_easy_setopt(h, CURLOPT_TCP_KEEPINTVL, 15L);
            // Low-latency optimizations
            curl_easy_setopt(h, CURLOPT_TCP_NODELAY, 1L);           // Disable Nagle's algorithm
            curl_easy_setopt(h, CURLOPT_HTTP_VERSION, CURL_HTTP_VERSION_2_0);  // HTTP/2
            curl_easy_setopt(h, CURLOPT_DNS_CACHE_TIMEOUT, 300L);   // Cache DNS 5 min
            curl_easy_setopt(h, CURLOPT_CONNECTTIMEOUT_MS, options_.connect_timeout_ms);
            curl_easy_setopt(h, CURLOPT_TIMEOUT_MS, options_.request_timeout_ms);
            curl_easy_setopt(h, CURLOPT_NOSIGNAL, 1L);
            curl_easy_setopt(h, CURLOPT_SSL_VERIFYPEER, options_.verify_tls ? 1L : 0L);
            curl_easy_setopt(h, CURLOPT_SSL_VERIFYHOST, options_.verify_tls ? 2L : 0L);
            curl_easy_setopt(h, CURLOPT_ACCEPT_ENCODING, "gzip,deflate");
            curl_easy_setopt(h, CURLOPT_USERAGENT, "arb-bot/1.0");
            curl_easy_setopt(h, CURLOPT_FOLLOWLOCATION, 1L);

            // Pre-connect by doing a lightweight request
            std::string warmup_url = pool->base_url;
            if (warmup_url.find("binance") != std::string::npos) {
                warmup_url = pool->base_url + "/api/v3/time";
            } else if (warmup_url.find("kraken") != std::string::npos) {
                warmup_url = pool->base_url + "/0/public/Time";
            } else if (warmup_url.find("coinbase") != std::string::npos) {
                warmup_url = pool->base_url + "/time";
            }

            curl_easy_setopt(h, CURLOPT_URL, warmup_url.c_str());
            curl_easy_setopt(h, CURLOPT_WRITEFUNCTION, write_callback);
            std::string discard;
            curl_easy_setopt(h, CURLOPT_WRITEDATA, &discard);
            curl_easy_setopt(h, CURLOPT_HTTPGET, 1L);

            CURLcode res = curl_easy_perform(h);
            if (res == CURLE_OK) {
                pool->handles[i] = h;
                available_mask |= (1u << i);  // Mark as available
                success++;
                fprintf(stderr, "🔌 Warmed connection %d to %s\n", i, host.c_str());
            } else {
                fprintf(stderr, "⚠️  Failed to warm connection to %s: %s\n",
                        host.c_str(), curl_easy_strerror(res));
                curl_easy_cleanup(h);
            }
        }
        // Set initial availability bitmap (all warmed handles available)
        pool->available.store(available_mask, std::memory_order_release);
    }

    // === Seal the host cache for lock-free lookup ===
    // After this point, pools_ is immutable - safe to cache raw pointers
    size_t cache_idx = 0;
    for (auto& [host, pool] : pools_) {
        if (cache_idx >= HOST_CACHE_SIZE) break;
        host_cache_[cache_idx].host_ptr = host.c_str();  // Stable: map keys don't move
        host_cache_[cache_idx].host_len = host.size();
        host_cache_[cache_idx].pool = pool.get();
        cache_idx++;
    }
    host_cache_count_.store(cache_idx, std::memory_order_relaxed);
    cache_sealed_.store(true, std::memory_order_release);  // Publish cache

    return success;
}

HttpPool::AcquireResult HttpPool::acquire(const std::string& host) {
    // HOT PATH: Lock-free lookup via cached pointers (after warmup)
    HostPool* pool = find_cached_pool(host);

    // COLD PATH: Mutex fallback (only before warmup or cache miss)
    if (!pool) {
        std::lock_guard<std::mutex> lock(pools_mtx_);
        auto it = pools_.find(host);
        if (it != pools_.end()) {
            pool = it->second.get();
        }
    }

    if (pool) {
        // Lock-free acquire from pool
        int slot = pool->acquire_slot();
        if (slot >= 0) {
            requests_reused_.fetch_add(1, std::memory_order_relaxed);
            return {pool->handles[slot], slot};
        }
    }

    // Pool exhausted or not found: create temporary handle
    CURL* h = curl_easy_init();
    if (h) {
        curl_easy_setopt(h, CURLOPT_TCP_KEEPALIVE, 1L);
        curl_easy_setopt(h, CURLOPT_NOSIGNAL, 1L);
        curl_easy_setopt(h, CURLOPT_SSL_VERIFYPEER, options_.verify_tls ? 1L : 0L);
        curl_easy_setopt(h, CURLOPT_SSL_VERIFYHOST, options_.verify_tls ? 2L : 0L);
    }
    return {h, -1};  // slot = -1 indicates temporary handle
}

void HttpPool::release(const std::string& host, CURL* handle, int slot) {
    if (slot >= 0) {
        // HOT PATH: Lock-free lookup + release
        HostPool* pool = find_cached_pool(host);

        // COLD PATH: Mutex fallback (only before warmup or cache miss)
        if (!pool) {
            std::lock_guard<std::mutex> lock(pools_mtx_);
            auto it = pools_.find(host);
            if (it != pools_.end()) {
                pool = it->second.get();
            }
        }

        if (pool) {
            pool->release_slot(slot);
            return;
        }
    }

    // Temporary handle: clean it up
    curl_easy_cleanup(handle);
}

std::string HttpPool::extract_host(const std::string& url) {
    // Extract host from URL: https://api.binance.com/api/v3/order -> api.binance.com
    size_t start = url.find("://");
    if (start == std::string::npos) return url;
    start += 3;

    size_t end = url.find('/', start);
    if (end == std::string::npos) end = url.length();

    return url.substr(start, end - start);
}

int HttpPool::get(const std::string& url, const std::vector<std::string>& headers,
                  HttpResponse& resp) {
    auto t0 = std::chrono::steady_clock::now();
    requests_total_.fetch_add(1, std::memory_order_relaxed);

    std::string host = extract_host(url);
    auto [h, slot] = acquire(host);
    if (!h) return -1;

    struct curl_slist* hdrs = nullptr;
    for (const auto& hdr : headers) {
        hdrs = curl_slist_append(hdrs, hdr.c_str());
    }

    resp = HttpResponse();
    curl_easy_setopt(h, CURLOPT_URL, url.c_str());
    curl_easy_setopt(h, CURLOPT_HTTPHEADER, hdrs);
    curl_easy_setopt(h, CURLOPT_HTTPGET, 1L);
    curl_easy_setopt(h, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(h, CURLOPT_WRITEDATA, &resp.body);

    CURLcode res = curl_easy_perform(h);
    if (res == CURLE_OK) {
        curl_easy_getinfo(h, CURLINFO_RESPONSE_CODE, &resp.status);
    }

    curl_slist_free_all(hdrs);
    release(host, h, slot);

    auto t1 = std::chrono::steady_clock::now();
    uint64_t lat_us = std::chrono::duration_cast<std::chrono::microseconds>(t1 - t0).count();
    total_latency_us_.fetch_add(lat_us, std::memory_order_relaxed);

    return (int)res;
}

int HttpPool::post(const std::string& url, const std::vector<std::string>& headers,
                   const std::string& payload, HttpResponse& resp) {
    auto t0 = std::chrono::steady_clock::now();
    requests_total_.fetch_add(1, std::memory_order_relaxed);

    std::string host = extract_host(url);
    auto [h, slot] = acquire(host);
    if (!h) return -1;

    struct curl_slist* hdrs = nullptr;
    for (const auto& hdr : headers) {
        hdrs = curl_slist_append(hdrs, hdr.c_str());
    }

    resp = HttpResponse();
    curl_easy_setopt(h, CURLOPT_URL, url.c_str());
    curl_easy_setopt(h, CURLOPT_HTTPHEADER, hdrs);
    curl_easy_setopt(h, CURLOPT_POST, 1L);
    curl_easy_setopt(h, CURLOPT_POSTFIELDS, payload.c_str());
    curl_easy_setopt(h, CURLOPT_POSTFIELDSIZE, (long)payload.size());
    curl_easy_setopt(h, CURLOPT_WRITEFUNCTION, write_callback);
    curl_easy_setopt(h, CURLOPT_WRITEDATA, &resp.body);

    CURLcode res = curl_easy_perform(h);
    if (res == CURLE_OK) {
        curl_easy_getinfo(h, CURLINFO_RESPONSE_CODE, &resp.status);
    }

    curl_slist_free_all(hdrs);
    release(host, h, slot);

    auto t1 = std::chrono::steady_clock::now();
    uint64_t lat_us = std::chrono::duration_cast<std::chrono::microseconds>(t1 - t0).count();
    total_latency_us_.fetch_add(lat_us, std::memory_order_relaxed);

    return (int)res;
}

double HttpPool::avg_latency_ms() const {
    uint64_t total = requests_total_.load(std::memory_order_relaxed);
    if (total == 0) return 0.0;
    uint64_t lat = total_latency_us_.load(std::memory_order_relaxed);
    return (double)lat / (double)total / 1000.0;
}
