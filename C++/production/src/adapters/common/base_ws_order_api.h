#pragma once
/**
 * BaseWsOrderApi - CRTP Base Class for WebSocket Order APIs
 *
 * Extracts common patterns from exchange WS order APIs:
 * 1. Pending request tracking with map + mutex
 * 2. Request ID generation
 * 3. Statistics counters (orders_sent, orders_acked, orders_failed, orders_timeout)
 * 4. Latency tracking and avg_latency_us() calculation
 * 5. Response handling with callback dispatch
 *
 * Uses CRTP pattern so derived class can access protected members efficiently.
 *
 * Usage:
 *   class BybitWsApi : public BaseWsOrderApi<BybitWsApi> {
 *   public:
 *       void place_market_order(..., OrderCallback cb) {
 *           auto req_id = generate_request_id();
 *           track_request(req_id, "order.create", std::move(cb));
 *           // send request...
 *           inc_orders_sent();
 *       }
 *
 *   protected:
 *       void on_message(std::string_view msg) {
 *           // parse response, get req_id and success
 *           complete_request(req_id, success, response_str);
 *       }
 *   };
 */

#include <atomic>
#include <chrono>
#include <functional>
#include <mutex>
#include <string>
#include <unordered_map>
#include <cstdint>
#include <cstdio>
#include "config/params.h"
#include "websocket/ws_keepalive_manager.h"  // For WsPendingRequest type

template <typename Derived>
class BaseWsOrderApi {
public:
    using OrderCallback = std::function<void(bool success, const std::string& response)>;

    // =========================================================================
    // Statistics (public getters)
    // =========================================================================

    uint64_t orders_sent() const { return orders_sent_.load(std::memory_order_relaxed); }
    uint64_t orders_acked() const { return orders_acked_.load(std::memory_order_relaxed); }
    uint64_t orders_failed() const { return orders_failed_.load(std::memory_order_relaxed); }
    uint64_t orders_timeout() const { return orders_timeout_.load(std::memory_order_relaxed); }

    double avg_latency_us() const {
        uint64_t acked = orders_acked_.load(std::memory_order_relaxed);
        if (acked == 0) return 0.0;
        uint64_t total = total_latency_us_.load(std::memory_order_relaxed);
        return static_cast<double>(total) / static_cast<double>(acked);
    }

    // =========================================================================
    // Timeout configuration
    // =========================================================================

    void set_request_timeout_ms(uint64_t timeout_ms) { request_timeout_ms_ = timeout_ms; }
    uint64_t get_request_timeout_ms() const { return request_timeout_ms_; }

protected:
    BaseWsOrderApi() = default;
    ~BaseWsOrderApi() = default;

    // Non-copyable
    BaseWsOrderApi(const BaseWsOrderApi&) = delete;
    BaseWsOrderApi& operator=(const BaseWsOrderApi&) = delete;

    // =========================================================================
    // Request ID generation
    // =========================================================================

    std::string generate_request_id() {
        uint64_t id = request_id_.fetch_add(1, std::memory_order_relaxed);
        // Use snprintf instead of std::to_string for faster formatting
        char buf[24];
        int len = std::snprintf(buf, sizeof(buf), "%llu", static_cast<unsigned long long>(id));
        return std::string(buf, static_cast<size_t>(len));
    }

    // =========================================================================
    // Request tracking
    // =========================================================================

    // Track a new pending request
    void track_request(const std::string& req_id, const std::string& op, OrderCallback cb) {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        pending_requests_[req_id] = PendingRequest{std::move(cb), now_us(), op};
    }

    // Complete a request (called when response received)
    // Returns true if request was found and callback invoked
    bool complete_request(const std::string& req_id, bool success, const std::string& response) {
        OrderCallback cb;
        uint64_t send_time = 0;

        {
            std::lock_guard<std::mutex> lock(pending_mtx_);
            auto it = pending_requests_.find(req_id);
            if (it == pending_requests_.end()) return false;

            cb = std::move(it->second.callback);
            send_time = it->second.send_time_us;
            pending_requests_.erase(it);
        }

        // Track stats
        if (success) {
            orders_acked_.fetch_add(1, std::memory_order_relaxed);
            uint64_t latency = now_us() - send_time;
            total_latency_us_.fetch_add(latency, std::memory_order_relaxed);
        } else {
            orders_failed_.fetch_add(1, std::memory_order_relaxed);
        }

        // Invoke callback
        if (cb) {
            cb(success, response);
        }
        return true;
    }

    // Clear all pending requests with error (e.g., on disconnect)
    void clear_pending_with_error(const std::string& error_response) {
        std::vector<OrderCallback> cbs;
        {
            std::lock_guard<std::mutex> lock(pending_mtx_);
            for (auto& [id, req] : pending_requests_) {
                if (req.callback) cbs.push_back(std::move(req.callback));
            }
            pending_requests_.clear();
        }
        for (auto& cb : cbs) {
            cb(false, error_response);
        }
    }

    // =========================================================================
    // Stat increment helpers
    // =========================================================================

    void inc_orders_sent() { orders_sent_.fetch_add(1, std::memory_order_relaxed); }
    void inc_orders_timeout() { orders_timeout_.fetch_add(1, std::memory_order_relaxed); }

    // =========================================================================
    // Access to pending requests (for WsKeepaliveManager integration)
    // =========================================================================

    // Use WsPendingRequest from ws_keepalive_manager.h for compatibility
    using PendingRequest = WsPendingRequest;

    std::unordered_map<std::string, WsPendingRequest>& get_pending_requests() { return pending_requests_; }
    std::mutex& get_pending_mutex() { return pending_mtx_; }

    // Pointer to timeout counter for WsKeepaliveManager
    std::atomic<uint64_t>* get_timeout_counter() { return &orders_timeout_; }

    // =========================================================================
    // Time utilities
    // =========================================================================

    static uint64_t now_us() {
        return static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::microseconds>(
            std::chrono::steady_clock::now().time_since_epoch()).count());
    }

    static uint64_t now_ms() {
        return static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::milliseconds>(
            std::chrono::system_clock::now().time_since_epoch()).count());
    }

protected:
    // Request tracking (protected for derived class access)
    std::unordered_map<std::string, WsPendingRequest> pending_requests_;
    mutable std::mutex pending_mtx_;
    std::atomic<uint64_t> request_id_{1};

    // Statistics
    std::atomic<uint64_t> orders_sent_{0};
    std::atomic<uint64_t> orders_acked_{0};
    std::atomic<uint64_t> orders_failed_{0};
    std::atomic<uint64_t> orders_timeout_{0};
    std::atomic<uint64_t> total_latency_us_{0};

    // Timeout configuration
    uint64_t request_timeout_ms_{params::timing::ORDER_TIMEOUT_NS / params::timing::NS_PER_MS};
};
