#pragma once
/**
 * WsKeepaliveManager - Unified WebSocket Keepalive + Timeout Management
 *
 * Extracts common patterns from exchange WS APIs:
 * 1. Keepalive timer - sends periodic ping to prevent disconnect
 * 2. Timeout sweeper - background thread that times out stale requests
 *
 * Each exchange can configure:
 * - Keepalive interval (ByBit: 300s, OKX: 25s, Kraken: 45s, etc.)
 * - Ping payload (ByBit: {"op":"ping"}, OKX: "ping", etc.)
 * - Request timeout (typically 5000ms)
 *
 * Usage:
 *   struct MyApiStats { std::atomic<uint64_t> orders_timeout{0}; };
 *   WsKeepaliveManager<MyApiStats> mgr(loop, stats);
 *   mgr.set_ping_sender([this]() { ws_client_->send_async(R"({"op":"ping"})", [](bool){}); });
 *   mgr.set_keepalive_interval_sec(300);
 *   mgr.start(pending_requests_, pending_mtx_);
 *   // ...
 *   mgr.stop();
 */

#include <atomic>
#include <chrono>
#include <condition_variable>
#include <cstdio>
#include <functional>
#include <memory>
#include <mutex>
#include <string>
#include <thread>
#include <unordered_map>
#include <vector>
#include "hft/hft_loop.h"
#include "config/params.h"
#include "core/utils/thread_utils.h"
#include "utils/logger.h"

// Generic pending request structure - exchange APIs use similar patterns
struct WsPendingRequest {
    std::function<void(bool, const std::string&)> callback;
    uint64_t send_time_us{0};
    std::string op;  // Operation name for logging
};

// Statistics interface - exchanges track similar metrics
struct WsKeepaliveStats {
    std::atomic<uint64_t>* orders_timeout{nullptr};  // Pointer to exchange's counter
    const char* exchange_name{"Unknown"};            // For logging
};

class WsKeepaliveManager {
public:
    using PingCallback = std::function<void()>;
    using IsConnectedCallback = std::function<bool()>;
    using RequestMap = std::unordered_map<std::string, WsPendingRequest>;

    explicit WsKeepaliveManager(usockets_hft::Loop& loop, WsKeepaliveStats stats = {})
        : loop_(loop)
        , stats_(stats)
        , keepalive_timer_(loop_)
    {}

    ~WsKeepaliveManager() {
        stop();
    }

    // Configuration (call before start())
    void set_ping_sender(PingCallback cb) { ping_sender_ = std::move(cb); }
    void set_is_connected(IsConnectedCallback cb) { is_connected_ = std::move(cb); }
    void set_keepalive_interval_sec(int seconds) { keepalive_interval_sec_ = seconds; }
    void set_request_timeout_ms(uint64_t timeout_ms) { request_timeout_ms_ = timeout_ms; }

    int get_keepalive_interval_sec() const { return keepalive_interval_sec_; }
    uint64_t get_request_timeout_ms() const { return request_timeout_ms_; }

    // Start both keepalive timer and timeout sweeper
    // pending_requests: exchange's map of request_id -> pending request
    // mtx: mutex protecting the map
    void start(RequestMap& pending_requests, std::mutex& mtx) {
        pending_requests_ = &pending_requests;
        pending_mtx_ = &mtx;

        start_keepalive_timer();
        start_timeout_sweeper();
    }

    void stop() {
        stop_keepalive_timer();
        stop_timeout_sweeper();
    }

    // Force immediate ping (useful after long idle)
    void ping_now() {
        if (ping_sender_ && is_connected_ && is_connected_()) {
            ping_sender_();
        }
    }

private:
    static uint64_t now_us() {
        return static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::microseconds>(
            std::chrono::steady_clock::now().time_since_epoch()).count());
    }

    // =========================================================================
    // Keepalive Timer
    // =========================================================================

    void start_keepalive_timer() {
        schedule_keepalive();
    }

    void stop_keepalive_timer() {
        keepalive_timer_.cancel();
    }

    void schedule_keepalive() {
        if (keepalive_interval_sec_ <= 0) return;
        keepalive_timer_.start_once_ms(
            static_cast<int>(keepalive_interval_sec_ * params::timing::MS_PER_SEC),
            [this]() { on_keepalive_timer(); });
    }

    void on_keepalive_timer() {
        if (!is_connected_ || !is_connected_()) return;

        // Send ping
        if (ping_sender_) {
            ping_sender_();
        }

        // Reschedule
        schedule_keepalive();
    }

    // =========================================================================
    // Timeout Sweeper
    // =========================================================================

    void start_timeout_sweeper() {
        sweeper_running_.store(true, std::memory_order_relaxed);
        sweeper_thread_ = std::thread([this]() {
            const char* exchange = stats_.exchange_name ? stats_.exchange_name : "ws";
            char name[32];
            std::snprintf(name, sizeof(name), "wska_%s", exchange);
            thread_utils::set_thread_name(name);
            while (sweeper_running_.load(std::memory_order_relaxed)) {
                std::unique_lock<std::mutex> lock(sweeper_mtx_);
                sweeper_cv_.wait_for(lock, std::chrono::seconds(params::timing::WS_KEEPALIVE_SWEEPER_SEC), [this]() {
                    return !sweeper_running_.load(std::memory_order_relaxed);
                });

                if (!sweeper_running_.load(std::memory_order_relaxed)) break;

                sweep_timeouts();
            }
        });
    }

    void stop_timeout_sweeper() {
        sweeper_running_.store(false, std::memory_order_relaxed);
        sweeper_cv_.notify_all();
        if (sweeper_thread_.joinable()) {
            sweeper_thread_.join();
        }
    }

    void sweep_timeouts() {
        if (!pending_requests_ || !pending_mtx_) return;

        uint64_t now = now_us();
        uint64_t timeout_us = request_timeout_ms_ * params::timing::US_PER_MS;

        std::vector<std::pair<std::string, std::function<void(bool, const std::string&)>>> timed_out;

        {
            std::lock_guard<std::mutex> lock(*pending_mtx_);
            for (auto it = pending_requests_->begin(); it != pending_requests_->end(); ) {
                uint64_t age_us = now - it->second.send_time_us;
                if (age_us > timeout_us) {
                    timed_out.emplace_back(it->first, std::move(it->second.callback));

                    if (stats_.orders_timeout) {
                        stats_.orders_timeout->fetch_add(1, std::memory_order_relaxed);
                    }

                    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                        const char* exchange = stats_.exchange_name ? stats_.exchange_name : "ws";
                        log_warn(exchange, "request_timeout",
                                 "req=%s age_ms=%llu op=%s",
                                 it->first.c_str(),
                                 static_cast<unsigned long long>(age_us / params::timing::US_PER_MS),
                                 it->second.op.c_str());
                    }

                    it = pending_requests_->erase(it);
                } else {
                    ++it;
                }
            }
        }

        // Invoke callbacks outside lock
        for (auto& [req_id, cb] : timed_out) {
            if (cb) {
                cb(false, R"({"error":"Request timeout"})");
            }
        }
    }

    // Configuration
    usockets_hft::Loop& loop_;
    WsKeepaliveStats stats_;
    PingCallback ping_sender_;
    IsConnectedCallback is_connected_;
    int keepalive_interval_sec_{params::venues::bybit::WS_KEEPALIVE_SEC};  // Default 5 min
    uint64_t request_timeout_ms_{params::timing::ORDER_TIMEOUT_NS / params::timing::NS_PER_MS};

    // Keepalive timer
    usockets_hft::LoopTimer keepalive_timer_;

    // Timeout sweeper
    std::thread sweeper_thread_;
    std::atomic<bool> sweeper_running_{false};
    std::condition_variable sweeper_cv_;
    std::mutex sweeper_mtx_;

    // Reference to exchange's pending requests (not owned)
    RequestMap* pending_requests_{nullptr};
    std::mutex* pending_mtx_{nullptr};
};
