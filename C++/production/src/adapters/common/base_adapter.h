#pragma once
// BaseAdapter - CRTP base class for exchange adapters
// Eliminates ~60% duplicate code across adapters
// Zero virtual overhead on hot path using CRTP pattern
//
// This file has been modularized. Components are in:
// - adapter_utils.h    : Utility classes (hash, dedup, histogram, cpu affinity)
// - adapter_traits.h   : AdapterTraits template
// - adapter_state.h    : CommonState struct
// - adapter_init.h     : init_adapter_state helper

#include "venue/venue_stream.h"
#include "venue/venue_types.h"
#include "venue/venue_symbol_normalizer.h"
#include "core/venue/instrument_id_cache.h"
#include "runtime/runtime.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/ticks.h"
#include "utils/math_utils.h"
#include "http/http_client.h"
#include "order_event_bus.h"
#include "../order_event_bus/order_event_bus_core.h"
#include "Websocket/ws_client_async.h"
#include "parsing/fast_parser.h"
#include "symbol_cache.h"
#include "orderbook/flat_orderbook.h"
#include "orderbook/hft_orderbook.h"
#include "async_order_pool.h"
#include "core/utils/thread_utils.h"

// Modular components
#include "adapter_utils.h"
#include "core/config/params.h"
#include "adapter_traits.h"
#include "adapter_state.h"

#include <string>
#include <string_view>
#include <vector>
#include <unordered_map>
#include <unordered_set>
#include <deque>
#include <mutex>
#include <atomic>
#include <cstdio>
#include <thread>
#include <memory>
#include <chrono>
#include <cstring>
#include <condition_variable>
#include <utility>
#include <cmath>

namespace adapter {

// =============================================================================
// BaseAdapter - CRTP Base Class
// =============================================================================
template<typename Derived>
class BaseAdapter {
protected:
    using Traits = AdapterTraits<Derived>;
    CommonState state_;

    enum class RestAsyncType { Market, Ioc };

    struct RestAsyncTask {
        RestAsyncType type{RestAsyncType::Market};
        std::string symbol;
        std::string side;
        double size{0.0};
        double price{0.0};
        async_order_t* order{nullptr};
        on_async_order_cb callback{nullptr};
        void* user{nullptr};
    };

    std::atomic<bool> rest_async_running_{false};
    std::mutex rest_async_mtx_;
    std::condition_variable rest_async_cv_;
    std::deque<RestAsyncTask> rest_async_queue_;
    std::thread rest_async_thread_;

    // Object pool for async_order_t - eliminates heap allocation overhead
    // Size handles concurrent async orders before heap fallback
    // (Triangle arb = 3 orders × 5 venues = 15 max concurrent)
    AsyncOrderPool<params::adapters::ASYNC_ORDER_POOL_BASE_SIZE> order_pool_;

    // CRTP helper
    Derived& derived() { return static_cast<Derived&>(*this); }
    const Derived& derived() const { return static_cast<const Derived&>(*this); }

    static void set_named_thread(const char* prefix, int index = -1) {
        const char* venue = Traits::name ? Traits::name : "venue";
        char name[32];
        if (index >= 0) {
            std::snprintf(name, sizeof(name), "%s_%s%d", prefix, venue, index);
        } else {
            std::snprintf(name, sizeof(name), "%s_%s", prefix, venue);
        }
        thread_utils::set_thread_name(name);
    }

    static void publish_on_loop(const order_bus::OrderEvent& ev, void* user) {
        auto* loop = static_cast<usockets_hft::Loop*>(user);
        if (!loop) return;
        loop->post([ev]() {
            order_bus::publish_unchecked(ev);
        });
    }

    // Optional hook for per-venue WebSocket tuning (no-op by default)
    void configure_ws_client(WsClientAsync&) {}
    void on_disconnect() {}

    static void update_max(std::atomic<uint64_t>& target, uint64_t value) {
        uint64_t prev = target.load(std::memory_order_relaxed);
        while (value > prev &&
               !target.compare_exchange_weak(prev, value,
                                             std::memory_order_relaxed,
                                             std::memory_order_relaxed)) {
        }
    }

    void reset_ws_ingress_stats() {
        state_.ws_ingress_stats.enqueued.store(0, std::memory_order_relaxed);
        state_.ws_ingress_stats.dequeued.store(0, std::memory_order_relaxed);
        state_.ws_ingress_stats.dropped.store(0, std::memory_order_relaxed);
        state_.ws_ingress_stats.max_depth.store(0, std::memory_order_relaxed);
        state_.ws_ingress_stats.max_delay_cycles.store(0, std::memory_order_relaxed);
        state_.ws_ingress_stats.max_msg_len_seen.store(0, std::memory_order_relaxed);
    }

    void start_ws_ingress_worker() {
        bool expected = false;
        if (!state_.ws_ingress_running.compare_exchange_strong(
                expected, true, std::memory_order_relaxed)) {
            return;
        }
        state_.ws_ingress.reset();
        reset_ws_ingress_stats();
        state_.ws_ingress_thread = std::thread([this]() { ws_ingress_loop(); });
    }

    void stop_ws_ingress_worker() {
        if (!state_.ws_ingress_running.exchange(false, std::memory_order_relaxed)) {
            return;
        }
        if (state_.ws_ingress_thread.joinable()) {
            state_.ws_ingress_thread.join();
        }
    }

    void ws_ingress_loop() {
        set_named_thread("ws_ingress");
        int spins = 0;
        while (state_.ws_ingress_running.load(std::memory_order_relaxed)) {
            const CommonState::WsIngressRingT::Slot* slot = nullptr;
            if (!state_.ws_ingress.peek(slot)) {
                if (spins < params::tuning::ATOMIC_BACKOFF_SPINS) {
#if defined(__x86_64__) || defined(_M_X64)
                    __builtin_ia32_pause();
#elif defined(__aarch64__)
                    asm volatile("yield" ::: "memory");
#endif
                    ++spins;
                } else {
                    std::this_thread::yield();
                    spins = 0;
                }
                continue;
            }
            spins = 0;
            const uint64_t epoch = state_.ws_epoch.load(std::memory_order_relaxed);
            if (slot->epoch != epoch) {
                state_.ws_ingress.pop();
                continue;
            }
            const uint64_t now_cycles = tsc_cycles();
            const uint64_t delay = now_cycles >= slot->ts_cycles ? (now_cycles - slot->ts_cycles) : 0;
            update_max(state_.ws_ingress_stats.max_delay_cycles, delay);
            derived().handle_ws_message(std::string_view(slot->data, slot->len));
            state_.ws_ingress.pop();
            state_.ws_ingress_stats.dequeued.fetch_add(1, std::memory_order_relaxed);
        }
    }

    void enqueue_ws_ingress(std::string_view msg) {
        if (msg.empty()) {
            return;
        }
        const uint64_t ts_cycles = tsc_cycles();
        state_.conn_stats.last_rx_cycles.store(ts_cycles, std::memory_order_relaxed);
        update_max(state_.ws_ingress_stats.max_msg_len_seen, static_cast<uint64_t>(msg.size()));
        const uint64_t epoch = state_.ws_epoch.load(std::memory_order_relaxed);
        uint64_t depth = 0;
        if (!state_.ws_ingress.try_push(msg.data(), msg.size(), ts_cycles, epoch, &depth)) {
            state_.ws_ingress_stats.dropped.fetch_add(1, std::memory_order_relaxed);
            request_book_resync("ws_ingress_overflow");
            return;
        }
        state_.ws_ingress_stats.enqueued.fetch_add(1, std::memory_order_relaxed);
        update_max(state_.ws_ingress_stats.max_depth, depth);
    }

    void start_rest_async_worker() {
        bool expected = false;
        if (!rest_async_running_.compare_exchange_strong(expected, true, std::memory_order_relaxed)) {
            return;
        }
        rest_async_thread_ = std::thread([this]() { rest_async_worker_loop(); });
    }

    void stop_rest_async_worker() {
        if (!rest_async_running_.exchange(false, std::memory_order_relaxed)) {
            return;
        }
        rest_async_cv_.notify_all();
        if (rest_async_thread_.joinable()) {
            rest_async_thread_.join();
        }

        std::deque<RestAsyncTask> pending;
        {
            std::lock_guard<std::mutex> lock(rest_async_mtx_);
            pending.swap(rest_async_queue_);
        }
        for (auto& task : pending) {
            if (!task.order) continue;
            task.order->complete_time_cycles = tsc_cycles();
            task.order->error_msg = "REST async worker stopped";
            async_order_status_update(task.order, ASYNC_ORDER_REJECTED);
            if (task.callback) {
                task.callback(task.order, task.user);
            }
        }
    }

    void rest_async_worker_loop() {
        set_named_thread("rest");
        for (;;) {
            RestAsyncTask task;
            {
                std::unique_lock<std::mutex> lock(rest_async_mtx_);
                rest_async_cv_.wait(lock, [this]() {
                    return !rest_async_running_.load(std::memory_order_relaxed) ||
                           !rest_async_queue_.empty();
                });
                if (!rest_async_running_.load(std::memory_order_relaxed) && rest_async_queue_.empty()) {
                    break;
                }
                task = std::move(rest_async_queue_.front());
                rest_async_queue_.pop_front();
            }

            if (!task.order) continue;

            venue_fill_t fill{};
            int rc = -1;
            if (task.type == RestAsyncType::Market) {
                rc = derived().place_market_impl(task.symbol.c_str(), task.side.c_str(),
                                                 task.size, &fill);
            } else {
                rc = derived().place_ioc_impl(task.symbol.c_str(), task.side.c_str(),
                                              task.size, task.price, &fill);
            }

            if (fill.venue_id == 0) {
                fill.venue_id = state_.venue_id;
            }

            const bool have_fill = (fill.size > 0.0 && fill.price > 0.0);
            const int64_t ts_local = ticks_now_cycles();

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_local_cycles = ts_local;
            if (fill.order_id[0]) {
                ev.venue_order_id = fill.order_id;
            }

            if (rc != 0) {
                task.order->complete_time_cycles = ts_local;
                task.order->error_msg = "REST order failed";
                async_order_status_update(task.order, ASYNC_ORDER_REJECTED);
                ev.type = OrderEventType::REJECTED;
                ev.error_code = -1;
            } else if (have_fill) {
                task.order->complete_time_cycles = ts_local;
                task.order->fill = fill;
                async_order_status_update(task.order, ASYNC_ORDER_FILLED);
                ev.type = OrderEventType::FILLED;
                ev.filled_qty = fill.size;
                ev.avg_price = fill.price;
                ev.last_fill_qty = fill.size;
                ev.last_fill_price = fill.price;
            } else {
                ev.type = OrderEventType::ACKED;
            }

            queue_order_event(ev);

            if (task.callback && async_order_status_load(task.order) != ASYNC_ORDER_PENDING) {
                task.callback(task.order, task.user);
            }
        }
    }

    void emit_order_event(OrderEventType type) {
        OrderEvent ev{};
        ev.venue_id = state_.venue_id;
        ev.type = type;
        ev.ts_local_cycles = ticks_now_cycles();
        queue_order_event(ev);
    }

    void queue_order_event(const OrderEvent& ev) {
        if (!state_.loop || !state_.running.load(std::memory_order_relaxed)) {
            return;
        }
        // Convert adapter::OrderEvent to order_bus::OrderEvent and publish to per-venue bus
        // This eliminates the single-thread constraint of the old global bus
        order_bus::OrderEvent new_ev{};
        if (state_.order_bus_id < 0 || state_.order_bus_id >= order_bus::VENUE_COUNT) {
            return;
        }
        new_ev.venue_id = state_.order_bus_id;
        new_ev.ts_local_cycles = tsc_cycles();  // Use current time in cycles

        // Convert event type (adapter -> order_bus)
        switch (ev.type) {
            case OrderEventType::ACKED:      new_ev.type = order_bus::EventType::ACKED; break;
            case OrderEventType::REJECTED:   new_ev.type = order_bus::EventType::REJECTED; break;
            case OrderEventType::FILLED:     new_ev.type = order_bus::EventType::FILLED; break;
            case OrderEventType::PARTIAL:    new_ev.type = order_bus::EventType::PARTIAL; break;
            case OrderEventType::CANCELED:   new_ev.type = order_bus::EventType::CANCELED; break;
            case OrderEventType::DISCONNECT: new_ev.type = order_bus::EventType::DISCONNECT; break;
            case OrderEventType::RECONNECT:  new_ev.type = order_bus::EventType::RECONNECT; break;
            case OrderEventType::SNAPSHOT:
            case OrderEventType::RESYNC_BEGIN:
            case OrderEventType::RESYNC_DONE:
                // These event types don't exist in per-venue bus, skip silently
                return;
            default: return;
        }

        new_ev.error_code = static_cast<int16_t>(ev.error_code);
        new_ev.side = ev.side;
        new_ev.filled_qty = ev.filled_qty;
        new_ev.remaining_qty = ev.remaining_qty;
        new_ev.avg_price = ev.avg_price;
        new_ev.last_fill_qty = ev.last_fill_qty;
        new_ev.last_fill_price = ev.last_fill_price;
        new_ev.commission = ev.commission;
        new_ev.cumulative_quote = ev.cumulative_quote;
        new_ev.ts_exchange_ns = ev.ts_exchange_ns;

        // Copy string fields (use order_bus helper)
        order_bus::copy_str(ev.client_order_id.c_str(), new_ev.client_order_id, sizeof(new_ev.client_order_id));
        order_bus::copy_str(ev.venue_order_id.c_str(), new_ev.venue_order_id, sizeof(new_ev.venue_order_id));
        if (!ev.symbol.empty()) {
            order_bus::copy_str(ev.symbol.c_str(), new_ev.symbol, sizeof(new_ev.symbol));
        }

        // Publish on the venue loop thread to keep SPSC invariant
        state_.loop->post([new_ev]() {
            order_bus::publish_unchecked(new_ev);
        });
    }

    bool start_resync() {
        bool expected = false;
        if (!state_.resync_in_progress.compare_exchange_strong(expected, true,
                                                               std::memory_order_relaxed)) {
            log_warn(Traits::name, "resync_skip", "already in progress");
            return false;
        }

        {
            std::lock_guard<std::mutex> lock(state_.resync_mtx);
            if (state_.resync_thread.joinable()) {
                state_.resync_thread.join();
            }
            state_.resync_thread = std::thread([this]() {
                set_named_thread("resync");
                constexpr size_t kMaxResyncOrders = params::buffers::MAX_RESYNC_ORDERS;
                std::vector<venue_order_t> orders(kMaxResyncOrders);
                size_t n = 0;
                int rc = derived().get_open_orders_impl(orders.data(), orders.size(), &n);
                if (rc != 0) {
                    log_warn(Traits::name, "resync_open_orders", "not supported or failed");
                } else {
                    for (size_t i = 0; i < n; ++i) {
                        OrderEvent ev{};
                        ev.venue_id = state_.venue_id;
                        ev.client_order_id = orders[i].client_order_id;
                        ev.venue_order_id = orders[i].order_id;
                        ev.type = OrderEventType::SNAPSHOT;
                        ev.filled_qty = orders[i].filled;
                        ev.avg_price = orders[i].avg_price;
                        ev.ts_local_cycles = ticks_now_cycles();
                        queue_order_event(ev);
                    }
                }

                OrderEvent done{};
                done.venue_id = state_.venue_id;
                done.type = OrderEventType::RESYNC_DONE;
                done.ts_local_cycles = ticks_now_cycles();
                queue_order_event(done);
                state_.resync_in_progress.store(false, std::memory_order_relaxed);
            });
        }

        return true;
    }

    void handle_ws_connected() {
        bool was_ever = state_.ws_ever_connected.exchange(true, std::memory_order_relaxed);
        state_.ws_connected.store(true, std::memory_order_relaxed);

        // Record connection time for 24-hour rotation tracking
        state_.connect_time_cycles.store(ticks_now_cycles(), std::memory_order_relaxed);

        if (was_ever) {
            emit_order_event(OrderEventType::RECONNECT);
            if (start_resync()) {
                emit_order_event(OrderEventType::RESYNC_BEGIN);
            }
        }
    }

    void handle_ws_error(std::string_view err) {
        emit_error(err);  // Zero-copy: uses string_view overload
        state_.ws_epoch.fetch_add(1, std::memory_order_relaxed);
        bool was_connected = state_.ws_connected.exchange(false, std::memory_order_relaxed);
        if (was_connected) {
            emit_order_event(OrderEventType::DISCONNECT);
        }
    }

public:
    virtual ~BaseAdapter() {
        stop_rest_async_worker();
    }

    // Default symbol normalization (override only if venue needs custom mapping)
    std::string symbol_to_venue(std::string_view canonical) const {
        return sym_to_venue(canonical, Traits::venue_key);
    }

    std::string symbol_from_venue(std::string_view venue_sym) const {
        return sym_from_venue(venue_sym, Traits::venue_key);
    }

    // Access state (for trampolines)
    CommonState& get_state() { return state_; }
    const CommonState& get_state() const { return state_; }

    // Optional WS message tap (compile-time gated; keep off in prod).
    [[gnu::always_inline]] inline void emit_ws_message(std::string_view msg) {
        if constexpr (params::apps::ENABLE_WS_MESSAGE_TAP) {
            if (state_.cb_message) {
                thread_local std::string msg_copy;
                msg_copy.assign(msg.data(), msg.size());
                state_.cb_message(state_.venue_id, msg_copy.c_str(), state_.cb_message_user);
            }
        }
    }

    // Allow helper classes (e.g., user WS handlers) to route order events safely
    void submit_order_event(const OrderEvent& ev) { queue_order_event(ev); }

    // Default no-op extra state init (override if needed)
    void init_extra_state(const venue_config_t* /*cfg*/) {}

    // =========================================================================
    // Rate Limiting (shared implementation)
    // =========================================================================
    bool rest_allow() {
        std::lock_guard<std::mutex> lock(state_.rl_mtx);
        uint64_t now = timer::wall_ms();
        if (state_.rest_last_ms == 0) {
            state_.rest_last_ms = now;
            state_.rest_tokens = state_.rest_burst;
        }
        uint64_t delta = now - state_.rest_last_ms;
        if (delta > 0) {
            double add = (state_.rest_rate * delta) / static_cast<double>(params::timing::MS_PER_SEC);
            state_.rest_tokens = std::min<double>(state_.rest_tokens + add, state_.rest_burst);
            state_.rest_last_ms = now;
        }
        if (state_.rest_tokens >= 1.0) {
            state_.rest_tokens -= 1.0;
            return true;
        }
        log_event(Traits::name, "rest_throttle", "bucket empty");
        return false;
    }

    /**
     * Called when receiving HTTP 429 (rate limited).
     * Uses exponential backoff with adaptive delay increase.
     */
    void backoff_on_429() {
        std::lock_guard<std::mutex> lock(state_.rl_mtx);
        state_.consecutive_429s++;

        // Exponential backoff for immediate retry
        if (state_.rl_backoff_ms == 0)
            state_.rl_backoff_ms = params::network::RL_BACKOFF_INITIAL_MS;
        else
            state_.rl_backoff_ms = std::min(state_.rl_backoff_ms * params::network::RL_BACKOFF_MULTIPLIER,
                                            params::network::RL_BACKOFF_MAX_MS);

        // Adaptive: increase base delay between requests
        state_.adaptive_delay_ms = std::min(state_.adaptive_delay_ms * params::network::ADAPTIVE_MULTIPLIER,
                                            static_cast<int>(CommonState::ADAPTIVE_MAX_MS));

        log_event(Traits::name, "backoff_429", "backoff=%dms adaptive=%dms consecutive=%d",
                  state_.rl_backoff_ms, state_.adaptive_delay_ms, state_.consecutive_429s);
    }

    /**
     * Called on successful REST request.
     * Gradually reduces adaptive delay.
     */
    void on_rest_success() {
        std::lock_guard<std::mutex> lock(state_.rl_mtx);
        state_.consecutive_429s = 0;

        // Slowly reduce adaptive delay for smooth ramp-down
        if (state_.adaptive_delay_ms > CommonState::ADAPTIVE_MIN_MS) {
            state_.adaptive_delay_ms = std::max(CommonState::ADAPTIVE_MIN_MS,
                                                state_.adaptive_delay_ms - params::network::ADAPTIVE_DECAY_STEP_MS);
        }
    }

    void decay_backoff() {
        std::lock_guard<std::mutex> lock(state_.rl_mtx);
        if (state_.rl_backoff_ms > 0) state_.rl_backoff_ms /= params::network::RL_BACKOFF_MULTIPLIER;
    }

    int get_adaptive_delay_ms() const {
        std::lock_guard<std::mutex> lock(const_cast<std::mutex&>(state_.rl_mtx));
        return state_.adaptive_delay_ms;
    }

    void sleep_backoff() {
        int ms;
        { std::lock_guard<std::mutex> lock(state_.rl_mtx); ms = state_.rl_backoff_ms; }
        if (ms > 0) std::this_thread::sleep_for(std::chrono::milliseconds(ms));
    }

    void sleep_adaptive() {
        int ms = get_adaptive_delay_ms();
        if (ms > 0) std::this_thread::sleep_for(std::chrono::milliseconds(ms));
    }

    // =========================================================================
    // Time Synchronization (shared framework, exchange-specific fetch)
    // =========================================================================
    bool sync_time() {
        if (!rest_allow()) return false;
        sleep_backoff();

        uint64_t t0 = timer::wall_ms();

        // Call derived class to fetch server time (exchange-specific)
        int64_t server_ms = derived().fetch_server_time_ms();
        if (server_ms <= 0) return false;

        on_rest_success();  // Adaptive rate limiting: track successful request

        uint64_t t1 = timer::wall_ms();
        uint64_t rtt_ms = t1 - t0;
        uint64_t local_mid = t0 + rtt_ms / 2;
        int64_t drift = server_ms - static_cast<int64_t>(local_mid);

        state_.time_offset_ms.store(drift, std::memory_order_relaxed);
        state_.last_time_sync_ms.store(t1, std::memory_order_relaxed);

        log_event(Traits::name, "time_sync", "drift=%lld rtt=%llu",
                  static_cast<long long>(drift), static_cast<unsigned long long>(rtt_ms));
        return true;
    }

    uint64_t server_time_ms() {
        // CRITICAL: Never do blocking HTTP here - just return cached time + drift
        // Time sync happens during preload_metadata() before loop starts.
        // If drift becomes stale, caller should use sync_clock() explicitly
        // (but NOT from loop thread!)
        uint64_t local = timer::wall_ms();
        return static_cast<uint64_t>(static_cast<int64_t>(local) +
                                      state_.time_offset_ms.load(std::memory_order_relaxed));
    }

    bool check_drift(uint64_t tolerance_ms) {
        int64_t drift = std::abs(state_.time_offset_ms.load(std::memory_order_relaxed));
        if (static_cast<uint64_t>(drift) > tolerance_ms) {
            log_event(Traits::name, "clock_drift", "drift=%lld tolerance=%llu",
                      static_cast<long long>(drift), static_cast<unsigned long long>(tolerance_ms));
            return false;
        }
        return true;
    }

    // =========================================================================
    // Order Validation (shared implementation)
    // =========================================================================
    bool validate_order(const std::string &sym, double qty, double price, double *adj_qty) {
        std::lock_guard<std::mutex> lock(state_.meta_mtx);
        auto it = state_.meta.find(sym);
        if (it == state_.meta.end()) {
            if (adj_qty) *adj_qty = qty;
            return true; // No metadata, skip validation
        }

        const auto &m = it->second;

        // Round to lot step
        double q = round_qty_down(qty, m.lot_step);
        if (q <= 0.0) return false;

        // Check min/max qty
        if (m.min_qty > 0.0 && q < m.min_qty - params::tuning::FLOAT_COMPARE_EPSILON) return false;
        if (m.max_qty > 0.0 && q > m.max_qty + params::tuning::FLOAT_COMPARE_EPSILON) return false;

        // Check min notional
        if (m.min_notional > 0.0 && price > 0.0) {
            if (q * price < m.min_notional - params::tuning::FP_EPSILON) return false;
        }

        if (adj_qty) *adj_qty = q;
        return true;
    }

    /**
     * Check order preconditions before placing an order.
     * Verifies connectivity, rate limits, and trading enablement.
     * @param order_type Type of order for logging (e.g., "market", "limit")
     * @return 0 on success, -1 if preconditions not met
     */
    int check_order_preconditions(const char* order_type) {
        if (!state_.running.load(std::memory_order_relaxed)) {
            log_warn(Traits::name, "order_precond", "%s order rejected: not connected", order_type);
            return -1;
        }
        if (!rest_allow()) {
            log_warn(Traits::name, "order_precond", "%s order rejected: rate limited", order_type);
            return -1;
        }
        return 0;
    }

    /**
     * Get a reference price from the order book for validation.
     * Used to estimate notional value for validation without requiring exact price.
     * @param venue_sym Venue-specific symbol
     * @param side "buy" or "sell"
     * @return Reference price (best bid for sell, best ask for buy), or 0 if unavailable
     */
    double get_book_reference_price(const std::string& venue_sym, const char* side) {
        const auto* entry = state_.sym_cache.lookup(venue_sym);
        if (!entry) {
            return 0.0;  // No book data available
        }
        hft::HftOrderBook* book_ptr = state_.get_book_fast(entry->instrument_id);
        if (!book_ptr) {
            return 0.0;
        }
        // Read lock-free BBO from HftOrderBook (avoids top-level copy)
        double bid = 0.0, bid_size = 0.0, ask = 0.0, ask_size = 0.0;
        if (!book_ptr->read_bbo(bid, bid_size, ask, ask_size)) {
            return 0.0;
        }
        // For buy orders, use best ask; for sell orders, use best bid
        if (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) {
            return ask;
        } else {
            return bid;
        }
    }

    // =========================================================================
    // Status Helpers (shared implementation)
    // =========================================================================
    void set_status(venue_conn_status_t status) {
        state_.status.store(status, std::memory_order_relaxed);
        if (state_.cb_status) {
            state_.cb_status(state_.venue_id, status, state_.cb_status_user);
        }
    }

    void emit_error(const char *msg) {
        state_.health.on_error();  // Track error in health scoring
        if (state_.cb_error) {
            state_.cb_error(state_.venue_id, msg, state_.cb_error_user);
        }
        log_event(Traits::name, "error", "%s", msg);
    }

    // Zero-copy overload: uses stack buffer for null-termination
    void emit_error(std::string_view msg) {
        char buf[params::buffers::ERROR_BUFFER_SIZE];
        size_t len = std::min(msg.size(), sizeof(buf) - 1);
        std::memcpy(buf, msg.data(), len);
        buf[len] = '\0';
        emit_error(buf);
    }

    [[gnu::always_inline]] inline void record_activity() {
        // HOT PATH OPTIMIZATION: Batch atomic operations every N messages
        // Reduces 5 atomics/message to 5 atomics/N messages (~500x reduction)
        thread_local uint64_t local_count = 0;
        thread_local uint64_t local_ts = 0;

        local_count++;
        local_ts = ticks_now_cycles();

        if ((local_count & (params::tuning::ATOMIC_BATCH_SIZE - 1)) == 0) [[unlikely]] {
            // Flush batched updates to atomics
            state_.conn_stats.msg_count.fetch_add(local_count, std::memory_order_relaxed);
            state_.conn_stats.last_activity_cycles.store(local_ts, std::memory_order_relaxed);
            state_.health.on_success();  // Batch health update too
            local_count = 0;

            // Check for 24-hour connection rotation
            check_connection_rotation();
        }
    }

    /**
     * Check if WebSocket connection needs rotation (24-hour limit on some venues).
     * Triggers graceful reconnect if connection age exceeds MAX_CONNECTION_AGE_NS.
     * Called periodically from record_activity() to avoid per-message overhead.
     */
    void check_connection_rotation() {
        if (!state_.should_rotate_connection()) return;

        uint64_t now = ticks_now_cycles();
        uint64_t connect_ts = state_.connect_time_cycles.load(std::memory_order_relaxed);
        uint64_t age_ns = (connect_ts > 0 && now > connect_ts) ? tsc_to_ns(now - connect_ts) : 0;
        uint64_t age_hrs = age_ns / (params::timing::NS_PER_SEC * 3600ULL);
        log_event(Traits::name, "conn_rotate", "connection age %llu hours, triggering reconnect",
                  static_cast<unsigned long long>(age_hrs));

        // Reset connect time to prevent repeated rotation attempts
        state_.connect_time_cycles.store(0, std::memory_order_relaxed);

        // Trigger graceful reconnect via WebSocket client
        if (state_.ws_client) {
            // Stop and restart - the WsClientAsync handles automatic reconnection
            state_.ws_epoch.fetch_add(1, std::memory_order_relaxed);
            state_.ws_client->restart();
        }
    }

    void request_book_resync(const char* reason, const char* symbol = nullptr) {
        static const uint64_t kMinIntervalCycles =
            ticks_ns_to_cycles(params::timing::MD_RESYNC_THROTTLE_NS);
        uint64_t now = ticks_now_cycles();
        uint64_t last = state_.last_md_resync_ns.load(std::memory_order_relaxed);
        if (now - last < kMinIntervalCycles) {
            return;
        }
        if (!state_.last_md_resync_ns.compare_exchange_strong(
                last, now, std::memory_order_relaxed, std::memory_order_relaxed)) {
            return;
        }

        const char* sym = (symbol && *symbol) ? symbol : "*";
        const char* why = (reason && *reason) ? reason : "unknown";
        log_warn(Traits::name, "book_resync", "reason=%s symbol=%s", why, sym);

        if (symbol && *symbol) {
            const auto* entry = state_.sym_cache.lookup(symbol);
            if (entry) {
                if (auto* book_ptr = state_.get_book_fast(entry->instrument_id)) {
                    book_ptr->clear();
                }
            }
        } else {
            for (auto* book_ptr : state_.books_vec) {
                if (book_ptr) {
                    book_ptr->clear();
                }
            }
        }

        state_.ws_epoch.fetch_add(1, std::memory_order_relaxed);
        if (state_.ws_client && state_.loop) {
            auto ws = state_.ws_client;
            state_.loop->post([ws]() {
                if (ws) {
                    ws->restart();
                }
            });
        } else if (state_.ws_client) {
            state_.ws_client->restart();
        }
    }

    /**
     * Fill quote struct with pre-resolved indices from symbol cache entry.
     * Call this in adapter quote handlers after sym_cache.lookup().
     * Enables zero-string hot path in on_quote() callback.
     */
    [[gnu::always_inline]] static inline void fill_quote_indices(venue_quote_t& quote, const SymbolEntry* entry) {
        if (entry && entry->resolved) [[likely]] {
            quote.i0 = entry->i0;
            quote.j0 = entry->j0;
            quote.indices_valid = 1;
        } else [[unlikely]] {
            quote.i0 = -1;
            quote.j0 = -1;
            quote.indices_valid = 0;
        }
    }

    [[gnu::always_inline]] inline void fill_symbol_fields(std::string_view venue_sym, const SymbolEntry* entry,
                            char* symbol_out, size_t symbol_out_len,
                            char* canonical_out, size_t canonical_out_len) {
        if (entry) [[likely]] {
            std::memcpy(symbol_out, entry->venue_sym, entry->venue_sym_len + 1);
            std::memcpy(canonical_out, entry->canonical, entry->canonical_len + 1);
            return;
        }

        fast_parse::copy_to_buffer(venue_sym, symbol_out, symbol_out_len);
        std::string canon = derived().symbol_from_venue(venue_sym);
        fast_parse::copy_to_buffer(canon, canonical_out, canonical_out_len);
    }

    [[gnu::always_inline]] inline void init_quote(venue_quote_t& quote, std::string_view venue_sym, const SymbolEntry* entry) {
        quote.venue_id = state_.venue_id;
        quote.instrument_id = entry ? entry->instrument_id : -1;
        quote.source = VENUE_QUOTE_SOURCE_UNKNOWN;
        fill_symbol_fields(venue_sym, entry, quote.symbol, sizeof(quote.symbol),
                           quote.canonical, sizeof(quote.canonical));
        fill_quote_indices(quote, entry);
        if (entry && entry->resolved) {
            venue::instrument_id_cache_store(state_.venue_id, entry->i0, entry->j0, entry->instrument_id);
        }
    }

    [[gnu::always_inline]] inline void init_trade(venue_trade_t& trade, std::string_view venue_sym, const SymbolEntry* entry) {
        trade.venue_id = state_.venue_id;
        trade.instrument_id = entry ? entry->instrument_id : -1;
        fill_symbol_fields(venue_sym, entry, trade.symbol, sizeof(trade.symbol),
                           trade.canonical, sizeof(trade.canonical));
    }

    [[gnu::always_inline]] inline void init_depth(venue_depth_t& depth, std::string_view venue_sym, const SymbolEntry* entry) {
        depth.venue_id = state_.venue_id;
        depth.instrument_id = entry ? entry->instrument_id : -1;
        depth.seq_start = 0;
        depth.seq_end = 0;
        fill_symbol_fields(venue_sym, entry, depth.symbol, sizeof(depth.symbol),
                           depth.canonical, sizeof(depth.canonical));
    }

    bool feed_stale_cycles(uint64_t stale_timeout_cycles) {
        if (stale_timeout_cycles == 0)
            return false;
        uint64_t last = state_.conn_stats.last_rx_cycles.load(std::memory_order_relaxed);
        if (last == 0) return false;
        uint64_t now = ticks_now_cycles();
        if (now > last && (now - last) > stale_timeout_cycles) {
            uint64_t age_ns = tsc_to_ns(now - last);
            uint64_t age_ms = age_ns / params::timing::NS_PER_MS;
            log_event(Traits::name, "stale_feed", "age_ms=%llu limit=%llu",
                      static_cast<unsigned long long>(age_ms),
                      static_cast<unsigned long long>(tsc_to_ns(stale_timeout_cycles) / params::timing::NS_PER_MS));
            return true;
        }
        return false;
    }

    bool feed_stale(uint64_t stale_timeout_ms) {
        return feed_stale_cycles(ticks_ms_to_cycles(stale_timeout_ms));
    }

    // =========================================================================
    // Preload Metadata (call BEFORE loop starts to avoid blocking)
    // =========================================================================
    // This performs all blocking HTTP operations that would otherwise happen
    // during connect(). Call this from main thread before starting loop.
    // Returns: PRELOAD_OK on success, or negative error code on failure
    int preload_metadata(const char **symbols, size_t n_symbols) {
        if (state_.metadata_preloaded.load(std::memory_order_relaxed)) {
            return PRELOAD_OK;  // Already preloaded
        }

        log_event(Traits::name, "preload", "starting HTTP operations for %zu symbols", n_symbols);

        // Store symbols for later use in connect_impl
        state_.preload_symbols.clear();
        state_.preload_symbols.reserve(n_symbols);
        for (size_t i = 0; i < n_symbols; ++i) {
            state_.preload_symbols.push_back(symbols[i]);
        }

        int result = PRELOAD_OK;

        // Initial time sync (blocking HTTP)
        if (!sync_time()) {
            log_warn(Traits::name, "preload_time_sync", "time sync failed");
            result = PRELOAD_ERR_TIME_SYNC;
            // Continue anyway - some venues work without time sync
        }

        // Load exchange info (blocking HTTP)
        derived().load_exchange_info(state_.preload_symbols);
        // Note: load_exchange_info doesn't return status, but metadata_preloaded
        // will be set regardless. Future improvement: add return code.

        // Load trading fees (blocking HTTP)
        derived().load_trading_fees();
        // Note: Same as above for fees

        state_.metadata_preloaded.store(true, std::memory_order_release);
        log_event(Traits::name, "preload", "completed - HTTP operations done (result=%d)", result);
        return result;
    }

    // =========================================================================
    // Connect/Disconnect Framework (shared boilerplate)
    // =========================================================================
    int connect_impl(const char **symbols, size_t n_symbols, int channels) {
        if (state_.running.load()) return -1; // Already connected

        // Build symbol list
        std::vector<std::string> sym_list;
        sym_list.reserve(n_symbols);
        for (size_t i = 0; i < n_symbols; ++i) {
            sym_list.push_back(symbols[i]);
        }

        // Require preload to avoid blocking the loop with HTTP ops.
        if (!state_.metadata_preloaded.load(std::memory_order_acquire)) {
            log_warn(Traits::name, "connect", "preload_metadata must be called before connect");
            return -1;
        }

        venue::instrument_id_cache_bump_generation(state_.venue_id);

        // Build symbol cache with pre-resolved indices for zero-string hot path
        // PRE-ALLOCATE BOOKS: O(1) hot path access via books_vec[instrument_id]
        {
            std::lock_guard<std::mutex> lock(state_.sub_mtx);
            state_.subscribed_symbols.clear();

            // Pre-allocate all books upfront for O(1) hot path access
            state_.preallocate_books(n_symbols);

            for (size_t i = 0; i < n_symbols; ++i) {
                std::string canonical = sym_to_canonical(symbols[i]);
                std::string venue_sym = derived().symbol_to_venue(canonical);
                state_.subscribed_symbols.insert(symbols[i]);
                state_.set_canonical_symbol(static_cast<int32_t>(i), canonical);

                // Resolve pair indices for zero-string hot path
                int16_t i0 = -1, j0 = -1;
                int8_t resolved = 0;
                if (state_.runtime_ctx_ptr) {
                    resolved_pair_t rp;
                    if (runtime_resolve_pair(state_.runtime_ctx_ptr, canonical.c_str(), &rp)) {
                        i0 = static_cast<int16_t>(rp.i0);
                        j0 = static_cast<int16_t>(rp.j0);
                        resolved = 1;
                    }
                }

                int cache_idx = state_.sym_cache.add(canonical, venue_sym, static_cast<int32_t>(i),
                                                     state_.venue_id, i0, j0, resolved);
                if (cache_idx < 0) {
                    log_warn(Traits::name, "sym_cache_full", "capacity=%zu symbol=%s",
                             state_.sym_cache.capacity(), canonical.c_str());
                } else {
                    log_event(Traits::name, "cache_add", "%s -> %s (id=%d, i0=%d, j0=%d, resolved=%d)",
                              canonical.c_str(), venue_sym.c_str(), static_cast<int>(i),
                              i0, j0, resolved);
                }
            }
            state_.subscribed_channels = channels;
            state_.seal_books();
        }

        // Build WebSocket URL and subscription payload (derived implements)
        std::string ws_url = derived().build_ws_url(sym_list, channels);
        std::string sub_payload = derived().build_subscribe_payload(sym_list, channels);

        set_status(VENUE_CONNECTING);

        // Create loop if not using shared one
        if (!state_.loop) {
            state_.loop_owner = std::make_unique<usockets_hft::Loop>();
            state_.loop = state_.loop_owner.get();
            state_.owns_loop = true;
        }
        if (state_.order_bus_id >= 0 && state_.loop) {
            order_bus::set_publish_router(state_.order_bus_id, &BaseAdapter::publish_on_loop, state_.loop);
        }

        // Create async WebSocket client (HFT-grade)
        state_.ws_client = std::make_shared<WsClientAsync>(
            *state_.loop,
            ws_url,
            [this](std::string_view msg) { enqueue_ws_ingress(msg); },
            [this](std::string_view err) { handle_ws_error(err); }
        );
        state_.ws_client->set_venue_id(state_.venue_id);
        state_.ws_client->set_ping_interval(state_.ws_ping_sec);
        state_.ws_client->set_on_connect([this]() { handle_ws_connected(); });
        derived().configure_ws_client(*state_.ws_client);

        // Handle newline-separated payloads (for exchanges requiring multiple messages)
        if (!sub_payload.empty()) {
            size_t start = 0;
            size_t end = sub_payload.find('\n');
            bool first = true;
            while (end != std::string::npos) {
                std::string msg = sub_payload.substr(start, end - start);
                if (!msg.empty()) {
                    if (first) {
                        state_.ws_client->set_write_payload(msg);
                        first = false;
                    } else {
                        state_.ws_client->add_write_payload(msg);
                    }
                }
                start = end + 1;
                end = sub_payload.find('\n', start);
            }
            // Handle remaining (or single payload case)
            std::string remaining = sub_payload.substr(start);
            if (!remaining.empty()) {
                if (first) {
                    state_.ws_client->set_write_payload(remaining);
                } else {
                    state_.ws_client->add_write_payload(remaining);
                }
            }
        }

        // Start async connection
        start_ws_ingress_worker();
        state_.running.store(true);
        state_.ws_connected.store(false, std::memory_order_relaxed);
        state_.ws_client->start();
        set_status(VENUE_CONNECTED);

        // Run loop in worker threads (only if we own it)
        if (state_.owns_loop) {
            const int num_threads = params::adapters::IO_THREAD_COUNT;
            for (int i = 0; i < num_threads; ++i) {
                state_.io_threads.emplace_back([this, i]() {
                    set_named_thread("io", i);
                    // CPU affinity: pin IO thread to configured core (Linux only)
                    if (state_.io_thread_core >= 0) {
                        pin_to_core(state_.io_thread_core + i);
                    }
                    state_.loop->run();
                });
            }
        }

        // NOTE: http_warm_connection() removed - it was causing OpenSSL contention
        // with WebSocket SSL operations on the loop thread, leading to freezes.
        // The first REST call will pay the TLS handshake cost (~100-200ms) but that's
        // acceptable to avoid freezing the entire event loop.

        return 0;
    }

    void disconnect_impl() {
        state_.ws_epoch.fetch_add(1, std::memory_order_relaxed);
        if (state_.ws_client) {
            state_.ws_client->stop();
            if (state_.loop) {
                state_.loop->sync();
            }
            state_.ws_client.reset();
        }
        stop_ws_ingress_worker();
        derived().on_disconnect();
        stop_rest_async_worker();

        {
            std::lock_guard<std::mutex> lock(state_.resync_mtx);
            if (state_.resync_thread.joinable()) {
                state_.resync_thread.join();
            }
        }
        state_.resync_in_progress.store(false, std::memory_order_relaxed);
        state_.ws_connected.store(false, std::memory_order_relaxed);

        if (state_.order_bus_id >= 0) {
            order_bus::set_publish_router(state_.order_bus_id, nullptr, nullptr);
        }
        if (state_.owns_loop) {
            if (state_.loop) {
                state_.loop->stop();
            }
            for (auto &t : state_.io_threads) {
                if (t.joinable()) t.join();
            }
            state_.io_threads.clear();
            state_.loop_owner.reset();
        }
        state_.loop = nullptr;
        state_.owns_loop = false;
        state_.running.store(false);
        set_status(VENUE_DISCONNECTED);
    }

    // =========================================================================
    // Statistics (shared implementation)
    // =========================================================================
    int is_connected() const { return state_.running.load() ? 1 : 0; }
    venue_conn_status_t get_status() const { return state_.status.load(); }
    uint64_t last_activity_cycles() const { return state_.conn_stats.last_activity_cycles.load(); }

    // Venue health status (for graceful degradation)
    int get_health_score() const { return state_.health.score.load(std::memory_order_relaxed); }
    bool is_venue_healthy() const { return state_.health.is_healthy(); }
    bool is_venue_degraded() const { return state_.health.is_degraded(); }
    bool is_venue_unhealthy() const { return state_.health.is_unhealthy(); }

    // Latency histogram access
    const LatencyHistogram& latency_histogram() const { return state_.latency_hist; }
    void record_latency_us(uint64_t latency_us) { state_.latency_hist.record(latency_us); }

    // Message deduplication
    void set_dedup_enabled(bool enabled) { state_.dedup_enabled = enabled; }
    bool is_duplicate_message(std::string_view msg) {
        return state_.dedup_enabled && state_.dedup.is_duplicate(msg);
    }

    double messages_per_sec() const {
        uint64_t count = state_.conn_stats.msg_count.load();
        uint64_t start = state_.conn_stats.msg_count_start.load();
        uint64_t now = ticks_now_cycles();
        uint64_t elapsed_ns = (now > start) ? tsc_to_ns(now - start) : 0;
        if (elapsed_ns == 0) return 0.0;
        return static_cast<double>(count) / (static_cast<double>(elapsed_ns) / params::timing::NS_TO_SEC_DIVISOR);
    }

    double get_taker_fee_bps() const { return state_.taker_fee_bps; }
    double get_maker_fee_bps() const { return state_.maker_fee_bps; }
    int64_t get_server_time_ms_impl() { return static_cast<int64_t>(server_time_ms()); }
    int64_t get_clock_drift_ms() const { return state_.time_offset_ms.load(); }
    int sync_clock_impl() { return sync_time() ? 0 : -1; }

    // Depth Snapshot methods - see base_adapter_depth.h
#include "base_adapter_depth.h"

    // =========================================================================
    // Required Hooks (derived must implement unless default is provided)
    // =========================================================================
    // std::string build_ws_url(const std::vector<std::string> &symbols, int channels);
    // std::string build_subscribe_payload(const std::vector<std::string> &symbols, int channels);
    // int64_t fetch_server_time_ms();
    // void handle_ws_message(std::string_view msg);
    // void load_exchange_info(const std::vector<std::string> &symbols);
    // void load_trading_fees();

    // Optional hooks (derived may override with exchange-specific implementation)
    // int subscribe_impl(const char **symbols, size_t n, int channels);
    // int unsubscribe_impl(const char **symbols, size_t n, int channels);
    // int get_balances(...);
    // int get_balance(...);
    // int place_market(...);
    // int place_limit(...);
    // int place_ioc(...);   // Immediate-or-Cancel - fills immediately, cancels unfilled
    // int place_fok(...);   // Fill-or-Kill - fill completely or reject
    // int cancel_order(...);
    // int get_open_orders(...);

    // =========================================================================
    // Default IOC/FOK implementations (can be overridden by derived)
    // =========================================================================

    // =========================================================================
    // Default Balance Implementation (shared - calls derived get_balances_impl)
    // =========================================================================

    /**
     * Default get_balance_impl - looks up a single currency from get_balances_impl.
     * Most adapters use this exact pattern. Override only if special handling needed.
     * Note: get_balances_impl() handles mutex internally, no double-locking here.
     */
    int get_balance_impl(const char* ccy, double* free, double* locked) {
        venue_balance_t balances[params::buffers::TEMP_BALANCE_ARRAY_SIZE];
        size_t n = 0;
        if (derived().get_balances_impl(balances, params::buffers::TEMP_BALANCE_ARRAY_SIZE, &n) != 0) return -1;
        for (size_t i = 0; i < n; ++i) {
            if (strcmp(balances[i].currency, ccy) == 0) {
                if (free) *free = balances[i].free;
                if (locked) *locked = balances[i].locked;
                return 0;
            }
        }
        // Currency not found in balances
        if (free) *free = 0.0;
        if (locked) *locked = 0.0;
        return -1;
    }

    // =========================================================================
    // Default IOC/FOK implementations (can be overridden by derived)
    // =========================================================================

    /**
     * Default place_ioc_impl - should be overridden by each adapter
     * with exchange-specific timeInForce parameter.
     * Returns -1 (not implemented) by default.
     */
    int place_ioc_impl(const char * /*symbol*/, const char * /*side*/,
                       double /*size*/, double /*price*/, venue_fill_t * /*out_fill*/) {
        log_event(Traits::name, "place_ioc", "NOT IMPLEMENTED - override in derived adapter");
        return -1;
    }

    /**
     * Default place_fok_impl - should be overridden by each adapter
     * with exchange-specific timeInForce parameter.
     * Returns -1 (not implemented) by default.
     */
    int place_fok_impl(const char * /*symbol*/, const char * /*side*/,
                       double /*size*/, double /*price*/, venue_fill_t * /*out_fill*/) {
        log_event(Traits::name, "place_fok", "NOT IMPLEMENTED - override in derived adapter");
        return -1;
    }

    // Async Order Operations - see base_adapter_async.h
#include "base_adapter_async.h"

    // =========================================================================
    // Default Dynamic Subscription (optional)
    // =========================================================================
    int subscribe_impl(const char** symbols, size_t n, int channels) {
        if (!symbols || n == 0 || !state_.ws_client) return -1;
        if (!state_.running.load(std::memory_order_relaxed)) return -1;

        std::vector<std::string> sym_list;
        sym_list.reserve(n);
        for (size_t i = 0; i < n; ++i) {
            if (!symbols[i]) continue;
            sym_list.push_back(sym_to_canonical(symbols[i]));
        }
        if (sym_list.empty()) return -1;

        std::string sub_payload = derived().build_subscribe_payload(sym_list, channels);
        if (sub_payload.empty()) return -1;

        bool sent = false;
        size_t start = 0;
        size_t end = sub_payload.find('\n');
        while (end != std::string::npos) {
            std::string msg = sub_payload.substr(start, end - start);
            if (!msg.empty()) {
                sent = state_.ws_client->send(std::move(msg)) || sent;
            }
            start = end + 1;
            end = sub_payload.find('\n', start);
        }
        std::string remaining = sub_payload.substr(start);
        if (!remaining.empty()) {
            sent = state_.ws_client->send(std::move(remaining)) || sent;
        }
        return sent ? 0 : -1;
    }
    int unsubscribe_impl(const char** /*symbols*/, size_t /*n*/, int /*channels*/) { return -1; }
    int subscribe_all_impl(const char* /*filter*/, int /*channels*/) { return -1; }

    // =========================================================================
    // Default WebSocket URL (optional)
    // =========================================================================
    std::string build_ws_url(const std::vector<std::string>& /*symbols*/, int /*channels*/) const {
        if (!state_.ws_url.empty()) return state_.ws_url;
        return Traits::default_ws_url;
    }

    // =========================================================================
    // Default Exchange Metadata (optional)
    // =========================================================================
    void load_exchange_info(const std::vector<std::string>& /*symbols*/) {}
    void load_trading_fees() {}
};

} // namespace adapter

// Include initialization helper (depends on BaseAdapter being defined)
#include "adapter_init.h"
