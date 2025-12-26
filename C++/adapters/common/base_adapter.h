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
#include "runtime/runtime.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/math_utils.h"
#include "http_client.h"
#include "order_event_bus.h"
#include "../order_event_bus/order_event_bus_core.h"
#include "ws_client_async.h"
#include "fast_parser.h"
#include "symbol_cache.h"
#include "flat_orderbook.h"
#include "hft_orderbook.h"
#include "async_order_pool.h"

// Modular components
#include "adapter_utils.h"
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
#include <thread>
#include <memory>
#include <chrono>
#include <cstring>
#include <condition_variable>
#include <utility>
#include <cmath>
#include <boost/asio/io_context.hpp>
#include <boost/asio/executor_work_guard.hpp>
#include <boost/asio/post.hpp>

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
    AsyncOrderPool<8> order_pool_;

    // CRTP helper
    Derived& derived() { return static_cast<Derived&>(*this); }
    const Derived& derived() const { return static_cast<const Derived&>(*this); }

    static void publish_on_ioc(const order_bus::OrderEvent& ev, void* user) {
        auto* ioc = static_cast<boost::asio::io_context*>(user);
        if (!ioc) return;
        boost::asio::post(*ioc, [ev]() {
            order_bus::publish_unchecked(ev);
        });
    }

    // Optional hook for per-venue WebSocket tuning (no-op by default)
    void configure_ws_client(WsClientAsync&) {}
    void on_disconnect() {}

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
            task.order->complete_time_ns = timer::mono_ns();
            task.order->error_msg = "REST async worker stopped";
            async_order_status_update(task.order, ASYNC_ORDER_REJECTED);
            if (task.callback) {
                task.callback(task.order, task.user);
            }
        }
    }

    void rest_async_worker_loop() {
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
            const int64_t ts_local = timer::mono_ns();

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_ns_local = ts_local;
            if (fill.order_id[0]) {
                ev.venue_order_id = fill.order_id;
            }

            if (rc != 0) {
                task.order->complete_time_ns = ts_local;
                task.order->error_msg = "REST order failed";
                async_order_status_update(task.order, ASYNC_ORDER_REJECTED);
                ev.type = OrderEventType::REJECTED;
                ev.error_code = -1;
            } else if (have_fill) {
                task.order->complete_time_ns = ts_local;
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
        ev.ts_ns_local = timer::mono_ns();
        queue_order_event(ev);
    }

    void queue_order_event(const OrderEvent& ev) {
        if (!state_.ioc || !state_.running.load(std::memory_order_relaxed)) {
            return;
        }
        // Convert adapter::OrderEvent to order_bus::OrderEvent and publish to per-venue bus
        // This eliminates the single-thread constraint of the old global bus
        order_bus::OrderEvent new_ev{};
        if (state_.order_bus_id < 0 || state_.order_bus_id >= order_bus::VENUE_COUNT) {
            return;
        }
        new_ev.venue_id = state_.order_bus_id;
        new_ev.ts_local = ev.ts_ns_local;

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
        new_ev.ts_exchange = ev.ts_ns_exchange;

        // Copy string fields (use order_bus helper)
        order_bus::copy_str(ev.client_order_id.c_str(), new_ev.client_order_id, sizeof(new_ev.client_order_id));
        order_bus::copy_str(ev.venue_order_id.c_str(), new_ev.venue_order_id, sizeof(new_ev.venue_order_id));
        if (!ev.symbol.empty()) {
            order_bus::copy_str(ev.symbol.c_str(), new_ev.symbol, sizeof(new_ev.symbol));
        }

        // Publish on the venue io_context thread to keep SPSC invariant
        boost::asio::post(*state_.ioc, [new_ev]() {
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
                constexpr size_t kMaxResyncOrders = 256;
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
                        ev.ts_ns_local = timer::mono_ns();
                        queue_order_event(ev);
                    }
                }

                OrderEvent done{};
                done.venue_id = state_.venue_id;
                done.type = OrderEventType::RESYNC_DONE;
                done.ts_ns_local = timer::mono_ns();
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
        state_.connect_time_ns.store(timer::mono_ns(), std::memory_order_relaxed);

        if (was_ever) {
            emit_order_event(OrderEventType::RECONNECT);
            if (start_resync()) {
                emit_order_event(OrderEventType::RESYNC_BEGIN);
            }
        }
    }

    void handle_ws_error(std::string_view err) {
        emit_error(err);  // Zero-copy: uses string_view overload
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
            double add = (state_.rest_rate * delta) / 1000.0;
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
            state_.rl_backoff_ms = 150;
        else
            state_.rl_backoff_ms = std::min(state_.rl_backoff_ms * 2, 5000);

        // Adaptive: increase base delay between requests
        state_.adaptive_delay_ms = std::min(state_.adaptive_delay_ms * 2,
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

        // Slowly reduce adaptive delay (1ms at a time for smooth ramp-down)
        if (state_.adaptive_delay_ms > CommonState::ADAPTIVE_MIN_MS) {
            state_.adaptive_delay_ms = std::max(CommonState::ADAPTIVE_MIN_MS,
                                                state_.adaptive_delay_ms - 1);
        }
    }

    void decay_backoff() {
        std::lock_guard<std::mutex> lock(state_.rl_mtx);
        if (state_.rl_backoff_ms > 0) state_.rl_backoff_ms /= 2;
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
        // Time sync happens during preload_metadata() before io_context starts.
        // If drift becomes stale, caller should use sync_clock() explicitly
        // (but NOT from io_context thread!)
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
        if (m.min_qty > 0.0 && q < m.min_qty - 1e-12) return false;
        if (m.max_qty > 0.0 && q > m.max_qty + 1e-12) return false;

        // Check min notional
        if (m.min_notional > 0.0 && price > 0.0) {
            if (q * price < m.min_notional - 1e-9) return false;
        }

        if (adj_qty) *adj_qty = q;
        return true;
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
        char buf[256];
        size_t len = std::min(msg.size(), sizeof(buf) - 1);
        std::memcpy(buf, msg.data(), len);
        buf[len] = '\0';
        emit_error(buf);
    }

    void record_activity() {
        state_.last_activity_ns.store(timer::mono_ns(), std::memory_order_relaxed);
        uint64_t count = state_.msg_count.fetch_add(1, std::memory_order_relaxed);

        // Update venue health on successful message
        state_.health.on_success();

        // Check for 24-hour connection rotation every ~1000 messages (avoid checking every tick)
        if ((count & 0x3FF) == 0) {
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

        uint64_t age_hrs = (timer::mono_ns() - state_.connect_time_ns.load(std::memory_order_relaxed))
                           / (3600ULL * 1'000'000'000ULL);
        log_event(Traits::name, "conn_rotate", "connection age %llu hours, triggering reconnect",
                  static_cast<unsigned long long>(age_hrs));

        // Reset connect time to prevent repeated rotation attempts
        state_.connect_time_ns.store(0, std::memory_order_relaxed);

        // Trigger graceful reconnect via WebSocket client
        if (state_.ws_client) {
            // Stop and restart - the WsClientAsync handles automatic reconnection
            state_.ws_client->stop();
            state_.ws_client->start();
        }
    }

    void request_book_resync(const char* reason, const char* symbol = nullptr) {
        constexpr uint64_t kMinIntervalNs = 1'000'000'000ULL;  // 1s throttle
        uint64_t now = timer::mono_ns();
        uint64_t last = state_.last_md_resync_ns.load(std::memory_order_relaxed);
        if (now - last < kMinIntervalNs) {
            return;
        }
        if (!state_.last_md_resync_ns.compare_exchange_strong(
                last, now, std::memory_order_relaxed, std::memory_order_relaxed)) {
            return;
        }

        const char* sym = (symbol && *symbol) ? symbol : "*";
        const char* why = (reason && *reason) ? reason : "unknown";
        log_warn(Traits::name, "book_resync", "reason=%s symbol=%s", why, sym);

        {
            std::lock_guard<std::mutex> lock(state_.books_mtx);
            if (symbol && *symbol) {
                auto it = state_.books.find(symbol);
                if (it != state_.books.end() && it->second) {
                    it->second->clear();
                }
            } else {
                for (auto& kv : state_.books) {
                    if (kv.second) {
                        kv.second->clear();
                    }
                }
            }
        }

        if (state_.ws_client && state_.ioc) {
            auto ws = state_.ws_client;
            boost::asio::post(*state_.ioc, [ws]() {
                if (ws) {
                    ws->stop();
                    ws->start();
                }
            });
        } else if (state_.ws_client) {
            state_.ws_client->stop();
            state_.ws_client->start();
        }
    }

    /**
     * Fill quote struct with pre-resolved indices from symbol cache entry.
     * Call this in adapter quote handlers after sym_cache.lookup().
     * Enables zero-string hot path in on_quote() callback.
     */
    static void fill_quote_indices(venue_quote_t& quote, const SymbolEntry* entry) {
        if (entry && entry->resolved) {
            quote.i0 = entry->i0;
            quote.j0 = entry->j0;
            quote.indices_valid = 1;
        } else {
            quote.i0 = -1;
            quote.j0 = -1;
            quote.indices_valid = 0;
        }
    }

    void fill_symbol_fields(std::string_view venue_sym, const SymbolEntry* entry,
                            char* symbol_out, size_t symbol_out_len,
                            char* canonical_out, size_t canonical_out_len) {
        if (entry) {
            std::memcpy(symbol_out, entry->venue_sym, entry->venue_sym_len + 1);
            std::memcpy(canonical_out, entry->canonical, entry->canonical_len + 1);
            return;
        }

        fast_parse::copy_to_buffer(venue_sym, symbol_out, symbol_out_len);
        std::string canon = derived().symbol_from_venue(venue_sym);
        fast_parse::copy_to_buffer(canon, canonical_out, canonical_out_len);
    }

    void init_quote(venue_quote_t& quote, std::string_view venue_sym, const SymbolEntry* entry) {
        quote.venue_id = state_.venue_id;
        quote.instrument_id = entry ? entry->instrument_id : -1;
        fill_symbol_fields(venue_sym, entry, quote.symbol, sizeof(quote.symbol),
                           quote.canonical, sizeof(quote.canonical));
        fill_quote_indices(quote, entry);
    }

    void init_trade(venue_trade_t& trade, std::string_view venue_sym, const SymbolEntry* entry) {
        trade.venue_id = state_.venue_id;
        trade.instrument_id = entry ? entry->instrument_id : -1;
        fill_symbol_fields(venue_sym, entry, trade.symbol, sizeof(trade.symbol),
                           trade.canonical, sizeof(trade.canonical));
    }

    void init_depth(venue_depth_t& depth, std::string_view venue_sym, const SymbolEntry* entry) {
        depth.venue_id = state_.venue_id;
        depth.instrument_id = entry ? entry->instrument_id : -1;
        fill_symbol_fields(venue_sym, entry, depth.symbol, sizeof(depth.symbol),
                           depth.canonical, sizeof(depth.canonical));
    }

    bool feed_stale(uint64_t stale_timeout_ms) {
        uint64_t last = state_.last_activity_ns.load(std::memory_order_relaxed);
        if (last == 0) return false;
        uint64_t age_ms = (timer::mono_ns() - last) / 1000000ULL;
        if (age_ms > stale_timeout_ms) {
            log_event(Traits::name, "stale_feed", "age_ms=%llu limit=%llu",
                      static_cast<unsigned long long>(age_ms),
                      static_cast<unsigned long long>(stale_timeout_ms));
            return true;
        }
        return false;
    }

    // =========================================================================
    // Preload Metadata (call BEFORE io_context starts to avoid blocking)
    // =========================================================================
    // This performs all blocking HTTP operations that would otherwise happen
    // during connect(). Call this from main thread before starting io_context.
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

        // Require preload to avoid blocking the io_context with HTTP ops.
        if (!state_.metadata_preloaded.load(std::memory_order_acquire)) {
            log_warn(Traits::name, "connect", "preload_metadata must be called before connect");
            return -1;
        }

        // Build symbol cache with pre-resolved indices for zero-string hot path
        {
            std::lock_guard<std::mutex> lock(state_.sub_mtx);
            state_.subscribed_symbols.clear();
            for (size_t i = 0; i < n_symbols; ++i) {
                std::string canonical = sym_to_canonical(symbols[i]);
                std::string venue_sym = derived().symbol_to_venue(canonical);
                state_.subscribed_symbols.insert(symbols[i]);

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
        }

        // Build WebSocket URL and subscription payload (derived implements)
        std::string ws_url = derived().build_ws_url(sym_list, channels);
        std::string sub_payload = derived().build_subscribe_payload(sym_list, channels);

        set_status(VENUE_CONNECTING);

        // Create io_context if not using shared one
        if (!state_.ioc) {
            state_.ioc = new boost::asio::io_context();
            state_.owns_ioc = true;
            state_.ioc_work = std::make_unique<CommonState::work_guard_t>(
                state_.ioc->get_executor());
        }
        if (state_.order_bus_id >= 0 && state_.ioc) {
            order_bus::set_publish_router(state_.order_bus_id, &BaseAdapter::publish_on_ioc, state_.ioc);
        }

        // Create async WebSocket client (HFT-grade)
        state_.ws_client = std::make_shared<WsClientAsync>(
            *state_.ioc,
            ws_url,
            [this](std::string_view msg) { derived().handle_ws_message(msg); },
            [this](std::string_view err) { handle_ws_error(err); }
        );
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
        state_.running.store(true);
        state_.ws_connected.store(false, std::memory_order_relaxed);
        state_.ws_client->start();
        set_status(VENUE_CONNECTED);

        // Run io_context in worker threads (only if we own it)
        if (state_.owns_ioc) {
            const int num_threads = 1;
            for (int i = 0; i < num_threads; ++i) {
                state_.io_threads.emplace_back([this, i]() {
                    // CPU affinity: pin IO thread to configured core (Linux only)
                    if (state_.io_thread_core >= 0) {
                        pin_to_core(state_.io_thread_core + i);
                    }
                    try {
                        state_.ioc->run();
                    } catch (const std::exception &e) {
                        log_event(Traits::name, "io_error", "%s", e.what());
                    }
                });
            }
        }

        // NOTE: http_warm_connection() removed - it was causing OpenSSL contention
        // with WebSocket SSL operations on the io_context thread, leading to freezes.
        // The first REST call will pay the TLS handshake cost (~100-200ms) but that's
        // acceptable to avoid freezing the entire event loop.

        return 0;
    }

    void disconnect_impl() {
        derived().on_disconnect();
        stop_rest_async_worker();
        if (state_.ws_client) {
            state_.ws_client->stop();
            if (state_.ioc) {
                state_.ioc->poll();
            }
            state_.ws_client.reset();
        }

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
        if (state_.owns_ioc) {
            state_.ioc_work.reset();
            if (state_.ioc) {
                state_.ioc->stop();
            }
            for (auto &t : state_.io_threads) {
                if (t.joinable()) t.join();
            }
            state_.io_threads.clear();
            delete state_.ioc;
        }
        state_.ioc = nullptr;
        state_.running.store(false);
        set_status(VENUE_DISCONNECTED);
    }

    // =========================================================================
    // Statistics (shared implementation)
    // =========================================================================
    int is_connected() const { return state_.running.load() ? 1 : 0; }
    venue_conn_status_t get_status() const { return state_.status.load(); }
    uint64_t last_activity_ns() const { return state_.last_activity_ns.load(); }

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
        uint64_t count = state_.msg_count.load();
        uint64_t start = state_.msg_count_start.load();
        uint64_t elapsed = timer::mono_ns() - start;
        if (elapsed == 0) return 0.0;
        return static_cast<double>(count) / (static_cast<double>(elapsed) / 1e9);
    }

    double get_taker_fee_bps() const { return state_.taker_fee_bps; }
    double get_maker_fee_bps() const { return state_.maker_fee_bps; }
    int64_t get_server_time_ms_impl() { return static_cast<int64_t>(server_time_ms()); }
    int64_t get_clock_drift_ms() const { return state_.time_offset_ms.load(); }
    int sync_clock_impl() { return sync_time() ? 0 : -1; }

    // =========================================================================
    // Depth Snapshot (shared implementation)
    // =========================================================================
    void submit_depth_image(const char *symbol, const venue_depth_level_t *bids, size_t n_bids,
                            const venue_depth_level_t *asks, size_t n_asks) {
        std::string venue_sym = derived().symbol_to_venue(symbol);

        // Get or create book (need lock for map access)
        hft::HftOrderBook* book_ptr = nullptr;
        {
            std::lock_guard<std::mutex> lock(state_.books_mtx);
            book_ptr = &state_.get_or_create_book(venue_sym);
        }

        // Update book using HftOrderBook batch update (handles double-buffering)
        std::vector<std::pair<double, double>> bid_updates, ask_updates;
        bid_updates.reserve(n_bids);
        ask_updates.reserve(n_asks);

        for (size_t i = 0; i < n_bids; ++i) {
            bid_updates.emplace_back(bids[i].price, bids[i].size);
        }
        for (size_t i = 0; i < n_asks; ++i) {
            ask_updates.emplace_back(asks[i].price, asks[i].size);
        }

        book_ptr->batch_update(bid_updates, ask_updates, true /* is_snapshot */);
    }

    int get_depth_snapshot(const char *symbol, venue_depth_level_t *bids, size_t *n_bids,
                           venue_depth_level_t *asks, size_t *n_asks, size_t max_levels) {
        std::string venue_sym = derived().symbol_to_venue(symbol);

        // Fast path: try lock-free top levels first (covers most sizing needs)
        hft::HftOrderBook* book_ptr = nullptr;
        {
            std::lock_guard<std::mutex> lock(state_.books_mtx);
            auto it = state_.books.find(venue_sym);
            if (it == state_.books.end() || !it->second) {
                *n_bids = 0;
                *n_asks = 0;
                return -1;
            }
            book_ptr = it->second.get();
        }
        // Lock released - now we can read lock-free

        if (!book_ptr->is_ready()) {
            *n_bids = 0;
            *n_asks = 0;
            return -1;
        }

        // If max_levels <= TOP_LEVELS, use lock-free seqlock path
        if (max_levels <= hft::TOP_LEVELS) {
            hft::TopLevels top;
            if (!book_ptr->read_top_levels(top)) {
                *n_bids = 0;
                *n_asks = 0;
                return -1;
            }

            size_t bi = std::min(static_cast<size_t>(top.bid_count), max_levels);
            for (size_t i = 0; i < bi; ++i) {
                bids[i].price = top.bid_prices[i];
                bids[i].size = top.bid_sizes[i];
            }
            *n_bids = bi;

            size_t ai = std::min(static_cast<size_t>(top.ask_count), max_levels);
            for (size_t i = 0; i < ai; ++i) {
                asks[i].price = top.ask_prices[i];
                asks[i].size = top.ask_sizes[i];
            }
            *n_asks = ai;

            return 0;
        }

        // Full depth path: read from front buffer (still lock-free due to double-buffer)
        const hft::FullBook& book = book_ptr->front();

        size_t bi = 0;
        for (const auto& [px, qty] : book.bids) {
            if (bi >= max_levels) break;
            bids[bi].price = px;
            bids[bi].size = qty;
            bi++;
        }
        *n_bids = bi;

        size_t ai = 0;
        for (const auto& [px, qty] : book.asks) {
            if (ai >= max_levels) break;
            asks[ai].price = px;
            asks[ai].size = qty;
            ai++;
        }
        *n_asks = ai;

        return 0;
    }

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
        venue_balance_t balances[100];
        size_t n = 0;
        if (derived().get_balances_impl(balances, 100, &n) != 0) return -1;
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

    // =========================================================================
    // Async Order Operations (default implementations)
    // =========================================================================
    // These defaults return nullptr (not supported). Adapters with WebSocket
    // order APIs (Binance, OKX, Bybit) override these with true async.
    // REST-only adapters can use a thread-pool wrapper for async behavior.

    /**
     * Default place_market_async - REST async wrapper.
     * Override in adapters with WebSocket order support.
     */
    async_order_t* place_market_async_impl(const char* symbol, const char* side,
                                            double size, on_async_order_cb cb, void* user) {
        if (!symbol || !side || !(size > 0.0)) {
            log_event(Traits::name, "place_market_async", "invalid args");
            return nullptr;
        }
        start_rest_async_worker();

        static std::atomic<uint64_t> s_order_id{1};
        // Use object pool (falls back to heap if exhausted)
        async_order_t* order = order_pool_.acquire();
        if (!order) order = new async_order_t{};
        order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
        order->venue_id = state_.venue_id;
        async_order_status_store(order, ASYNC_ORDER_PENDING);
        order->submit_time_ns = timer::mono_ns();
        order->user_data = user;

        RestAsyncTask task;
        task.type = RestAsyncType::Market;
        task.symbol = symbol;
        task.side = side;
        task.size = size;
        task.order = order;
        task.callback = cb;
        task.user = user;

        {
            std::lock_guard<std::mutex> lock(rest_async_mtx_);
            rest_async_queue_.push_back(std::move(task));
        }
        rest_async_cv_.notify_one();
        return order;
    }

    /**
     * Default place_ioc_async - REST async wrapper.
     * Override in adapters with WebSocket order support.
     */
    async_order_t* place_ioc_async_impl(const char* symbol, const char* side,
                                         double size, double price,
                                         on_async_order_cb cb, void* user) {
        if (!symbol || !side || !(size > 0.0) || !(price > 0.0)) {
            log_event(Traits::name, "place_ioc_async", "invalid args");
            return nullptr;
        }
        start_rest_async_worker();

        static std::atomic<uint64_t> s_order_id{1};
        // Use object pool (falls back to heap if exhausted)
        async_order_t* order = order_pool_.acquire();
        if (!order) order = new async_order_t{};
        order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
        order->venue_id = state_.venue_id;
        async_order_status_store(order, ASYNC_ORDER_PENDING);
        order->submit_time_ns = timer::mono_ns();
        order->user_data = user;

        RestAsyncTask task;
        task.type = RestAsyncType::Ioc;
        task.symbol = symbol;
        task.side = side;
        task.size = size;
        task.price = price;
        task.order = order;
        task.callback = cb;
        task.user = user;

        {
            std::lock_guard<std::mutex> lock(rest_async_mtx_);
            rest_async_queue_.push_back(std::move(task));
        }
        rest_async_cv_.notify_one();
        return order;
    }

    /**
     * Poll async order status.
     * Returns the current status value from the order handle.
     */
    int poll_async_order_impl(async_order_t* order) {
        return async_order_status_load(order);
    }

    /**
     * Free async order handle.
     * Returns to object pool or deletes if heap-allocated.
     */
    void free_async_order_impl(async_order_t* order) {
        order_pool_.release(order);  // Handles both pooled and heap-allocated
    }

    // =========================================================================
    // Default Dynamic Subscription (optional)
    // =========================================================================
    int subscribe_impl(const char** /*symbols*/, size_t /*n*/, int /*channels*/) { return -1; }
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
