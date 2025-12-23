#pragma once
// BaseAdapter - CRTP base class for exchange adapters
// Eliminates ~60% duplicate code across adapters
// Zero virtual overhead on hot path using CRTP pattern

#include "../../core/venue_stream.h"
#include "../../core/venue_types.h"
#include "../../core/venue_symbol_normalizer.h"
#include "../../core/runtime.h"
#include "../../core/logger.h"
#include "../../core/timer.h"
#include "../../core/math_utils.h"
#include "http_client.h"
#include "ws_client_async.h"
#include "fast_parser.h"
#include "symbol_cache.h"
#include "flat_orderbook.h"

#include <string>
#include <string_view>
#include <vector>
#include <unordered_map>
#include <unordered_set>
#include <mutex>
#include <atomic>
#include <thread>
#include <memory>
#include <chrono>
#include <cstring>
#include <cmath>
#include <boost/asio/io_context.hpp>
#include <boost/asio/executor_work_guard.hpp>

namespace adapter {

// =============================================================================
// Adapter Traits - Specialized by each exchange
// =============================================================================
template<typename Derived>
struct AdapterTraits {
    // Must be specialized with:
    // static constexpr const char* name;
    // static constexpr const char* venue_key;
    // static constexpr const char* default_rest_url;
    // static constexpr const char* default_ws_url;
};

// =============================================================================
// CommonState - Shared state for all adapters
// =============================================================================
struct CommonState {
    // Config
    int venue_id{0};
    std::string rest_url;
    std::string ws_url;
    std::string api_key;
    std::string api_secret;
    std::string api_passphrase;  // Coinbase/KuCoin
    int ws_ping_sec{30};
    int depth_levels{20};
    double taker_fee_bps{0.0};
    double maker_fee_bps{0.0};

    // Connection - HFT-grade async WebSocket
    std::atomic<venue_conn_status_t> status{VENUE_DISCONNECTED};
    boost::asio::io_context *ioc{nullptr};
    bool owns_ioc{false};
    using work_guard_t = boost::asio::executor_work_guard<boost::asio::io_context::executor_type>;
    std::unique_ptr<work_guard_t> ioc_work;
    std::shared_ptr<WsClientAsync> ws_client;
    std::vector<std::thread> io_threads;
    std::atomic<bool> running{false};

    // Subscriptions
    std::unordered_set<std::string> subscribed_symbols;
    int subscribed_channels{0};
    std::mutex sub_mtx;

    // Order books (flat_map for cache-friendly access)
    struct OrderBook {
        uint64_t last_update_id{0};
        bool ready{false};
        flat_book::bids_t bids;
        flat_book::asks_t asks;
        OrderBook() { flat_book::reserve_levels(bids, asks, 50); }
    };
    std::unordered_map<std::string, OrderBook> books;
    std::mutex books_mtx;

    // Statistics
    std::atomic<uint64_t> last_activity_ns{0};
    std::atomic<uint64_t> msg_count{0};
    std::atomic<uint64_t> msg_count_start{0};

    // Callbacks
    on_quote_cb cb_quote{nullptr};
    void *cb_quote_user{nullptr};
    on_trade_cb cb_trade{nullptr};
    void *cb_trade_user{nullptr};
    on_depth_cb cb_depth{nullptr};
    void *cb_depth_user{nullptr};
    on_balance_cb cb_balance{nullptr};
    void *cb_balance_user{nullptr};
    on_order_cb cb_order{nullptr};
    void *cb_order_user{nullptr};
    on_fill_cb cb_fill{nullptr};
    void *cb_fill_user{nullptr};
    on_error_cb cb_error{nullptr};
    void *cb_error_user{nullptr};
    on_status_cb cb_status{nullptr};
    void *cb_status_user{nullptr};
    on_message_cb cb_message{nullptr};
    void *cb_message_user{nullptr};

    // Rate limiting (token bucket)
    double rest_tokens{0.0};
    uint64_t rest_last_ms{0};
    int rest_rate{20};
    int rest_burst{40};
    int rl_backoff_ms{0};
    std::mutex rl_mtx;

    // Time synchronization
    std::atomic<int64_t> time_offset_ms{0};
    std::atomic<uint64_t> last_time_sync_ms{0};

    // Instrument metadata for validation
    struct InstrumentMeta {
        double min_qty{0.0};
        double max_qty{0.0};
        double lot_step{0.0};
        double min_notional{0.0};
        double price_tick{0.0};
    };
    std::unordered_map<std::string, InstrumentMeta> meta;
    std::mutex meta_mtx;

    // HFT: Pre-computed symbol cache
    FastSymbolCache<64> sym_cache;

    // Zero-string hot path: Runtime context for resolving pair indices
    // Set this BEFORE calling connect() to enable pre-resolved indices
    runtime_ctx *runtime_ctx_ptr{nullptr};

    // Preload state: tracks whether blocking HTTP ops have been done
    // (sync_time, load_exchange_info, load_trading_fees)
    std::atomic<bool> metadata_preloaded{false};
    std::vector<std::string> preload_symbols;  // Symbols for deferred use in connect
};

// =============================================================================
// BaseAdapter - CRTP Base Class
// =============================================================================
template<typename Derived>
class BaseAdapter {
protected:
    using Traits = AdapterTraits<Derived>;
    CommonState state_;

    // CRTP helper
    Derived& derived() { return static_cast<Derived&>(*this); }
    const Derived& derived() const { return static_cast<const Derived&>(*this); }

    // Optional hook for per-venue WebSocket tuning (no-op by default)
    void configure_ws_client(WsClientAsync&) {}

public:
    virtual ~BaseAdapter() = default;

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

    void backoff_on_429() {
        std::lock_guard<std::mutex> lock(state_.rl_mtx);
        if (state_.rl_backoff_ms == 0)
            state_.rl_backoff_ms = 150;
        else
            state_.rl_backoff_ms = std::min(state_.rl_backoff_ms * 2, 1200);
        log_event(Traits::name, "backoff_429", "ms=%d", state_.rl_backoff_ms);
    }

    void decay_backoff() {
        std::lock_guard<std::mutex> lock(state_.rl_mtx);
        if (state_.rl_backoff_ms > 0) state_.rl_backoff_ms /= 2;
    }

    void sleep_backoff() {
        int ms;
        { std::lock_guard<std::mutex> lock(state_.rl_mtx); ms = state_.rl_backoff_ms; }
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

        decay_backoff();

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
        if (state_.cb_error) {
            state_.cb_error(state_.venue_id, msg, state_.cb_error_user);
        }
        log_event(Traits::name, "error", "%s", msg);
    }

    void record_activity() {
        state_.last_activity_ns.store(timer::mono_ns(), std::memory_order_relaxed);
        state_.msg_count.fetch_add(1, std::memory_order_relaxed);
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
    void preload_metadata(const char **symbols, size_t n_symbols) {
        if (state_.metadata_preloaded.load(std::memory_order_relaxed)) {
            return;  // Already preloaded
        }

        log_event(Traits::name, "preload", "starting HTTP operations for %zu symbols", n_symbols);

        // Store symbols for later use in connect_impl
        state_.preload_symbols.clear();
        state_.preload_symbols.reserve(n_symbols);
        for (size_t i = 0; i < n_symbols; ++i) {
            state_.preload_symbols.push_back(symbols[i]);
        }

        // Initial time sync (blocking HTTP)
        sync_time();

        // Load exchange info (blocking HTTP)
        derived().load_exchange_info(state_.preload_symbols);

        // Load trading fees (blocking HTTP)
        derived().load_trading_fees();

        state_.metadata_preloaded.store(true, std::memory_order_release);
        log_event(Traits::name, "preload", "completed - HTTP operations done");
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

        // If not preloaded, do blocking HTTP ops now (legacy path)
        // WARNING: This blocks the io_context if it's already running!
        if (!state_.metadata_preloaded.load(std::memory_order_acquire)) {
            log_event(Traits::name, "connect", "WARNING: preload not called, doing blocking HTTP ops");
            sync_time();
            derived().load_exchange_info(sym_list);
            derived().load_trading_fees();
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

                state_.sym_cache.add(canonical, venue_sym, static_cast<int32_t>(i),
                                     state_.venue_id, i0, j0, resolved);
                log_event(Traits::name, "cache_add", "%s -> %s (id=%d, i0=%d, j0=%d, resolved=%d)",
                          canonical.c_str(), venue_sym.c_str(), static_cast<int>(i),
                          i0, j0, resolved);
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

        // Create async WebSocket client (HFT-grade)
        state_.ws_client = std::make_shared<WsClientAsync>(
            *state_.ioc,
            ws_url,
            [this](std::string_view msg) { derived().handle_ws_message(msg); },
            [this](std::string_view err) { emit_error(std::string(err).c_str()); }
        );
        state_.ws_client->set_ping_interval(state_.ws_ping_sec);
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
        state_.ws_client->start();
        set_status(VENUE_CONNECTED);

        // Run io_context in worker threads (only if we own it)
        if (state_.owns_ioc) {
            const int num_threads = 2;
            for (int i = 0; i < num_threads; ++i) {
                state_.io_threads.emplace_back([this]() {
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
        if (state_.ws_client) {
            state_.ws_client->stop();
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
        state_.ws_client.reset();
        state_.running.store(false);
        set_status(VENUE_DISCONNECTED);
    }

    // =========================================================================
    // Statistics (shared implementation)
    // =========================================================================
    int is_connected() const { return state_.running.load() ? 1 : 0; }
    venue_conn_status_t get_status() const { return state_.status.load(); }
    uint64_t last_activity_ns() const { return state_.last_activity_ns.load(); }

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
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        auto &book = state_.books[venue_sym];
        book.bids.clear();
        book.asks.clear();
        for (size_t i = 0; i < n_bids; ++i) {
            book.bids[bids[i].price] = bids[i].size;
        }
        for (size_t i = 0; i < n_asks; ++i) {
            book.asks[asks[i].price] = asks[i].size;
        }
        book.ready = true;
    }

    int get_depth_snapshot(const char *symbol, venue_depth_level_t *bids, size_t *n_bids,
                           venue_depth_level_t *asks, size_t *n_asks, size_t max_levels) {
        std::string venue_sym = derived().symbol_to_venue(symbol);
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        auto it = state_.books.find(venue_sym);
        if (it == state_.books.end() || !it->second.ready) {
            *n_bids = 0;
            *n_asks = 0;
            return -1;
        }

        size_t bi = 0;
        for (auto &[px, qty] : it->second.bids) {
            if (bi >= max_levels) break;
            bids[bi].price = px;
            bids[bi].size = qty;
            bi++;
        }
        *n_bids = bi;

        size_t ai = 0;
        for (auto &[px, qty] : it->second.asks) {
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
     * Default place_market_async - not implemented.
     * Override in adapters with WebSocket order support.
     */
    async_order_t* place_market_async_impl(const char* /*symbol*/, const char* /*side*/,
                                            double /*size*/, on_async_order_cb /*cb*/, void* /*user*/) {
        log_event(Traits::name, "place_market_async", "NOT IMPLEMENTED - override in derived adapter");
        return nullptr;
    }

    /**
     * Default place_ioc_async - not implemented.
     * Override in adapters with WebSocket order support.
     */
    async_order_t* place_ioc_async_impl(const char* /*symbol*/, const char* /*side*/,
                                         double /*size*/, double /*price*/,
                                         on_async_order_cb /*cb*/, void* /*user*/) {
        log_event(Traits::name, "place_ioc_async", "NOT IMPLEMENTED - override in derived adapter");
        return nullptr;
    }

    /**
     * Poll async order status.
     * Returns the current status value from the order handle.
     */
    int poll_async_order_impl(async_order_t* order) {
        if (!order) return ASYNC_ORDER_ERROR;
        return order->status;
    }

    /**
     * Free async order handle.
     * Default implementation just deletes the handle.
     */
    void free_async_order_impl(async_order_t* order) {
        delete order;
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

// =============================================================================
// Helper: Initialize adapter state from config
// =============================================================================
template<typename AdapterClass>
void init_adapter_state(AdapterClass *adapter, const venue_config_t *cfg) {
    using Traits = AdapterTraits<AdapterClass>;
    auto &s = adapter->get_state();

    s.venue_id = cfg->venue_id;
    s.rest_url = cfg->rest_url ? cfg->rest_url : Traits::default_rest_url;
    s.ws_url = cfg->ws_url ? cfg->ws_url : Traits::default_ws_url;
    s.api_key = cfg->api_key ? cfg->api_key : "";
    s.api_secret = cfg->api_secret ? cfg->api_secret : "";
    s.api_passphrase = cfg->api_passphrase ? cfg->api_passphrase : "";
    s.ws_ping_sec = cfg->ws_ping_interval_sec > 0 ? cfg->ws_ping_interval_sec : 30;
    s.depth_levels = cfg->depth_levels > 0 ? cfg->depth_levels : 20;
    s.rest_rate = cfg->rate_limit_per_sec > 0 ? cfg->rate_limit_per_sec : Traits::default_rate_limit;
    s.rest_burst = cfg->rate_limit_burst > 0 ? cfg->rate_limit_burst : Traits::default_rate_burst;
    s.msg_count_start.store(timer::mono_ns());

    // HFT: Use shared io_context if provided
    if (cfg->shared_ioc) {
        s.ioc = static_cast<boost::asio::io_context *>(cfg->shared_ioc);
        s.owns_ioc = false;
    }
}

} // namespace adapter
