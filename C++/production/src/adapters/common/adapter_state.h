#pragma once
// CommonState - Shared state for all exchange adapters
// Extracted from base_adapter.h for better organization

#include <string>
#include <unordered_set>
#include <mutex>
#include <atomic>
#include <thread>
#include <memory>
#include <cstdint>

#include "hft/hft_loop.h"

#include "venue/venue_stream.h"
#include "venue/venue_types.h"
#include "config/params.h"
#include "utils/timer.h"
#include "utils/ticks.h"
#include "adapter_utils.h"
#include "Websocket/ws_client_async.h"
#include "Websocket/ws_ingress_ring.h"
#include "symbol_cache.h"
#include "orderbook/hft_orderbook.h"

// Forward declarations
struct runtime_ctx;

namespace adapter {

// =============================================================================
// CommonState - Shared state for all adapters
// =============================================================================
struct CommonState {
    // Config
    int venue_id{0};
    int order_bus_id{-1};  // order_bus venue id (0..N-1), derived from adapter name
    std::string rest_url;
    std::string ws_url;
    std::string api_key;
    std::string api_secret;
    std::string api_passphrase;  // Coinbase/KuCoin
    std::string ed25519_private_key;  // Binance Ed25519 signing
    bool use_fix{false};              // Use FIX API for order execution (Binance only)
    int ws_ping_sec{params::network::DEFAULT_PING_SEC};
    int depth_levels{params::buffers::DEPTH_LEVELS};
    double taker_fee_bps{0.0};
    double maker_fee_bps{0.0};

    // Connection - HFT-grade async WebSocket
    // Cache-line aligned to prevent false sharing
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<venue_conn_status_t> status{VENUE_DISCONNECTED};
    usockets_hft::Loop *loop{nullptr};
    bool owns_loop{false};
    std::unique_ptr<usockets_hft::Loop> loop_owner;
    std::shared_ptr<WsClientAsync> ws_client;
    std::vector<std::thread> io_threads;
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<bool> running{false};
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<bool> ws_connected{false};
    std::atomic<bool> ws_ever_connected{false};  // Rarely accessed, can share line
    std::atomic<bool> resync_in_progress{false}; // Rarely accessed, can share line
    std::thread resync_thread;
    std::mutex resync_mtx;

    // 24-hour connection rotation (Binance, KuCoin, Gate.io requirement)
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<uint64_t> connect_time_cycles{0};  // cycles
    static constexpr uint64_t MAX_CONNECTION_AGE_NS = params::timing::CONNECTION_MAX_AGE_NS;
    uint64_t max_connection_age_cycles{0};  // cached cycles (init-time)

    bool should_rotate_connection() const {
        uint64_t connect_ts = connect_time_cycles.load(std::memory_order_relaxed);
        if (connect_ts == 0) return false;
        uint64_t now = ticks_now_cycles();
        uint64_t max_age_cycles = max_connection_age_cycles;
        if (max_age_cycles == 0 || now <= connect_ts) return false;
        return (now - connect_ts) > max_age_cycles;
    }

    // Subscriptions
    std::unordered_set<std::string> subscribed_symbols;
    int subscribed_channels{0};
    std::mutex sub_mtx;

    // Order books (HFT-optimized: double-buffer + lock-free top levels)
    // - Readers never block (seqlock for top levels, atomic swap for full depth)
    // - Single writer (WS thread) updates back buffer, then swaps
    //
    // TWO ACCESS PATTERNS:
    // 1. HOT PATH: get_book_fast(instrument_id) - O(1) direct array access, NO LOCK
    //
    // Memory ownership:
    // - books_storage owns all HftOrderBook instances (vector of unique_ptr)
    // - books_vec provides O(1) hot path access (raw pointers)

    // Ownership: vector of unique_ptr owns all book instances
    std::vector<std::unique_ptr<hft::HftOrderBook>> books_storage;

    // HOT PATH: O(1) lookup by instrument_id (raw pointers into books_storage)
    std::vector<hft::HftOrderBook*> books_vec;

    std::atomic<bool> books_sealed{false};

    // Canonical symbol per instrument_id (used for resubscribe)
    std::vector<std::string> canonical_symbols;

    struct DepthHealth {
        std::atomic<uint32_t> miss_total{0};
        std::atomic<uint32_t> miss_streak{0};
        std::atomic<uint32_t> resubscribe_attempts{0};
        std::atomic<uint32_t> prune_count{0};
        std::atomic<uint8_t> pruned{0};
    };
    std::unique_ptr<DepthHealth[]> depth_health;

    // Pre-allocate books for all subscribed symbols (call during subscription)
    // This eliminates mutex lock and hash lookup on hot path
    void preallocate_books(size_t n_symbols) {
        books_sealed.store(false, std::memory_order_relaxed);
        books_storage.reserve(n_symbols);
        books_vec.resize(n_symbols, nullptr);
        canonical_symbols.clear();
        canonical_symbols.resize(n_symbols);
        depth_health.reset();
        if (n_symbols > 0) {
            depth_health = std::make_unique<DepthHealth[]>(n_symbols);
        }
        for (size_t i = 0; i < n_symbols; ++i) {
            books_storage.push_back(std::make_unique<hft::HftOrderBook>());
            books_vec[i] = books_storage.back().get();
        }
    }

    void set_canonical_symbol(int32_t instrument_id, std::string_view canonical) {
        if (instrument_id >= 0 && static_cast<size_t>(instrument_id) < canonical_symbols.size()) {
            canonical_symbols[static_cast<size_t>(instrument_id)] = std::string(canonical);
        }
    }

    const char* canonical_symbol(int32_t instrument_id) const noexcept {
        if (instrument_id < 0 || static_cast<size_t>(instrument_id) >= canonical_symbols.size()) {
            return nullptr;
        }
        const std::string& sym = canonical_symbols[static_cast<size_t>(instrument_id)];
        return sym.empty() ? nullptr : sym.c_str();
    }

    void seal_books() noexcept {
        books_sealed.store(true, std::memory_order_release);
    }

    bool books_are_sealed() const noexcept {
        return books_sealed.load(std::memory_order_acquire);
    }

    DepthHealth* depth_health_at(int32_t instrument_id) noexcept {
        if (instrument_id < 0 || static_cast<size_t>(instrument_id) >= books_vec.size()) {
            return nullptr;
        }
        return depth_health ? &depth_health[static_cast<size_t>(instrument_id)] : nullptr;
    }

    void record_depth_success(int32_t instrument_id) noexcept {
        DepthHealth* h = depth_health_at(instrument_id);
        if (!h) return;
        uint32_t streak = h->miss_streak.load(std::memory_order_relaxed);
        uint8_t pruned = h->pruned.load(std::memory_order_relaxed);
        if (streak == 0 && pruned == 0) return;
        if (streak != 0) {
            h->miss_streak.store(0, std::memory_order_relaxed);
        }
        if (pruned != 0) {
            h->pruned.store(0, std::memory_order_relaxed);
            h->miss_total.store(0, std::memory_order_relaxed);
            h->resubscribe_attempts.store(0, std::memory_order_relaxed);
        }
    }

    void record_depth_miss(int32_t instrument_id, venue_stream_t* stream) noexcept {
        DepthHealth* h = depth_health_at(instrument_id);
        if (!h) return;
        if (h->pruned.load(std::memory_order_relaxed) != 0) return;
        uint32_t total = h->miss_total.fetch_add(1, std::memory_order_relaxed) + 1;
        uint32_t streak = h->miss_streak.fetch_add(1, std::memory_order_relaxed) + 1;

        if (total >= params::tuning::DEPTH_MISS_PRUNE_AFTER) {
            if (h->pruned.exchange(1, std::memory_order_relaxed) == 0) {
                h->prune_count.fetch_add(1, std::memory_order_relaxed);
            }
            return;
        }

        if (!stream || !stream->subscribe) return;
        if (streak < params::tuning::DEPTH_MISS_RESUBSCRIBE_AFTER) return;

        const uint32_t stride = params::tuning::DEPTH_MISS_RESUBSCRIBE_STRIDE;
        if (stride > 0) {
            uint32_t offset = streak - params::tuning::DEPTH_MISS_RESUBSCRIBE_AFTER;
            if (offset % stride != 0) return;
        }

        uint32_t attempts = h->resubscribe_attempts.load(std::memory_order_relaxed);
        if (attempts >= params::tuning::DEPTH_RESUBSCRIBE_MAX_ATTEMPTS) return;

        const char* sym = canonical_symbol(instrument_id);
        if (!sym) return;
        const char* list[1] = {sym};
        if (stream->subscribe(stream, list, 1, CHANNEL_DEPTH) == 0) {
            h->resubscribe_attempts.fetch_add(1, std::memory_order_relaxed);
            h->miss_streak.store(0, std::memory_order_relaxed);
        }
    }

    // HOT PATH: O(1) book access by instrument_id - NO LOCK, NO HASH
    // Returns nullptr if instrument_id is out of range or not allocated
    [[gnu::hot, gnu::always_inline]]
    hft::HftOrderBook* get_book_fast(int32_t instrument_id) noexcept {
        if (__builtin_expect(instrument_id >= 0 &&
                             static_cast<size_t>(instrument_id) < books_vec.size(), 1)) {
            return books_vec[instrument_id];
        }
        return nullptr;
    }

    // =========================================================================
    // T3 FAST PATH: Pre-computed FlatOrderbook access for SIMD verification
    // =========================================================================
    // O(1) access to pre-computed asks/bids for T3 pair arb verification.
    // Eliminates: virtual dispatch, hash lookup, data copying, per-signal compute.
    // Returns false if book not found or not ready.
    [[gnu::hot, gnu::always_inline]]
    bool get_flat_book_fast(int32_t instrument_id,
                            flat_ob::FlatOrderbook& asks_out,
                            flat_ob::FlatOrderbook& bids_out,
                            venue_stream_t* stream = nullptr) noexcept {
        hft::HftOrderBook* book = get_book_fast(instrument_id);
        if (__builtin_expect(book != nullptr, 1)) {
            bool ok = book->read_flat_book(asks_out, bids_out);
            if (ok) {
                record_depth_success(instrument_id);
            } else {
                record_depth_miss(instrument_id, stream);
            }
            return ok;
        }
        record_depth_miss(instrument_id, stream);
        return false;
    }

    [[gnu::hot, gnu::always_inline]]
    bool get_flat_asks_fast(int32_t instrument_id,
                            flat_ob::FlatOrderbook& asks_out,
                            venue_stream_t* stream = nullptr) noexcept {
        hft::HftOrderBook* book = get_book_fast(instrument_id);
        if (__builtin_expect(book != nullptr, 1)) {
            bool ok = book->read_flat_asks(asks_out);
            if (ok) {
                record_depth_success(instrument_id);
            } else {
                record_depth_miss(instrument_id, stream);
            }
            return ok;
        }
        record_depth_miss(instrument_id, stream);
        return false;
    }

    [[gnu::hot, gnu::always_inline]]
    bool get_flat_bids_fast(int32_t instrument_id,
                            flat_ob::FlatOrderbook& bids_out,
                            venue_stream_t* stream = nullptr) noexcept {
        hft::HftOrderBook* book = get_book_fast(instrument_id);
        if (__builtin_expect(book != nullptr, 1)) {
            bool ok = book->read_flat_bids(bids_out);
            if (ok) {
                record_depth_success(instrument_id);
            } else {
                record_depth_miss(instrument_id, stream);
            }
            return ok;
        }
        record_depth_miss(instrument_id, stream);
        return false;
    }

    // Pre-allocate and warm cache for all subscribed symbols
    // Call AFTER subscription is sent to ensure books are hot for first tick
    // Now uses books_vec for O(1) access
    void warm_book_cache() {
        // Warm books_vec (hot path)
        for (auto* book : books_vec) {
            if (book) {
                volatile double touch = book->front().best_bid();
                touch += book->front().best_ask();
                (void)touch;
            }
        }
    }

    // Validate orderbook state (detect corruption)
    static bool validate_book(const hft::FullBook& book) {
        // Check for crossed book (best bid >= best ask)
        double best_bid = book.best_bid();
        double best_ask = book.best_ask();
        if (best_bid > 0.0 && best_ask > 0.0) {
            if (best_bid >= best_ask) {
                return false;  // Crossed!
            }
        }
        // Note: Negative qty check removed - SlotOrderBook handles this internally
        // (set_level with qty <= 0 triggers remove)
        return true;
    }

    // Market-data resync throttle (cycles)
    std::atomic<uint64_t> last_md_resync_ns{0};

    // Statistics - CACHE OPTIMIZED
    // Grouped into single cache-line aligned struct to prevent false sharing
    // between msg_count updates (hot) and ws_orders_fallback (cold)
    struct alignas(params::tuning::CACHE_LINE * 2) ConnectionStats {
        std::atomic<uint64_t> last_activity_cycles{0};  // cycles
        std::atomic<uint64_t> last_rx_cycles{0};  // cycles (RX liveness)
        std::atomic<uint64_t> msg_count{0};
        std::atomic<uint64_t> msg_count_start{0};   // cycles
        std::atomic<uint64_t> ws_orders_fallback{0};  // Count of WS->REST fallbacks
        uint64_t _pad[4]{};  // Pad to full 128 bytes (Apple Silicon cache line)
    };
    ConnectionStats conn_stats;

    struct alignas(params::tuning::CACHE_LINE * 2) WsIngressStats {
        std::atomic<uint64_t> enqueued{0};
        std::atomic<uint64_t> dequeued{0};
        std::atomic<uint64_t> dropped{0};
        std::atomic<uint64_t> max_depth{0};
        std::atomic<uint64_t> max_delay_cycles{0};
        std::atomic<uint64_t> max_msg_len_seen{0};
    };
    WsIngressStats ws_ingress_stats;
    using WsIngressRingT = WsIngressRing<params::buffers::WS_INGRESS_SLOT_BYTES,
                                         params::buffers::WS_INGRESS_RING_SIZE>;
    WsIngressRingT ws_ingress;
    std::atomic<bool> ws_ingress_running{false};
    std::thread ws_ingress_thread;
    std::atomic<uint64_t> ws_epoch{0};

    // Venue health scoring for graceful degradation
    // Cache-line aligned to prevent false sharing with other CommonState fields
    struct alignas(params::tuning::CACHE_LINE * 2) VenueHealth {
        std::atomic<int> score{params::health::INITIAL_HEALTH_SCORE};
        std::atomic<uint64_t> success_count{0};
        std::atomic<uint64_t> timeout_count{0};
        std::atomic<uint64_t> error_count{0};
        static constexpr int HEALTHY_THRESHOLD = params::health::HEALTHY_THRESHOLD;
        static constexpr int DEGRADED_THRESHOLD = params::health::DEGRADED_THRESHOLD;

        void on_success() {
            success_count.fetch_add(1, std::memory_order_relaxed);
            int s = score.load(std::memory_order_relaxed);
            score.store(std::min(params::health::INITIAL_HEALTH_SCORE, s + params::health::SCORE_SUCCESS_DELTA), std::memory_order_relaxed);
        }

        void on_timeout() {
            timeout_count.fetch_add(1, std::memory_order_relaxed);
            int s = score.load(std::memory_order_relaxed);
            score.store(std::max(0, s + params::health::SCORE_TIMEOUT_DELTA), std::memory_order_relaxed);
        }

        void on_error() {
            error_count.fetch_add(1, std::memory_order_relaxed);
            int s = score.load(std::memory_order_relaxed);
            score.store(std::max(0, s + params::health::SCORE_ERROR_DELTA), std::memory_order_relaxed);
        }

        bool is_healthy() const {
            return score.load(std::memory_order_relaxed) >= HEALTHY_THRESHOLD;
        }

        bool is_degraded() const {
            int s = score.load(std::memory_order_relaxed);
            return s < HEALTHY_THRESHOLD && s >= DEGRADED_THRESHOLD;
        }

        bool is_unhealthy() const {
            return score.load(std::memory_order_relaxed) < DEGRADED_THRESHOLD;
        }
    };
    VenueHealth health;

    // Message deduplication (optional - enable per-venue if needed)
    MessageDeduplicator<params::buffers::DEDUP_CAPACITY> dedup;
    bool dedup_enabled{false};

    // Latency histogram for monitoring
    LatencyHistogram latency_hist;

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

    // Rate limiting (token bucket + adaptive backoff)
    double rest_tokens{0.0};
    uint64_t rest_last_ms{0};
    int rest_rate{params::network::REST_RATE_PER_SEC};
    int rest_burst{params::network::REST_BURST};
    int rl_backoff_ms{0};
    int consecutive_429s{0};
    int adaptive_delay_ms{params::network::ADAPTIVE_INITIAL_MS};  // Adaptive request spacing
    static constexpr int ADAPTIVE_MIN_MS = params::network::ADAPTIVE_MIN_MS;
    static constexpr int ADAPTIVE_MAX_MS = params::network::ADAPTIVE_MAX_MS;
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
    std::atomic<bool> meta_sealed{false};  // Lock-free after metadata load complete

    // HFT: Pre-computed symbol cache
    FastSymbolCache<params::buffers::ADAPTER_SYMBOL_CACHE> sym_cache;

    // CPU affinity: core ID for IO thread (-1 = no pinning)
    int io_thread_core{-1};

    // Zero-string hot path: Runtime context for resolving pair indices
    // Set this BEFORE calling connect() to enable pre-resolved indices
    runtime_ctx *runtime_ctx_ptr{nullptr};

    // Preload state: tracks whether blocking HTTP ops have been done
    // (sync_time, load_exchange_info, load_trading_fees)
    std::atomic<bool> metadata_preloaded{false};
    std::vector<std::string> preload_symbols;  // Symbols for deferred use in connect
};

} // namespace adapter
