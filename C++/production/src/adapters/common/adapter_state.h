#pragma once
// CommonState - Shared state for all exchange adapters
// Extracted from base_adapter.h for better organization

#include <string>
#include <string_view>
#include <unordered_map>
#include <unordered_set>
#include <mutex>
#include <atomic>
#include <thread>
#include <memory>

#include <boost/asio/io_context.hpp>
#include <boost/asio/executor_work_guard.hpp>

#include "venue/venue_stream.h"
#include "venue/venue_types.h"
#include "config/params.h"
#include "utils/timer.h"
#include "adapter_utils.h"
#include <websocket/ws_client_async.h>
#include "symbol_cache.h"
#include "orderbook/hft_orderbook.h"

// Adapter market-data diagnostics availability (non-uSockets)
#ifndef ADAPTER_MD_DIAG
#define ADAPTER_MD_DIAG 1
#endif

// Forward declarations
struct runtime_ctx;

namespace adapter {

// =============================================================================
// Transparent string hash for heterogeneous lookup (string_view -> string map)
// Enables O(1) lookup with string_view key without allocating std::string
// NOTE: Named BookStringHash to avoid conflict with FNV1aHash alias in symbol_cache.h
// =============================================================================
struct BookStringHash {
    using is_transparent = void;
    [[gnu::always_inline]] size_t operator()(std::string_view sv) const noexcept {
        return std::hash<std::string_view>{}(sv);
    }
    [[gnu::always_inline]] size_t operator()(const std::string& s) const noexcept {
        return std::hash<std::string_view>{}(std::string_view(s));
    }
    [[gnu::always_inline]] size_t operator()(const char* s) const noexcept {
        return std::hash<std::string_view>{}(std::string_view(s));
    }
};

// =============================================================================
// Market-data diagnostics (per instrument)
// =============================================================================
enum MdSubAckMask : uint8_t {
    MD_SUB_ACK_TICKER = 1u << 0,
    MD_SUB_ACK_L2 = 1u << 1,
    MD_SUB_ACK_TRADES = 1u << 2
};

enum class MdSupportState : uint8_t {
    Unknown = 0,
    Supported = 1,
    Unsupported = 2
};

enum class MdInvalidReason : uint8_t {
    None = 0,
    MissingBid,
    MissingAsk,
    NotReady,
    GapActive,
    ParseFail,
    NoBook,
    NoSymbolMap,
    Unsupported
};

struct MdDiag {
    std::atomic<uint64_t> last_quote_ns{0};
    std::atomic<uint64_t> last_l2_ns{0};
    std::atomic<uint64_t> last_trade_ns{0};
    std::atomic<uint64_t> last_invalid_ns{0};
    std::atomic<uint8_t> last_invalid_reason{static_cast<uint8_t>(MdInvalidReason::None)};
    std::atomic<uint8_t> sub_ack_mask{0};
    std::atomic<uint8_t> md_support{static_cast<uint8_t>(MdSupportState::Unknown)};

    MdDiag() = default;
    MdDiag(const MdDiag& other) noexcept {
        last_quote_ns.store(other.last_quote_ns.load(std::memory_order_relaxed), std::memory_order_relaxed);
        last_l2_ns.store(other.last_l2_ns.load(std::memory_order_relaxed), std::memory_order_relaxed);
        last_trade_ns.store(other.last_trade_ns.load(std::memory_order_relaxed), std::memory_order_relaxed);
        last_invalid_ns.store(other.last_invalid_ns.load(std::memory_order_relaxed), std::memory_order_relaxed);
        last_invalid_reason.store(other.last_invalid_reason.load(std::memory_order_relaxed), std::memory_order_relaxed);
        sub_ack_mask.store(other.sub_ack_mask.load(std::memory_order_relaxed), std::memory_order_relaxed);
        md_support.store(other.md_support.load(std::memory_order_relaxed), std::memory_order_relaxed);
    }
    MdDiag& operator=(const MdDiag& other) noexcept {
        if (this != &other) {
            last_quote_ns.store(other.last_quote_ns.load(std::memory_order_relaxed), std::memory_order_relaxed);
            last_l2_ns.store(other.last_l2_ns.load(std::memory_order_relaxed), std::memory_order_relaxed);
            last_trade_ns.store(other.last_trade_ns.load(std::memory_order_relaxed), std::memory_order_relaxed);
            last_invalid_ns.store(other.last_invalid_ns.load(std::memory_order_relaxed), std::memory_order_relaxed);
            last_invalid_reason.store(other.last_invalid_reason.load(std::memory_order_relaxed), std::memory_order_relaxed);
            sub_ack_mask.store(other.sub_ack_mask.load(std::memory_order_relaxed), std::memory_order_relaxed);
            md_support.store(other.md_support.load(std::memory_order_relaxed), std::memory_order_relaxed);
        }
        return *this;
    }
    MdDiag(MdDiag&& other) noexcept : MdDiag(other) {}
    MdDiag& operator=(MdDiag&& other) noexcept { return (*this = other); }
};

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
    bool ws_compression{false};       // permessage-deflate (default off for HFT)
    int ws_ping_sec{params::network::DEFAULT_PING_SEC};
    int depth_levels{params::buffers::DEPTH_LEVELS};
    int order_expire_ms{0};
    double taker_fee_bps{0.0};
    double maker_fee_bps{0.0};
    std::atomic<bool> fees_confirmed{false};

    // Connection - HFT-grade async WebSocket
    // Cache-line aligned to prevent false sharing
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<venue_conn_status_t> status{VENUE_DISCONNECTED};
    boost::asio::io_context *ioc{nullptr};
    bool owns_ioc{false};
    using work_guard_t = boost::asio::executor_work_guard<boost::asio::io_context::executor_type>;
    std::unique_ptr<work_guard_t> ioc_work;
    std::shared_ptr<WsClientAsync> ws_client;
    std::vector<std::thread> io_threads;
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<bool> running{false};
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<bool> ws_connected{false};
    std::atomic<bool> ws_ever_connected{false};  // Rarely accessed, can share line
    std::atomic<bool> resync_in_progress{false}; // Rarely accessed, can share line
    std::thread resync_thread;
    std::mutex resync_mtx;

    // 24-hour connection rotation (Binance, KuCoin, Gate.io requirement)
    alignas(params::tuning::CACHE_LINE * 2) std::atomic<uint64_t> connect_time_ns{0};
    static constexpr uint64_t MAX_CONNECTION_AGE_NS = params::timing::CONNECTION_MAX_AGE_NS;

    bool should_rotate_connection() const {
        uint64_t connect_ts = connect_time_ns.load(std::memory_order_relaxed);
        if (connect_ts == 0) return false;
        return (mono_ns_fast() - connect_ts) > MAX_CONNECTION_AGE_NS;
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
    // 2. COLD PATH: get_or_create_book(symbol) - hash lookup, requires books_mtx
    //
    // Memory ownership:
    // - books_storage owns all HftOrderBook instances (vector of unique_ptr)
    // - books_vec provides O(1) hot path access (raw pointers)
    // - books map provides backward-compatible symbol lookup (raw pointers)

    // Ownership: vector of unique_ptr owns all book instances
    std::vector<std::unique_ptr<hft::HftOrderBook>> books_storage;

    // HOT PATH: O(1) lookup by instrument_id (raw pointers into books_storage)
    std::vector<hft::HftOrderBook*> books_vec;

    // COLD PATH: symbol -> book lookup for backward compatibility
    std::unordered_map<std::string, hft::HftOrderBook*, BookStringHash, std::equal_to<>> books;
    std::mutex books_mtx;  // Only for map access (add/find), not for book reads
    std::vector<MdDiag> md_diag;

    // Pre-allocate books for all subscribed symbols (call during subscription)
    // This eliminates mutex lock and hash lookup on hot path
    void preallocate_books(size_t n_symbols) {
        std::lock_guard<std::mutex> lock(books_mtx);
        books_storage.reserve(n_symbols);
        books_vec.resize(n_symbols, nullptr);
        for (size_t i = 0; i < n_symbols; ++i) {
            books_storage.push_back(std::make_unique<hft::HftOrderBook>());
            books_vec[i] = books_storage.back().get();
        }
    }

    void init_md_diag(size_t n_symbols) {
        md_diag.clear();
        md_diag.resize(n_symbols);
    }

    // Link book to symbol in map (call after preallocate_books, during subscription)
    void link_book_to_symbol(int32_t instrument_id, std::string_view symbol) {
        if (instrument_id >= 0 && static_cast<size_t>(instrument_id) < books_vec.size()) {
            std::lock_guard<std::mutex> lock(books_mtx);
            auto book_ptr = books_vec[instrument_id];
            if (book_ptr) {
                books[std::string(symbol)] = book_ptr;
            }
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
                            flat_ob::FlatOrderbook& bids_out) noexcept {
        hft::HftOrderBook* book = get_book_fast(instrument_id);
        if (__builtin_expect(book != nullptr, 1)) {
            return book->read_flat_book(asks_out, bids_out);
        }
        return false;
    }

    // COLD PATH: Get or create book for symbol (call under books_mtx lock)
    // Accepts string_view for zero-allocation lookup
    hft::HftOrderBook& get_or_create_book(std::string_view symbol) {
        auto it = books.find(symbol);
        if (it == books.end()) [[unlikely]] {
            // Create new book in storage and add to both containers
            books_storage.push_back(std::make_unique<hft::HftOrderBook>());
            auto* book_ptr = books_storage.back().get();
            it = books.emplace(std::string(symbol), book_ptr).first;
        }
        return *it->second;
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
        // Warm any books created via cold path (backward compat)
        std::lock_guard<std::mutex> lock(books_mtx);
        for (const auto& [sym, book_ptr] : books) {
            if (book_ptr) {
                volatile double touch = book_ptr->front().best_bid();
                touch += book_ptr->front().best_ask();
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

    // Market-data resync throttle
    std::atomic<uint64_t> last_md_resync_ns{0};

    // Statistics - CACHE OPTIMIZED
    // Grouped into single cache-line aligned struct to prevent false sharing
    // between msg_count updates (hot) and ws_orders_fallback (cold)
    struct alignas(params::tuning::CACHE_LINE * 2) ConnectionStats {
        std::atomic<uint64_t> last_activity_ns{0};
        std::atomic<uint64_t> msg_count{0};
        std::atomic<uint64_t> msg_count_start{0};
        std::atomic<uint64_t> ws_orders_fallback{0};  // Count of WS->REST fallbacks
        uint64_t _pad[4]{};  // Pad to full 128 bytes (Apple Silicon cache line)
    };
    ConnectionStats conn_stats;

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
    std::unordered_map<std::string, InstrumentMeta, BookStringHash, std::equal_to<>> meta;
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
