#pragma once
// CommonState - Shared state for all exchange adapters
// Extracted from base_adapter.h for better organization

#include <string>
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
#include "utils/timer.h"
#include "adapter_utils.h"
#include "ws_client_async.h"
#include "symbol_cache.h"
#include "hft_orderbook.h"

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
    int ws_ping_sec{30};
    int depth_levels{5};
    double taker_fee_bps{0.0};
    double maker_fee_bps{0.0};

    // Connection - HFT-grade async WebSocket
    // Cache-line aligned to prevent false sharing (Apple Silicon = 128 bytes)
    alignas(128) std::atomic<venue_conn_status_t> status{VENUE_DISCONNECTED};
    boost::asio::io_context *ioc{nullptr};
    bool owns_ioc{false};
    using work_guard_t = boost::asio::executor_work_guard<boost::asio::io_context::executor_type>;
    std::unique_ptr<work_guard_t> ioc_work;
    std::shared_ptr<WsClientAsync> ws_client;
    std::vector<std::thread> io_threads;
    alignas(128) std::atomic<bool> running{false};
    alignas(128) std::atomic<bool> ws_connected{false};
    std::atomic<bool> ws_ever_connected{false};  // Rarely accessed, can share line
    std::atomic<bool> resync_in_progress{false}; // Rarely accessed, can share line
    std::thread resync_thread;
    std::mutex resync_mtx;

    // 24-hour connection rotation (Binance, KuCoin, Gate.io requirement)
    alignas(128) std::atomic<uint64_t> connect_time_ns{0};
    static constexpr uint64_t MAX_CONNECTION_AGE_NS = 23ULL * 3600 * 1'000'000'000; // 23 hours (1h safety margin)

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
    // - Uses transparent hash for string_view lookup without allocation
    std::unordered_map<std::string, std::unique_ptr<hft::HftOrderBook>, BookStringHash, std::equal_to<>> books;
    std::mutex books_mtx;  // Only for map access (add/find), not for book reads

    // Get or create book for symbol (call under books_mtx lock)
    // Accepts string_view for zero-allocation lookup on hot path
    hft::HftOrderBook& get_or_create_book(std::string_view symbol) {
        auto it = books.find(symbol);
        if (it == books.end()) [[unlikely]] {
            it = books.emplace(std::string(symbol), std::make_unique<hft::HftOrderBook>()).first;
        }
        return *it->second;
    }

    // Pre-allocate and warm cache for all subscribed symbols
    // Call AFTER subscription is sent to ensure books are hot for first tick
    // Safe: purely additive, no logic changes, worst case = slight memory overhead
    void warm_book_cache() {
        std::lock_guard<std::mutex> lock(books_mtx);
        for (const auto& sym : subscribed_symbols) {
            // Create book if not exists
            auto it = books.find(sym);
            if (it == books.end()) {
                it = books.emplace(sym, std::make_unique<hft::HftOrderBook>()).first;
            }
            // Touch memory pages to bring into cache
            auto& book = *it->second;
            volatile double touch = book.front().best_bid();
            touch += book.front().best_ask();
            (void)touch;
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

    // Statistics
    std::atomic<uint64_t> last_activity_ns{0};
    std::atomic<uint64_t> msg_count{0};
    std::atomic<uint64_t> msg_count_start{0};
    std::atomic<uint64_t> ws_orders_fallback{0};  // Count of WS->REST fallbacks

    // Venue health scoring for graceful degradation
    // Cache-line aligned to prevent false sharing with other CommonState fields
    struct alignas(128) VenueHealth {
        std::atomic<int> score{100};  // 0-100, higher is healthier
        std::atomic<uint64_t> success_count{0};
        std::atomic<uint64_t> timeout_count{0};
        std::atomic<uint64_t> error_count{0};
        static constexpr int HEALTHY_THRESHOLD = 50;
        static constexpr int DEGRADED_THRESHOLD = 25;

        void on_success() {
            success_count.fetch_add(1, std::memory_order_relaxed);
            int s = score.load(std::memory_order_relaxed);
            score.store(std::min(100, s + 1), std::memory_order_relaxed);
        }

        void on_timeout() {
            timeout_count.fetch_add(1, std::memory_order_relaxed);
            int s = score.load(std::memory_order_relaxed);
            score.store(std::max(0, s - 10), std::memory_order_relaxed);
        }

        void on_error() {
            error_count.fetch_add(1, std::memory_order_relaxed);
            int s = score.load(std::memory_order_relaxed);
            score.store(std::max(0, s - 5), std::memory_order_relaxed);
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
    MessageDeduplicator<1024> dedup;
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
    int rest_rate{20};
    int rest_burst{40};
    int rl_backoff_ms{0};
    int consecutive_429s{0};
    int adaptive_delay_ms{50};  // Adaptive request spacing
    static constexpr int ADAPTIVE_MIN_MS = 20;
    static constexpr int ADAPTIVE_MAX_MS = 2000;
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
    FastSymbolCache<1024> sym_cache;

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
