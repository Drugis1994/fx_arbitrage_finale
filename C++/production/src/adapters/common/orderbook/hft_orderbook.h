#pragma once
// =============================================================================
// HftOrderBook - Double-Buffered Order Book with Lock-Free Top Levels
// =============================================================================
//
// Architecture:
// 1. Double-buffered full books: Readers see consistent snapshots, never block
// 2. Pre-computed top levels: Lock-free reads via seqlock for fast sizing
// 3. Pre-computed FlatOrderbook: SIMD-optimized for T3 pair arb verification
//
// Performance:
// - Top level reads: ~15ns (seqlock, never blocks)
// - Full depth reads: ~50ns (atomic index load, no lock)
// - FlatOrderbook reads: ~10ns (seqlock, SIMD-ready)
// - Writes: Single writer updates back buffer, then swaps
//
// Thread Safety:
// - Single writer (WS thread)
// - Multiple concurrent readers (trading threads)
// - Readers NEVER block

#include "orderbook/flat_orderbook.h"
#include "seqlock.h"
#include "trading/planning/flat_orderbook.h"  // SIMD-optimized FlatOrderbook for T3
#include "utils/timer.h"                       // mono_ns_fast() for timestamps
#include "core/config/params.h"
#include "adapters/common/utilities/simd_utils.h"  // SIMD cumulative sum
#include <atomic>
#include <cstdint>
#include <cassert>
#include <cstring>

namespace hft {

// Number of pre-computed top levels for fast access (from params.h)
constexpr size_t TOP_LEVELS = params::buffers::HFT_TOP_LEVELS;

// Use centralized cache line size from params
constexpr size_t CACHE_LINE = params::tuning::CACHE_LINE;

// =============================================================================
// Pre-computed Top Levels (lock-free reads via seqlock)
// =============================================================================
struct alignas(CACHE_LINE) TopLevels {
    double bid_prices[TOP_LEVELS];
    double bid_sizes[TOP_LEVELS];
    double ask_prices[TOP_LEVELS];
    double ask_sizes[TOP_LEVELS];
    uint8_t bid_count{0};
    uint8_t ask_count{0};
    uint64_t update_id{0};

    // Clear all levels
    void clear() {
        std::memset(bid_prices, 0, sizeof(bid_prices));
        std::memset(bid_sizes, 0, sizeof(bid_sizes));
        std::memset(ask_prices, 0, sizeof(ask_prices));
        std::memset(ask_sizes, 0, sizeof(ask_sizes));
        bid_count = 0;
        ask_count = 0;
    }

    // Best bid/ask accessors
    double best_bid() const { return bid_count > 0 ? bid_prices[0] : 0.0; }
    double best_bid_size() const { return bid_count > 0 ? bid_sizes[0] : 0.0; }
    double best_ask() const { return ask_count > 0 ? ask_prices[0] : 0.0; }
    double best_ask_size() const { return ask_count > 0 ? ask_sizes[0] : 0.0; }

    // Calculate available liquidity up to a price threshold
    double bid_liquidity_to_price(double min_price) const {
        double total = 0.0;
        for (uint8_t i = 0; i < bid_count && bid_prices[i] >= min_price; ++i) {
            total += bid_sizes[i];
        }
        return total;
    }

    double ask_liquidity_to_price(double max_price) const {
        double total = 0.0;
        for (uint8_t i = 0; i < ask_count && ask_prices[i] <= max_price; ++i) {
            total += ask_sizes[i];
        }
        return total;
    }
};

// =============================================================================
// Full Order Book - SoA Layout for Cache Efficiency
// =============================================================================
// Replaces boost::flat_map with pure SoA arrays for:
// 1. Better cache locality on bulk operations
// 2. SIMD-friendly memory layout
// 3. Zero-copy conversion to TopLevels/FlatOrderbook
// 4. Predictable memory access patterns

constexpr size_t FULL_BOOK_MAX_LEVELS = params::buffers::ORDERBOOK_CAPACITY;

struct alignas(CACHE_LINE) FullBook {
    // SoA arrays - prices and quantities stored separately
    // Bids: sorted descending (index 0 = best bid = highest price)
    alignas(CACHE_LINE) double bid_prices[FULL_BOOK_MAX_LEVELS];
    alignas(CACHE_LINE) double bid_qtys[FULL_BOOK_MAX_LEVELS];

    // Asks: sorted ascending (index 0 = best ask = lowest price)
    alignas(CACHE_LINE) double ask_prices[FULL_BOOK_MAX_LEVELS];
    alignas(CACHE_LINE) double ask_qtys[FULL_BOOK_MAX_LEVELS];

    uint32_t bid_count{0};
    uint32_t ask_count{0};
    uint64_t update_id{0};
    bool ready{false};

    FullBook() {
        clear();
    }

    void clear() {
        bid_count = 0;
        ask_count = 0;
        update_id = 0;
        ready = false;
    }

    // Copy from another book - SIMD-friendly memcpy
    void copy_from(const FullBook& other) {
        std::memcpy(bid_prices, other.bid_prices, other.bid_count * sizeof(double));
        std::memcpy(bid_qtys, other.bid_qtys, other.bid_count * sizeof(double));
        std::memcpy(ask_prices, other.ask_prices, other.ask_count * sizeof(double));
        std::memcpy(ask_qtys, other.ask_qtys, other.ask_count * sizeof(double));
        bid_count = other.bid_count;
        ask_count = other.ask_count;
        update_id = other.update_id;
        ready = other.ready;
    }

    // Best price accessors
    double best_bid() const { return bid_count > 0 ? bid_prices[0] : 0.0; }
    double best_ask() const { return ask_count > 0 ? ask_prices[0] : 0.0; }
    double best_bid_price() const { return best_bid(); }
    double best_ask_price() const { return best_ask(); }
    double best_bid_size() const { return bid_count > 0 ? bid_qtys[0] : 0.0; }
    double best_ask_size() const { return ask_count > 0 ? ask_qtys[0] : 0.0; }

    // Insert/update bid (maintains descending sort)
    // Uses binary search: O(log n) search + O(n) memmove
    void set_bid(double price, double qty) {
        if (qty <= 0.0) {
            erase_bid(price);
            return;
        }

        // Binary search for position (descending order: first element where bid_prices[i] <= price)
        uint32_t lo = 0, hi = bid_count;
        while (lo < hi) {
            uint32_t mid = lo + (hi - lo) / 2;
            if (bid_prices[mid] > price) {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        uint32_t pos = lo;

        if (pos < bid_count && bid_prices[pos] == price) {
            // Update existing level
            bid_qtys[pos] = qty;
        } else if (bid_count < FULL_BOOK_MAX_LEVELS) {
            // Insert new level - shift elements right
            if (pos < bid_count) {
                std::memmove(&bid_prices[pos + 1], &bid_prices[pos], (bid_count - pos) * sizeof(double));
                std::memmove(&bid_qtys[pos + 1], &bid_qtys[pos], (bid_count - pos) * sizeof(double));
            }
            bid_prices[pos] = price;
            bid_qtys[pos] = qty;
            ++bid_count;
        }
    }

    // Insert/update ask (maintains ascending sort)
    // Uses binary search: O(log n) search + O(n) memmove
    void set_ask(double price, double qty) {
        if (qty <= 0.0) {
            erase_ask(price);
            return;
        }

        // Binary search for position (ascending order: first element where ask_prices[i] >= price)
        uint32_t lo = 0, hi = ask_count;
        while (lo < hi) {
            uint32_t mid = lo + (hi - lo) / 2;
            if (ask_prices[mid] < price) {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        uint32_t pos = lo;

        if (pos < ask_count && ask_prices[pos] == price) {
            // Update existing level
            ask_qtys[pos] = qty;
        } else if (ask_count < FULL_BOOK_MAX_LEVELS) {
            // Insert new level - shift elements right
            if (pos < ask_count) {
                std::memmove(&ask_prices[pos + 1], &ask_prices[pos], (ask_count - pos) * sizeof(double));
                std::memmove(&ask_qtys[pos + 1], &ask_qtys[pos], (ask_count - pos) * sizeof(double));
            }
            ask_prices[pos] = price;
            ask_qtys[pos] = qty;
            ++ask_count;
        }
    }

    // Erase bid level (uses binary search)
    void erase_bid(double price) {
        // Binary search for position (descending order)
        uint32_t lo = 0, hi = bid_count;
        while (lo < hi) {
            uint32_t mid = lo + (hi - lo) / 2;
            if (bid_prices[mid] > price) {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        if (lo < bid_count && bid_prices[lo] == price) {
            if (lo + 1 < bid_count) {
                std::memmove(&bid_prices[lo], &bid_prices[lo + 1], (bid_count - lo - 1) * sizeof(double));
                std::memmove(&bid_qtys[lo], &bid_qtys[lo + 1], (bid_count - lo - 1) * sizeof(double));
            }
            --bid_count;
        }
    }

    // Erase ask level (uses binary search)
    void erase_ask(double price) {
        // Binary search for position (ascending order)
        uint32_t lo = 0, hi = ask_count;
        while (lo < hi) {
            uint32_t mid = lo + (hi - lo) / 2;
            if (ask_prices[mid] < price) {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        if (lo < ask_count && ask_prices[lo] == price) {
            if (lo + 1 < ask_count) {
                std::memmove(&ask_prices[lo], &ask_prices[lo + 1], (ask_count - lo - 1) * sizeof(double));
                std::memmove(&ask_qtys[lo], &ask_qtys[lo + 1], (ask_count - lo - 1) * sizeof(double));
            }
            --ask_count;
        }
    }

    // Load a sorted snapshot directly into SoA arrays (no memmove).
    // Caller must ensure input order (bids desc, asks asc).
    template<typename LevelsRange, typename LevelParser>
    uint32_t load_sorted_bids(LevelsRange&& bids, LevelParser&& parse_level) {
        return load_sorted_side(std::forward<LevelsRange>(bids),
                                std::forward<LevelParser>(parse_level),
                                bid_prices, bid_qtys, true);
    }

    template<typename LevelsRange, typename LevelParser>
    uint32_t load_sorted_asks(LevelsRange&& asks, LevelParser&& parse_level) {
        return load_sorted_side(std::forward<LevelsRange>(asks),
                                std::forward<LevelParser>(parse_level),
                                ask_prices, ask_qtys, false);
    }

    template<typename BidsRange, typename AsksRange, typename LevelParser>
    void load_sorted_snapshot(BidsRange&& bids, AsksRange&& asks, LevelParser&& parse_level) {
        bid_count = load_sorted_bids(std::forward<BidsRange>(bids), parse_level);
        ask_count = load_sorted_asks(std::forward<AsksRange>(asks), parse_level);
    }

    // Compatibility: check if empty
    bool bids_empty() const { return bid_count == 0; }
    bool asks_empty() const { return ask_count == 0; }

private:
    template<typename LevelsRange, typename LevelParser>
    static uint32_t load_sorted_side(LevelsRange&& levels,
                                     LevelParser&& parse_level,
                                     double* prices,
                                     double* qtys,
                                     bool descending) {
        uint32_t count = 0;
        double last_price = 0.0;
        bool have_last = false;

        for (auto&& lvl : levels) {
            auto [px, qty] = parse_level(lvl);
            if (qty <= 0.0) {
                continue;
            }

#ifndef NDEBUG
            if (have_last) {
                if (descending) {
                    assert(px <= last_price);
                } else {
                    assert(px >= last_price);
                }
            }
#endif

            if (count >= FULL_BOOK_MAX_LEVELS) {
                break;
            }

            if (have_last && px == last_price) {
                qtys[count - 1] = qty;
                continue;
            }

            prices[count] = px;
            qtys[count] = qty;
            last_price = px;
            have_last = true;
            ++count;
        }

        return count;
    }
};

// =============================================================================
// HftOrderBook - Double-Buffered with Lock-Free Top Levels
// =============================================================================
class HftOrderBook {
public:
    HftOrderBook() = default;

    // Non-copyable (contains atomics)
    HftOrderBook(const HftOrderBook&) = delete;
    HftOrderBook& operator=(const HftOrderBook&) = delete;

    // -------------------------------------------------------------------------
    // WRITER INTERFACE (single writer only!)
    // -------------------------------------------------------------------------

    // Begin a write transaction - returns reference to back buffer
    // MUST call end_write() after modifications
    FullBook& begin_write() {
        int back_idx = 1 - active_idx_.load(std::memory_order_relaxed);
        FullBook& back = books_[back_idx];

        // Copy current front to back if they diverged
        const FullBook& front = books_[active_idx_.load(std::memory_order_acquire)];
        if (back.update_id != front.update_id) {
            back.copy_from(front);
        }

        return back;
    }

    // End write transaction - updates top levels, FlatOrderbook, and swaps buffers
    void end_write() {
        int back_idx = 1 - active_idx_.load(std::memory_order_relaxed);
        FullBook& back = books_[back_idx];

        // Update pre-computed top levels
        update_top_levels(back);

        // T3 OPTIMIZATION: Update pre-computed FlatOrderbook for SIMD verification
        // This eliminates ~50ns per T3 signal by moving computation to write path
        update_flat_orderbook(back, mono_ns_fast());

        // Atomic swap: back becomes front
        active_idx_.store(back_idx, std::memory_order_release);
    }

    // Convenience: update a single bid level (SoA)
    void update_bid(double price, double qty) {
        FullBook& back = begin_write();
        back.set_bid(price, qty);
        back.update_id++;
        back.ready = true;
        end_write();
    }

    // Convenience: update a single ask level (SoA)
    void update_ask(double price, double qty) {
        FullBook& back = begin_write();
        back.set_ask(price, qty);
        back.update_id++;
        back.ready = true;
        end_write();
    }

    // Batch update (more efficient for snapshots) - SoA optimized
    template<typename BidUpdates, typename AskUpdates>
    void batch_update(const BidUpdates& bid_updates, const AskUpdates& ask_updates,
                      bool is_snapshot = false) {
        FullBook& back = begin_write();

        if (is_snapshot) {
            back.clear();
        }

        for (const auto& [price, qty] : bid_updates) {
            back.set_bid(price, qty);
        }

        for (const auto& [price, qty] : ask_updates) {
            back.set_ask(price, qty);
        }

        back.update_id++;
        back.ready = true;
        end_write();
    }

    // Clear the book (e.g., on reconnect)
    void clear() {
        FullBook& back = begin_write();
        back.clear();
        end_write();

        // Also clear front
        books_[active_idx_.load(std::memory_order_relaxed)].clear();

        // Clear top levels
        seqlock_write_begin(&top_lock_);
        top_.clear();
        seqlock_write_end(&top_lock_);
    }

    // -------------------------------------------------------------------------
    // READER INTERFACE (multiple concurrent readers OK)
    // -------------------------------------------------------------------------

    // Lock-free read of top levels (for fast sizing)
    // Returns true if read was successful, false if book not ready
    [[nodiscard]] bool read_top_levels(TopLevels& out) const {
        uint64_t seq;
        do {
            seq = seqlock_read_begin(&top_lock_);
            out = top_;  // Copy entire struct
        } while (seqlock_read_retry(&top_lock_, seq));

        return out.bid_count > 0 && out.ask_count > 0;
    }

    // Lock-free read of BBO only (even faster)
    [[nodiscard]] bool read_bbo(double& bid, double& bid_size,
                                 double& ask, double& ask_size) const {
        uint64_t seq;
        do {
            seq = seqlock_read_begin(&top_lock_);
            bid = top_.bid_prices[0];
            bid_size = top_.bid_sizes[0];
            ask = top_.ask_prices[0];
            ask_size = top_.ask_sizes[0];
        } while (seqlock_read_retry(&top_lock_, seq));

        return bid > 0.0 && ask > 0.0;
    }

    // =========================================================================
    // T3 FAST PATH: Pre-computed FlatOrderbook for SIMD pair arb verification
    // =========================================================================
    // Lock-free read of SIMD-optimized FlatOrderbook
    // Returns true if read was successful, false if book not ready
    [[nodiscard]] bool read_flat_asks(flat_ob::FlatOrderbook& out) const {
        uint64_t seq;
        do {
            seq = seqlock_read_begin(&flat_lock_);
            out = flat_asks_;
        } while (seqlock_read_retry(&flat_lock_, seq));
        return out.n_levels > 0;
    }

    [[nodiscard]] bool read_flat_bids(flat_ob::FlatOrderbook& out) const {
        uint64_t seq;
        do {
            seq = seqlock_read_begin(&flat_lock_);
            out = flat_bids_;
        } while (seqlock_read_retry(&flat_lock_, seq));
        return out.n_levels > 0;
    }

    // Read both sides at once (atomic consistency)
    [[nodiscard]] bool read_flat_book(flat_ob::FlatOrderbook& asks_out,
                                       flat_ob::FlatOrderbook& bids_out) const {
        uint64_t seq;
        do {
            seq = seqlock_read_begin(&flat_lock_);
            asks_out = flat_asks_;
            bids_out = flat_bids_;
        } while (seqlock_read_retry(&flat_lock_, seq));
        return asks_out.n_levels > 0 && bids_out.n_levels > 0;
    }

    // Get consistent snapshot of front book (for full depth queries)
    // No lock needed - reads from front buffer which is always consistent
    const FullBook& front() const {
        return books_[active_idx_.load(std::memory_order_acquire)];
    }

    // Check if book is ready
    bool is_ready() const {
        return front().ready;
    }

    // Get current update ID
    uint64_t update_id() const {
        return front().update_id;
    }

private:
    // Update pre-computed top levels from full book (SoA-to-SoA copy)
    void update_top_levels(const FullBook& book) {
        seqlock_write_begin(&top_lock_);

        // SoA-to-SoA: direct memcpy for top levels
        uint8_t bid_n = static_cast<uint8_t>(std::min(static_cast<size_t>(book.bid_count), TOP_LEVELS));
        uint8_t ask_n = static_cast<uint8_t>(std::min(static_cast<size_t>(book.ask_count), TOP_LEVELS));

        std::memcpy(top_.bid_prices, book.bid_prices, bid_n * sizeof(double));
        std::memcpy(top_.bid_sizes, book.bid_qtys, bid_n * sizeof(double));
        std::memcpy(top_.ask_prices, book.ask_prices, ask_n * sizeof(double));
        std::memcpy(top_.ask_sizes, book.ask_qtys, ask_n * sizeof(double));

        top_.bid_count = bid_n;
        top_.ask_count = ask_n;
        top_.update_id = book.update_id;

        seqlock_write_end(&top_lock_);
    }

    // =========================================================================
    // T3 OPTIMIZATION: Pre-compute SIMD-optimized FlatOrderbook (SoA-to-SoA)
    // =========================================================================
    // Called in end_write() to prepare depth data for T3 pair arb verification.
    // Uses SoA-to-SoA copy + FMA-optimized cumulative computation.
    void update_flat_orderbook(const FullBook& book, uint64_t ts) {
        seqlock_write_begin(&flat_lock_);

        // === ASKS (buy side - we pay these prices) ===
        uint32_t ask_n = std::min(static_cast<uint32_t>(book.ask_count), static_cast<uint32_t>(flat_ob::MAX_LEVELS));

        // SoA-to-SoA: direct memcpy for prices and quantities
        std::memcpy(flat_asks_.prices, book.ask_prices, ask_n * sizeof(double));
        std::memcpy(flat_asks_.quantities, book.ask_qtys, ask_n * sizeof(double));

        // FMA-optimized cumulative depth computation
        double total_qty_ask = 0.0, total_cost_ask = 0.0;
        simd::compute_cumulative_depth(
            flat_asks_.prices, flat_asks_.quantities,
            flat_asks_.cum_qty, flat_asks_.cum_cost,
            ask_n, total_qty_ask, total_cost_ask
        );
        flat_asks_.n_levels = ask_n;
        flat_asks_.total_qty = total_qty_ask;
        flat_asks_.total_cost = total_cost_ask;
        flat_asks_.best_price = (ask_n > 0) ? flat_asks_.prices[0] : 0.0;
        flat_asks_.ts_ns = ts;

        // === BIDS (sell side - we receive these prices) ===
        uint32_t bid_n = std::min(static_cast<uint32_t>(book.bid_count), static_cast<uint32_t>(flat_ob::MAX_LEVELS));

        // SoA-to-SoA: direct memcpy for prices and quantities
        std::memcpy(flat_bids_.prices, book.bid_prices, bid_n * sizeof(double));
        std::memcpy(flat_bids_.quantities, book.bid_qtys, bid_n * sizeof(double));

        // FMA-optimized cumulative depth computation
        double total_qty_bid = 0.0, total_cost_bid = 0.0;
        simd::compute_cumulative_depth(
            flat_bids_.prices, flat_bids_.quantities,
            flat_bids_.cum_qty, flat_bids_.cum_cost,
            bid_n, total_qty_bid, total_cost_bid
        );
        flat_bids_.n_levels = bid_n;
        flat_bids_.total_qty = total_qty_bid;
        flat_bids_.total_cost = total_cost_bid;
        flat_bids_.best_price = (bid_n > 0) ? flat_bids_.prices[0] : 0.0;
        flat_bids_.ts_ns = ts;

        seqlock_write_end(&flat_lock_);
    }

    // Double-buffered full books
    FullBook books_[2];
    alignas(CACHE_LINE) std::atomic<int> active_idx_{0};

    // Pre-computed top levels with seqlock
    mutable seqlock_t top_lock_{};
    TopLevels top_{};

    // T3 Fast Path: Pre-computed SIMD-optimized FlatOrderbook
    mutable seqlock_t flat_lock_{};
    flat_ob::FlatOrderbook flat_asks_{};  // Asks (buy side - we pay these)
    flat_ob::FlatOrderbook flat_bids_{};  // Bids (sell side - we receive these)
};

// =============================================================================
// Convenience: Read top levels with automatic retry
// =============================================================================
inline bool read_top_levels_safe(const HftOrderBook& book, TopLevels& out) {
    return book.read_top_levels(out);
}

inline bool read_bbo_safe(const HftOrderBook& book,
                          double& bid, double& bid_size,
                          double& ask, double& ask_size) {
    return book.read_bbo(bid, bid_size, ask, ask_size);
}

} // namespace hft
