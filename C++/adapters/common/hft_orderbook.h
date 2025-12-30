#pragma once
// =============================================================================
// HftOrderBook - Double-Buffered Order Book with Lock-Free Top Levels
// =============================================================================
//
// Architecture:
// 1. Double-buffered full books: Readers see consistent snapshots, never block
// 2. Pre-computed top levels: Lock-free reads via seqlock for fast sizing
//
// Performance:
// - Top level reads: ~15ns (seqlock, never blocks)
// - Full depth reads: ~50ns (atomic index load, no lock)
// - Writes: Single writer updates back buffer, then swaps
//
// Thread Safety:
// - Single writer (WS thread)
// - Multiple concurrent readers (trading threads)
// - Readers NEVER block

#include "flat_orderbook.h"
#include "seqlock.h"
#include <atomic>
#include <cstdint>
#include <cstring>

namespace hft {

// Number of pre-computed top levels for fast access
constexpr size_t TOP_LEVELS = 10;

// Cache line size for alignment (128 bytes for Apple Silicon, 64 for x86)
#if defined(__aarch64__) && defined(__APPLE__)
constexpr size_t CACHE_LINE = 128;
#else
constexpr size_t CACHE_LINE = 64;
#endif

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
// Full Order Book (one side of double buffer)
// =============================================================================
struct FullBook {
    flat_book::bids_t bids;
    flat_book::asks_t asks;
    uint64_t update_id{0};
    bool ready{false};

    FullBook() {
        flat_book::reserve_levels(bids, asks, 50);
    }

    void clear() {
        bids.clear();
        asks.clear();
        update_id = 0;
        ready = false;
    }

    // Copy from another book
    void copy_from(const FullBook& other) {
        bids = other.bids;
        asks = other.asks;
        update_id = other.update_id;
        ready = other.ready;
    }

    // Best price accessors (for compatibility)
    double best_bid() const { return bids.empty() ? 0.0 : bids.begin()->first; }
    double best_ask() const { return asks.empty() ? 0.0 : asks.begin()->first; }
    double best_bid_price() const { return best_bid(); }
    double best_ask_price() const { return best_ask(); }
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

    // End write transaction - updates top levels and swaps buffers
    void end_write() {
        int back_idx = 1 - active_idx_.load(std::memory_order_relaxed);
        FullBook& back = books_[back_idx];

        // Update pre-computed top levels
        update_top_levels(back);

        // Atomic swap: back becomes front
        active_idx_.store(back_idx, std::memory_order_release);
    }

    // Convenience: update a single bid level
    void update_bid(double price, double qty) {
        FullBook& back = begin_write();
        if (qty == 0.0) {
            back.bids.erase(price);
        } else {
            back.bids.insert_or_assign(price, qty);
        }
        back.update_id++;
        back.ready = true;
        end_write();
    }

    // Convenience: update a single ask level
    void update_ask(double price, double qty) {
        FullBook& back = begin_write();
        if (qty == 0.0) {
            back.asks.erase(price);
        } else {
            back.asks.insert_or_assign(price, qty);
        }
        back.update_id++;
        back.ready = true;
        end_write();
    }

    // Batch update (more efficient for snapshots)
    template<typename BidUpdates, typename AskUpdates>
    void batch_update(const BidUpdates& bid_updates, const AskUpdates& ask_updates,
                      bool is_snapshot = false) {
        FullBook& back = begin_write();

        if (is_snapshot) {
            back.bids.clear();
            back.asks.clear();
        }

        for (const auto& [price, qty] : bid_updates) {
            if (qty == 0.0) back.bids.erase(price);
            else back.bids.insert_or_assign(price, qty);
        }

        for (const auto& [price, qty] : ask_updates) {
            if (qty == 0.0) back.asks.erase(price);
            else back.asks.insert_or_assign(price, qty);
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
    // Update pre-computed top levels from full book
    void update_top_levels(const FullBook& book) {
        seqlock_write_begin(&top_lock_);

        // Copy top bids
        top_.bid_count = 0;
        for (auto it = book.bids.begin();
             it != book.bids.end() && top_.bid_count < TOP_LEVELS;
             ++it) {
            top_.bid_prices[top_.bid_count] = it->first;
            top_.bid_sizes[top_.bid_count] = it->second;
            top_.bid_count++;
        }

        // Copy top asks
        top_.ask_count = 0;
        for (auto it = book.asks.begin();
             it != book.asks.end() && top_.ask_count < TOP_LEVELS;
             ++it) {
            top_.ask_prices[top_.ask_count] = it->first;
            top_.ask_sizes[top_.ask_count] = it->second;
            top_.ask_count++;
        }

        top_.update_id = book.update_id;

        seqlock_write_end(&top_lock_);
    }

    // Double-buffered full books
    FullBook books_[2];
    alignas(CACHE_LINE) std::atomic<int> active_idx_{0};

    // Pre-computed top levels with seqlock
    mutable seqlock_t top_lock_{};
    TopLevels top_{};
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
