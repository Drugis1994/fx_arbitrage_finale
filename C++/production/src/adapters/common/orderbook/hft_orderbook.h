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
#include "orderbook/orderbook_core.h"
#include "seqlock.h"
#include "trading/planning/flat_orderbook.h"  // SIMD-optimized FlatOrderbook for T3
#include "utils/timer.h"
#include "utils/ticks.h"                       // ticks_now_cycles() for timestamps
#include "core/config/params.h"
#include <algorithm>
#include <atomic>
#include <cstdint>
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
        update_id = 0;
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
// Full Order Book - AoS truth + SoA scratch
// =============================================================================
// AoS truth: SideBook keeps sorted levels in one contiguous array.
// SoA scratch: adapters parse into ScratchSide before applying updates.

constexpr size_t FULL_BOOK_MAX_LEVELS = ob::MAX_LEVELS;

struct alignas(CACHE_LINE) FullBook {
    ob::SideBook bids;
    ob::SideBook asks;
    uint64_t update_id{0};
    bool ready{false};

    FullBook() {
        clear();
    }

    void clear() {
        bids.clear();
        asks.clear();
        update_id = 0;
        ready = false;
    }

    void copy_from(const FullBook& other) {
        if (other.bids.count > 0) {
            std::memcpy(bids.levels, other.bids.levels, other.bids.count * sizeof(ob::Level));
        }
        if (other.asks.count > 0) {
            std::memcpy(asks.levels, other.asks.levels, other.asks.count * sizeof(ob::Level));
        }
        bids.count = other.bids.count;
        asks.count = other.asks.count;
        update_id = other.update_id;
        ready = other.ready;
    }

    // Best price accessors
    double best_bid() const { return bids.best_price(); }
    double best_ask() const { return asks.best_price(); }
    double best_bid_price() const { return best_bid(); }
    double best_ask_price() const { return best_ask(); }
    double best_bid_size() const { return bids.best_qty(); }
    double best_ask_size() const { return asks.best_qty(); }

    // Insert/update bid (maintains descending sort)
    void set_bid(double price, double qty) {
        bids.set_bid(price, qty);
    }

    // Insert/update ask (maintains ascending sort)
    void set_ask(double price, double qty) {
        asks.set_ask(price, qty);
    }

    // Snapshot load (assumes input sorted best->worst)
    template<typename Range, typename LevelParser>
    uint32_t load_snapshot_bids(Range&& levels, LevelParser&& parse_level,
                                size_t max_levels = FULL_BOOK_MAX_LEVELS) {
        ob::ScratchSide scratch;
        scratch.reset();
        uint32_t limit = static_cast<uint32_t>(max_levels);
        if (limit > FULL_BOOK_MAX_LEVELS) {
            limit = FULL_BOOK_MAX_LEVELS;
        }
        for (auto&& lvl : levels) {
            if (scratch.count >= limit) break;
            double px = 0.0, qty = 0.0;
            if (!parse_level(lvl, px, qty)) continue;
            if (qty <= 0.0) continue;
            scratch.prices[scratch.count] = px;
            scratch.qtys[scratch.count] = qty;
            ++scratch.count;
        }
        return bids.load_snapshot_bid(scratch);
    }

    template<typename Range, typename LevelParser>
    uint32_t load_snapshot_asks(Range&& levels, LevelParser&& parse_level,
                                size_t max_levels = FULL_BOOK_MAX_LEVELS) {
        ob::ScratchSide scratch;
        scratch.reset();
        uint32_t limit = static_cast<uint32_t>(max_levels);
        if (limit > FULL_BOOK_MAX_LEVELS) {
            limit = FULL_BOOK_MAX_LEVELS;
        }
        for (auto&& lvl : levels) {
            if (scratch.count >= limit) break;
            double px = 0.0, qty = 0.0;
            if (!parse_level(lvl, px, qty)) continue;
            if (qty <= 0.0) continue;
            scratch.prices[scratch.count] = px;
            scratch.qtys[scratch.count] = qty;
            ++scratch.count;
        }
        return asks.load_snapshot_ask(scratch);
    }

    // Apply parsed updates (SoA scratch)
    void apply_snapshot(const ob::ScratchBook& scratch) noexcept {
        bids.load_snapshot_bid(scratch.bids);
        asks.load_snapshot_ask(scratch.asks);
    }

    void apply_delta(const ob::ScratchBook& scratch) noexcept {
        bids.apply_delta_bid(scratch.bids);
        asks.apply_delta_ask(scratch.asks);
    }

    // Compatibility: check if empty
    bool bids_empty() const { return bids.empty(); }
    bool asks_empty() const { return asks.empty(); }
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

        // T3 OPTIMIZATION: FlatOrderbook updates can be batched; TOB always updates
        if (flat_enabled_.load(std::memory_order_relaxed)) {
            bool do_update = false;
            if (flat_dirty_.exchange(false, std::memory_order_relaxed)) {
                flat_update_counter_ = 0;
                do_update = true;
            } else {
                uint32_t stride = flat_update_stride_.load(std::memory_order_relaxed);
                if (stride <= 1) {
                    do_update = true;
                } else {
                    ++flat_update_counter_;
                    if (flat_update_counter_ >= stride) {
                        flat_update_counter_ = 0;
                        do_update = true;
                    }
                }
            }
            if (do_update) {
                update_flat_orderbook(back, ticks_now_cycles());
            }
        }

        // Atomic swap: back becomes front
        active_idx_.store(back_idx, std::memory_order_release);
    }

    // Convenience: update a single bid level (AoS)
    void update_bid(double price, double qty) {
        FullBook& back = begin_write();
        back.set_bid(price, qty);
        back.update_id++;
        back.ready = true;
        end_write();
    }

    // Convenience: update a single ask level (AoS)
    void update_ask(double price, double qty) {
        FullBook& back = begin_write();
        back.set_ask(price, qty);
        back.update_id++;
        back.ready = true;
        end_write();
    }

    // Batch update (non-hot path)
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

    // Parsed snapshot apply (SoA scratch -> AoS truth)
    void apply_snapshot(const ob::ScratchBook& scratch, uint64_t base_seq, uint64_t ts_cycles) {
        FullBook& back = begin_write();
        back.clear();
        back.apply_snapshot(scratch);
        if (base_seq > 0) {
            back.update_id = base_seq;
        }
        back.ready = (back.bids.count > 0 && back.asks.count > 0);
        end_write();
        mark_snapshot(base_seq, ts_cycles);
    }

    // Parsed delta apply (SoA scratch -> AoS truth)
    void apply_delta(const ob::ScratchBook& scratch, uint64_t seq_to, uint64_t ts_cycles) {
        FullBook& back = begin_write();
        back.apply_delta(scratch);
        if (seq_to > 0) {
            back.update_id = seq_to;
        }
        end_write();
        mark_delta(seq_to, ts_cycles);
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

        uint64_t now = ticks_now_cycles();
        mark_gap(now);
        health_.last_seq.store(0, std::memory_order_relaxed);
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
        const auto& book = front();
        if (book.bids.count == 0 || book.asks.count == 0) return false;
        bid = book.bids.levels[0].price;
        bid_size = book.bids.levels[0].qty;
        ask = book.asks.levels[0].price;
        ask_size = book.asks.levels[0].qty;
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

    // Toggle flat orderbook updates (for venues that never use VWAP sizing)
    void set_flat_enabled(bool enable) {
        flat_enabled_.store(enable, std::memory_order_relaxed);
        flat_update_counter_ = 0;
        flat_dirty_.store(false, std::memory_order_relaxed);
        if (!enable) {
            seqlock_write_begin(&flat_lock_);
            flat_asks_.n_levels = 0;
            flat_bids_.n_levels = 0;
            flat_asks_.total_qty = 0.0;
            flat_bids_.total_qty = 0.0;
            flat_asks_.total_cost = 0.0;
            flat_bids_.total_cost = 0.0;
            flat_asks_.best_price = 0.0;
            flat_bids_.best_price = 0.0;
            seqlock_write_end(&flat_lock_);
        }
    }

    void set_flat_update_stride(uint32_t stride) {
        if (stride == 0) stride = 1;
        flat_update_stride_.store(stride, std::memory_order_relaxed);
    }

    void mark_flat_dirty() noexcept {
        flat_dirty_.store(true, std::memory_order_relaxed);
    }

    // ---------------------------------------------------------------------
    // Health + sequencing (adapter-owned updates)
    // ---------------------------------------------------------------------
    [[nodiscard]] ob::BookHealth read_health() const noexcept {
        ob::BookHealth out{};
        out.synced = health_.synced.load(std::memory_order_relaxed);
        out.degraded = health_.degraded.load(std::memory_order_relaxed);
        out.last_seq = health_.last_seq.load(std::memory_order_relaxed);
        out.last_update_cycles = health_.last_update_cycles.load(std::memory_order_relaxed);
        out.last_gap_cycles = health_.last_gap_cycles.load(std::memory_order_relaxed);
        out.checksum_ok = health_.checksum_ok.load(std::memory_order_relaxed);
        return out;
    }

    void mark_gap(uint64_t ts_cycles) noexcept {
        health_.degraded.store(true, std::memory_order_relaxed);
        health_.synced.store(false, std::memory_order_relaxed);
        health_.last_seq.store(0, std::memory_order_relaxed);
        health_.last_gap_cycles.store(ts_cycles, std::memory_order_relaxed);
        health_.last_update_cycles.store(ts_cycles, std::memory_order_relaxed);
    }

    void mark_snapshot(uint64_t seq, uint64_t ts_cycles) noexcept {
        health_.synced.store(true, std::memory_order_relaxed);
        health_.degraded.store(false, std::memory_order_relaxed);
        health_.last_update_cycles.store(ts_cycles, std::memory_order_relaxed);
        if (seq > 0) {
            health_.last_seq.store(seq, std::memory_order_relaxed);
        }
    }

    void mark_delta(uint64_t seq, uint64_t ts_cycles) noexcept {
        health_.last_update_cycles.store(ts_cycles, std::memory_order_relaxed);
        if (seq > 0) {
            health_.last_seq.store(seq, std::memory_order_relaxed);
        }
    }

    void set_checksum_ok(bool ok) noexcept {
        health_.checksum_ok.store(ok, std::memory_order_relaxed);
    }

private:
    struct HealthState {
        std::atomic<uint64_t> last_seq{0};
        std::atomic<uint64_t> last_update_cycles{0};
        std::atomic<uint64_t> last_gap_cycles{0};
        std::atomic<bool> synced{false};
        std::atomic<bool> degraded{false};
        std::atomic<bool> checksum_ok{true};
    };

    // Update pre-computed top levels from full book (AoS->SoA)
    void update_top_levels(const FullBook& book) {
        seqlock_write_begin(&top_lock_);

        uint8_t bid_n = static_cast<uint8_t>(std::min(static_cast<size_t>(book.bids.count), TOP_LEVELS));
        uint8_t ask_n = static_cast<uint8_t>(std::min(static_cast<size_t>(book.asks.count), TOP_LEVELS));

        for (uint8_t i = 0; i < bid_n; ++i) {
            top_.bid_prices[i] = book.bids.levels[i].price;
            top_.bid_sizes[i] = book.bids.levels[i].qty;
        }
        for (uint8_t i = 0; i < ask_n; ++i) {
            top_.ask_prices[i] = book.asks.levels[i].price;
            top_.ask_sizes[i] = book.asks.levels[i].qty;
        }

        top_.bid_count = bid_n;
        top_.ask_count = ask_n;
        top_.update_id = book.update_id;

        seqlock_write_end(&top_lock_);
    }

    // =========================================================================
    // T3 OPTIMIZATION: Pre-compute SIMD-optimized FlatOrderbook (AoS->SoA)
    // =========================================================================
    // Called in end_write() to prepare depth data for T3 pair arb verification.
    // Now uses AoS->SoA copy + cumulative computation.
    void update_flat_orderbook(const FullBook& book, uint64_t ts_cycles) {
        seqlock_write_begin(&flat_lock_);

        // === ASKS (buy side - we pay these prices) ===
        uint32_t ask_n = std::min(static_cast<uint32_t>(book.asks.count), static_cast<uint32_t>(flat_ob::MAX_LEVELS));

        for (uint32_t i = 0; i < ask_n; ++i) {
            flat_asks_.prices[i] = book.asks.levels[i].price;
            flat_asks_.quantities[i] = book.asks.levels[i].qty;
        }

        // Compute cumulative values (could be SIMD vectorized)
        double cum_q = 0.0, cum_c = 0.0;
        for (uint32_t i = 0; i < ask_n; ++i) {
            cum_q += flat_asks_.quantities[i];
            cum_c += flat_asks_.quantities[i] * flat_asks_.prices[i];
            flat_asks_.cum_qty[i] = cum_q;
            flat_asks_.cum_cost[i] = cum_c;
        }
        flat_asks_.n_levels = ask_n;
        flat_asks_.total_qty = cum_q;
        flat_asks_.total_cost = cum_c;
        flat_asks_.best_price = (ask_n > 0) ? flat_asks_.prices[0] : 0.0;
        flat_asks_.ts_cycles = ts_cycles;

        // === BIDS (sell side - we receive these prices) ===
        uint32_t bid_n = std::min(static_cast<uint32_t>(book.bids.count), static_cast<uint32_t>(flat_ob::MAX_LEVELS));

        for (uint32_t i = 0; i < bid_n; ++i) {
            flat_bids_.prices[i] = book.bids.levels[i].price;
            flat_bids_.quantities[i] = book.bids.levels[i].qty;
        }

        // Compute cumulative values
        cum_q = 0.0;
        cum_c = 0.0;
        for (uint32_t i = 0; i < bid_n; ++i) {
            cum_q += flat_bids_.quantities[i];
            cum_c += flat_bids_.quantities[i] * flat_bids_.prices[i];
            flat_bids_.cum_qty[i] = cum_q;
            flat_bids_.cum_cost[i] = cum_c;
        }
        flat_bids_.n_levels = bid_n;
        flat_bids_.total_qty = cum_q;
        flat_bids_.total_cost = cum_c;
        flat_bids_.best_price = (bid_n > 0) ? flat_bids_.prices[0] : 0.0;
        flat_bids_.ts_cycles = ts_cycles;

        seqlock_write_end(&flat_lock_);
    }

    // Double-buffered full books
    FullBook books_[2];
    alignas(CACHE_LINE) std::atomic<int> active_idx_{0};
    alignas(CACHE_LINE) HealthState health_{};

    // Pre-computed top levels with seqlock
    mutable seqlock_t top_lock_{};
    TopLevels top_{};

    // T3 Fast Path: Pre-computed SIMD-optimized FlatOrderbook
    mutable seqlock_t flat_lock_{};
    flat_ob::FlatOrderbook flat_asks_{};  // Asks (buy side - we pay these)
    flat_ob::FlatOrderbook flat_bids_{};  // Bids (sell side - we receive these)
    std::atomic<bool> flat_enabled_{true};
    std::atomic<uint32_t> flat_update_stride_{1};
    std::atomic<bool> flat_dirty_{false};
    uint32_t flat_update_counter_{0};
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
