#pragma once
// =============================================================================
// SlotOrderBook - Pre-allocated, Cache-Optimized Order Book
// =============================================================================
//
// Design principles (David Gross, CppCon 2024):
//   - Pre-allocated slots: zero heap allocation on hot path
//   - Linear scan: cache-hot N=MAX_LEVELS beats any hashmap
//   - Integer ticks: avoid FP comparison issues
//   - sorted_[] as source of truth: no redundant valid_[] array
//   - Deterministic reset: clear() always produces same state
//
// Thread safety: Single-writer only (use HftOrderBook for double-buffering)
//
// Complexity (N = MAX_LEVELS, typically params::buffers::SLOT_ORDERBOOK_LEVELS):
//   - set_level (update): O(N) scan
//   - set_level (insert): O(N) memmove on 50 bytes
//   - remove: O(N) scan + memmove
//   - best(): O(1)
//   - level(n): O(1)
//
// Full-book policy: evict_worst() drops lowest-priority level

#include <cstdint>
#include "core/config/params.h"

// Use centralized cache line size from params
inline constexpr size_t CACHE_LINE_SIZE = params::tuning::CACHE_LINE;
#include <cstring>  // memmove
#include <cassert>

namespace slot_book {

template<size_t MAX_LEVELS = params::buffers::SLOT_ORDERBOOK_LEVELS>
class SlotOrderBook {
    static_assert(MAX_LEVELS <= 255, "MAX_LEVELS must fit in uint8_t");

public:
    struct Level {
        int64_t tick;   // Price as integer tick
        double qty;     // Quantity
    };

private:
    // Pre-allocated level storage
    alignas(CACHE_LINE_SIZE) Level slots_[MAX_LEVELS];

    // Sorted order: sorted_[0] = index of best level
    // CRITICAL: sorted_[0..count_) IS THE DEFINITION of "in book"
    alignas(CACHE_LINE_SIZE) uint8_t sorted_[MAX_LEVELS];
    uint8_t count_{0};

    // Free list for O(1) slot allocation
    // CRITICAL: free_list_[0..free_count_) are ALWAYS available slots
    uint8_t free_list_[MAX_LEVELS];
    uint8_t free_count_{MAX_LEVELS};

    // Sort order: true = descending (bids), false = ascending (asks)
    bool descending_;

public:
    // Construct with sort order
    // descending=true for bids (highest first)
    // descending=false for asks (lowest first)
    explicit SlotOrderBook(bool descending) noexcept : descending_(descending) {
        reset();
    }

    // Non-copyable (use HftOrderBook for copy semantics)
    SlotOrderBook(const SlotOrderBook&) = delete;
    SlotOrderBook& operator=(const SlotOrderBook&) = delete;

    // Movable
    SlotOrderBook(SlotOrderBook&& other) noexcept : descending_(other.descending_) {
        std::memcpy(slots_, other.slots_, sizeof(slots_));
        std::memcpy(sorted_, other.sorted_, sizeof(sorted_));
        std::memcpy(free_list_, other.free_list_, sizeof(free_list_));
        count_ = other.count_;
        free_count_ = other.free_count_;
        other.reset();
    }

    SlotOrderBook& operator=(SlotOrderBook&& other) noexcept {
        if (this != &other) {
            descending_ = other.descending_;
            std::memcpy(slots_, other.slots_, sizeof(slots_));
            std::memcpy(sorted_, other.sorted_, sizeof(sorted_));
            std::memcpy(free_list_, other.free_list_, sizeof(free_list_));
            count_ = other.count_;
            free_count_ = other.free_count_;
            other.reset();
        }
        return *this;
    }

    // =========================================================================
    // MAIN METHOD: upsert semantics (set_level)
    // =========================================================================
    // qty > 0  -> insert or update
    // qty <= 0 -> remove
    // Returns true if operation succeeded
    [[gnu::always_inline]]
    bool set_level(int64_t tick, double qty) noexcept {
        if (qty <= 0.0) {
            return remove(tick);
        }

        // 1. Search for existing level (linear scan over sorted_)
        for (uint8_t i = 0; i < count_; ++i) {
            uint8_t slot_idx = sorted_[i];
            if (slots_[slot_idx].tick == tick) {
                // UPDATE: direct write, no reordering needed
                slots_[slot_idx].qty = qty;
                return true;
            }
        }

        // 2. INSERT: check capacity
        if (count_ >= MAX_LEVELS) [[unlikely]] {
            // FULL-BOOK POLICY: evict worst (last in sorted_)
            evict_worst();
        }

        // 3. Allocate slot from free list
        assert(free_count_ > 0 && "SlotOrderBook invariant violated: no free slots");
        uint8_t new_slot = free_list_[--free_count_];
        slots_[new_slot] = {tick, qty};

        // 4. Find insert position (binary search)
        uint8_t pos = find_insert_pos(tick);

        // 5. Shift sorted_ and insert
        if (pos < count_) {
            std::memmove(&sorted_[pos + 1], &sorted_[pos],
                         (count_ - pos) * sizeof(uint8_t));
        }
        sorted_[pos] = new_slot;
        ++count_;

        return true;
    }

    // Remove level by tick
    [[gnu::always_inline]]
    bool remove(int64_t tick) noexcept {
        for (uint8_t i = 0; i < count_; ++i) {
            uint8_t slot_idx = sorted_[i];
            if (slots_[slot_idx].tick == tick) {
                // Return slot to free list
                assert(free_count_ < MAX_LEVELS && "SlotOrderBook invariant violated: free list overflow");
                free_list_[free_count_++] = slot_idx;

                // Remove from sorted_
                if (i < count_ - 1) {
                    std::memmove(&sorted_[i], &sorted_[i + 1],
                                 (count_ - i - 1) * sizeof(uint8_t));
                }
                --count_;
                return true;
            }
        }
        return false;  // Level not found
    }

    // =========================================================================
    // ACCESSORS
    // =========================================================================

    // O(1) best level
    [[nodiscard]] [[gnu::always_inline]]
    const Level* best() const noexcept {
        return count_ > 0 ? &slots_[sorted_[0]] : nullptr;
    }

    // O(1) access to nth level (0 = best)
    [[nodiscard]] [[gnu::always_inline]]
    const Level* level(uint8_t n) const noexcept {
        return n < count_ ? &slots_[sorted_[n]] : nullptr;
    }

    // Current level count
    [[nodiscard]] uint8_t size() const noexcept { return count_; }
    [[nodiscard]] bool empty() const noexcept { return count_ == 0; }
    [[nodiscard]] static constexpr size_t capacity() noexcept { return MAX_LEVELS; }

    // =========================================================================
    // ITERATION
    // =========================================================================

    // Walk all levels from best to worst
    template<typename Func>
    void for_each(Func&& fn) const {
        for (uint8_t i = 0; i < count_; ++i) {
            const Level& lvl = slots_[sorted_[i]];
            fn(lvl.tick, lvl.qty);
        }
    }

    // Walk top N levels
    template<typename Func>
    void for_each_n(size_t max_levels, Func&& fn) const {
        size_t n = (max_levels < count_) ? max_levels : count_;
        for (size_t i = 0; i < n; ++i) {
            const Level& lvl = slots_[sorted_[i]];
            fn(lvl.tick, lvl.qty);
        }
    }

    // =========================================================================
    // RESET
    // =========================================================================

    // DETERMINISTIC CLEAR - no dependency on previous state
    void clear() noexcept {
        reset();
    }

    // =========================================================================
    // DEBUG / INVARIANT CHECKING
    // =========================================================================

#ifndef NDEBUG
    // Verify all invariants (expensive, debug only)
    bool check_invariants() const noexcept {
        // 1. count_ <= MAX_LEVELS
        if (count_ > MAX_LEVELS) return false;

        // 2. free_count_ + count_ == MAX_LEVELS
        if (free_count_ + count_ != MAX_LEVELS) return false;

        // 3. sorted_[0..count_) are unique and valid
        bool seen[MAX_LEVELS] = {};
        for (uint8_t i = 0; i < count_; ++i) {
            if (sorted_[i] >= MAX_LEVELS) return false;
            if (seen[sorted_[i]]) return false;
            seen[sorted_[i]] = true;
        }

        // 4. free_list_[0..free_count_) are unique and not in book
        for (uint8_t i = 0; i < free_count_; ++i) {
            if (free_list_[i] >= MAX_LEVELS) return false;
            if (seen[free_list_[i]]) return false;  // Should not be in book
            seen[free_list_[i]] = true;
        }

        // 5. sorted_ is correctly sorted
        for (uint8_t i = 1; i < count_; ++i) {
            int64_t prev = slots_[sorted_[i-1]].tick;
            int64_t curr = slots_[sorted_[i]].tick;
            if (descending_) {
                if (prev <= curr) return false;
            } else {
                if (prev >= curr) return false;
            }
        }

        return true;
    }
#endif

private:
    // Deterministic reset - always produces same end state
    void reset() noexcept {
        count_ = 0;
        free_count_ = static_cast<uint8_t>(MAX_LEVELS);
        for (uint8_t i = 0; i < MAX_LEVELS; ++i) {
            free_list_[i] = i;
        }
    }

    // Evict worst level (used when book is full)
    void evict_worst() noexcept {
        if (count_ == 0) return;
        uint8_t worst_idx = count_ - 1;
        uint8_t slot_idx = sorted_[worst_idx];
        assert(free_count_ < MAX_LEVELS && "SlotOrderBook invariant violated in evict_worst");
        free_list_[free_count_++] = slot_idx;
        --count_;
        // No memmove - worst is always last
    }

    // Binary search for insert position
    [[nodiscard]]
    uint8_t find_insert_pos(int64_t tick) const noexcept {
        uint8_t lo = 0, hi = count_;
        while (lo < hi) {
            uint8_t mid = (lo + hi) / 2;
            int64_t mid_tick = slots_[sorted_[mid]].tick;
            bool before = descending_ ? (tick > mid_tick) : (tick < mid_tick);
            if (before) hi = mid;
            else lo = mid + 1;
        }
        return lo;
    }
};

// Type aliases for clarity
using Bids = SlotOrderBook<params::buffers::SLOT_ORDERBOOK_LEVELS>;  // Descending (highest first)
using Asks = SlotOrderBook<params::buffers::SLOT_ORDERBOOK_LEVELS>;  // Ascending (lowest first)

// Factory functions
inline Bids make_bids() { return Bids{true}; }
inline Asks make_asks() { return Asks{false}; }

}  // namespace slot_book
