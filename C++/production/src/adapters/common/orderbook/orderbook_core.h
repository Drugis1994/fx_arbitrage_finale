#pragma once
// =============================================================================
// Orderbook Core - AoS truth + SoA scratch (HFT-optimized)
// =============================================================================

#include "core/config/params.h"
#include <cstdint>
#include <cstring>

namespace hft {
namespace ob {

constexpr size_t MAX_LEVELS = params::buffers::ORDERBOOK_CAPACITY;
constexpr size_t CACHE_LINE = params::tuning::CACHE_LINE;

// AoS truth level (sorted in SideBook)
struct alignas(16) Level {
    double price;
    double qty;
};

// SoA scratch for parsed updates (per venue-thread)
struct ScratchSide {
    double prices[MAX_LEVELS];
    double qtys[MAX_LEVELS];
    uint32_t count{0};

    void reset() noexcept { count = 0; }

    bool push(double price, double qty) noexcept {
        if (count >= MAX_LEVELS) {
            return false;
        }
        prices[count] = price;
        qtys[count] = qty;
        ++count;
        return true;
    }
};

struct ScratchBook {
    ScratchSide bids;
    ScratchSide asks;

    void reset() noexcept {
        bids.reset();
        asks.reset();
    }
};

// Health view for gating (writer-owned updates, reader snapshots)
struct BookHealth {
    bool synced{false};
    bool degraded{false};
    uint64_t last_seq{0};
    uint64_t last_update_cycles{0};
    uint64_t last_gap_cycles{0};
    bool checksum_ok{true};
};

// AoS side book (sorted best->worst)
struct alignas(CACHE_LINE) SideBook {
    Level levels[MAX_LEVELS];
    uint32_t count{0};

    void clear() noexcept { count = 0; }
    bool empty() const noexcept { return count == 0; }

    double best_price() const noexcept { return count > 0 ? levels[0].price : 0.0; }
    double best_qty() const noexcept { return count > 0 ? levels[0].qty : 0.0; }

    // Insert/update bid (descending sort)
    void set_bid(double price, double qty) noexcept {
        if (qty <= 0.0) {
            erase_bid(price);
            return;
        }
        uint32_t pos = lower_bound_bid(price);
        if (pos < count && levels[pos].price == price) {
            levels[pos].qty = qty;
            return;
        }
        if (count < MAX_LEVELS) {
            if (pos < count) {
                std::memmove(&levels[pos + 1], &levels[pos], (count - pos) * sizeof(Level));
            }
            levels[pos] = {price, qty};
            ++count;
            return;
        }
        if (pos < count) {
            if (pos < count - 1) {
                std::memmove(&levels[pos + 1], &levels[pos], (count - pos - 1) * sizeof(Level));
            }
            levels[pos] = {price, qty};
        }
    }

    // Insert/update ask (ascending sort)
    void set_ask(double price, double qty) noexcept {
        if (qty <= 0.0) {
            erase_ask(price);
            return;
        }
        uint32_t pos = lower_bound_ask(price);
        if (pos < count && levels[pos].price == price) {
            levels[pos].qty = qty;
            return;
        }
        if (count < MAX_LEVELS) {
            if (pos < count) {
                std::memmove(&levels[pos + 1], &levels[pos], (count - pos) * sizeof(Level));
            }
            levels[pos] = {price, qty};
            ++count;
            return;
        }
        if (pos < count) {
            if (pos < count - 1) {
                std::memmove(&levels[pos + 1], &levels[pos], (count - pos - 1) * sizeof(Level));
            }
            levels[pos] = {price, qty};
        }
    }

    // Snapshot load for bids (input sorted desc)
    uint32_t load_snapshot_bid(const ScratchSide& scratch) noexcept {
        uint32_t limit = scratch.count;
        if (limit > MAX_LEVELS) {
            limit = MAX_LEVELS;
        }
        uint32_t n = 0;
        for (uint32_t i = 0; i < limit; ++i) {
            double qty = scratch.qtys[i];
            if (qty <= 0.0) continue;
            levels[n++] = {scratch.prices[i], qty};
        }
        count = n;
        return n;
    }

    // Snapshot load for asks (input sorted asc)
    uint32_t load_snapshot_ask(const ScratchSide& scratch) noexcept {
        return load_snapshot_bid(scratch);
    }

    // Apply delta updates for bids
    void apply_delta_bid(const ScratchSide& scratch) noexcept {
        for (uint32_t i = 0; i < scratch.count; ++i) {
            set_bid(scratch.prices[i], scratch.qtys[i]);
        }
    }

    // Apply delta updates for asks
    void apply_delta_ask(const ScratchSide& scratch) noexcept {
        for (uint32_t i = 0; i < scratch.count; ++i) {
            set_ask(scratch.prices[i], scratch.qtys[i]);
        }
    }

private:
    uint32_t lower_bound_bid(double price) const noexcept {
        uint32_t lo = 0;
        uint32_t hi = count;
        while (lo < hi) {
            uint32_t mid = lo + ((hi - lo) >> 1);
            if (levels[mid].price > price) {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        return lo;
    }

    uint32_t lower_bound_ask(double price) const noexcept {
        uint32_t lo = 0;
        uint32_t hi = count;
        while (lo < hi) {
            uint32_t mid = lo + ((hi - lo) >> 1);
            if (levels[mid].price < price) {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        return lo;
    }

    void erase_bid(double price) noexcept {
        for (uint32_t i = 0; i < count; ++i) {
            if (levels[i].price == price) {
                if (i + 1 < count) {
                    std::memmove(&levels[i], &levels[i + 1], (count - i - 1) * sizeof(Level));
                }
                --count;
                return;
            }
        }
    }

    void erase_ask(double price) noexcept {
        erase_bid(price);
    }
};

} // namespace ob
} // namespace hft
