#pragma once
// =============================================================================
// Flat Order Book - Cache-Optimized Price Level Storage
// =============================================================================
// Drop-in replacement for std::map<double, double> using a flat map.
// Benefits:
// - Contiguous memory: 2-5x better cache performance for small books
// - No pointer chasing: predictable memory access
// - Same API as std::map

#include <algorithm>
#include <vector>
#include "core/config/params.h"

namespace flat_book {

constexpr size_t DEFAULT_CAPACITY = params::buffers::ORDERBOOK_CAPACITY;

struct Level {
    double price;
    double qty;
};

// Bids: sorted descending (highest price first)
using bids_t = std::vector<Level>;

// Asks: sorted ascending (lowest price first)
using asks_t = std::vector<Level>;

// Pre-reserve capacity to avoid reallocations on hot path
inline void reserve_levels(bids_t& bids, asks_t& asks, size_t levels = DEFAULT_CAPACITY) {
    bids.reserve(levels);
    asks.reserve(levels);
}

// Efficient update: insert or update price level
inline void update_bid(bids_t& book, double price, double qty) {
    auto it = std::lower_bound(book.begin(), book.end(), price,
                               [](const Level& lvl, double p) { return lvl.price > p; });
    if (it != book.end() && it->price == price) {
        if (qty == 0.0) {
            book.erase(it);
        } else {
            it->qty = qty;
        }
        return;
    }
    if (qty == 0.0) return;
    book.insert(it, Level{price, qty});
}

inline void update_ask(asks_t& book, double price, double qty) {
    auto it = std::lower_bound(book.begin(), book.end(), price,
                               [](const Level& lvl, double p) { return lvl.price < p; });
    if (it != book.end() && it->price == price) {
        if (qty == 0.0) {
            book.erase(it);
        } else {
            it->qty = qty;
        }
        return;
    }
    if (qty == 0.0) return;
    book.insert(it, Level{price, qty});
}

// Get best bid/ask (O(1) - first element)
inline double best_bid_price(const bids_t& book) {
    return book.empty() ? 0.0 : book.front().price;
}

inline double best_bid_size(const bids_t& book) {
    return book.empty() ? 0.0 : book.front().qty;
}

inline double best_ask_price(const asks_t& book) {
    return book.empty() ? 0.0 : book.front().price;
}

inline double best_ask_size(const asks_t& book) {
    return book.empty() ? 0.0 : book.front().qty;
}

// Trim bids to max_levels
inline void trim_bids(bids_t& book, size_t max_levels) {
    if (book.size() > max_levels) {
        book.resize(max_levels);
    }
}

// Trim asks to max_levels
inline void trim_asks(asks_t& book, size_t max_levels) {
    if (book.size() > max_levels) {
        book.resize(max_levels);
    }
}

inline void trim_book(bids_t& bids, asks_t& asks, size_t max_levels) {
    trim_bids(bids, max_levels);
    trim_asks(asks, max_levels);
}

} // namespace flat_book
