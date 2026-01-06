#pragma once
/**
 * symbol_meta.h - Unified Symbol Metadata and Formatting Utilities
 *
 * Consolidates duplicated SymbolMeta structs from:
 * - BinanceWsApi::SymbolMeta
 * - BybitWsApi::SymbolMeta
 * - OkxWsApi::SymbolMeta
 *
 * Also provides shared quantity/price formatting functions.
 */

#include <cmath>
#include <cstdint>
#include <mutex>
#include <string>
#include <unordered_map>
#include "core/config/params.h"

namespace adapter {

// =============================================================================
// SymbolMeta - Unified metadata structure for all venues
// =============================================================================
struct SymbolMeta {
    // Quantity constraints
    double min_qty{0.0};           // Minimum order quantity
    double max_qty{0.0};           // Maximum order quantity
    double qty_step{0.0};          // Quantity step size (LOT_SIZE)

    // Binance-specific: separate limits for market orders
    double market_min_qty{0.0};    // MARKET_LOT_SIZE minQty
    double market_max_qty{0.0};    // MARKET_LOT_SIZE maxQty
    double market_qty_step{0.0};   // MARKET_LOT_SIZE stepSize

    // Price constraints
    double tick_size{0.0};         // Price tick size (PRICE_FILTER)
    double min_notional{0.0};      // Minimum notional value

    // Precision (decimal places) - defaults from params
    int qty_precision{params::buffers::DEFAULT_QTY_PRECISION};
    int price_precision{params::buffers::DEFAULT_PRICE_PRECISION};

    // Get effective step size (prefer market step for market orders)
    double effective_qty_step(bool is_market_order = false) const {
        if (is_market_order && market_qty_step > 0.0) return market_qty_step;
        return qty_step;
    }

    // Get effective min qty (prefer market min for market orders)
    double effective_min_qty(bool is_market_order = false) const {
        if (is_market_order && market_min_qty > 0.0) return market_min_qty;
        return min_qty;
    }

    // Get effective max qty (prefer market max for market orders)
    double effective_max_qty(bool is_market_order = false) const {
        if (is_market_order && market_max_qty > 0.0) return market_max_qty;
        return max_qty;
    }
};

// =============================================================================
// Quantity/Price Formatting Utilities
// =============================================================================
namespace fmt {

// Round quantity DOWN to step size (floor)
inline double round_qty_down(double qty, double step) {
    if (step <= 0.0) return qty;
    return std::floor(qty / step) * step;
}

// Round quantity to nearest step
inline double round_qty(double qty, double step) {
    if (step <= 0.0) return qty;
    return std::round(qty / step) * step;
}

// Round price to tick size
inline double round_price(double price, double tick) {
    if (tick <= 0.0) return price;
    return std::round(price / tick) * tick;
}

// Clamp quantity to min/max range
inline double clamp_qty(double qty, double min_qty, double max_qty) {
    if (min_qty > 0.0 && qty < min_qty) return min_qty;
    if (max_qty > 0.0 && qty > max_qty) return max_qty;
    return qty;
}

// Format quantity for order submission (rounds down and clamps)
inline double format_quantity(double qty, const SymbolMeta& meta, bool is_market = false) {
    double step = meta.effective_qty_step(is_market);
    double min_q = meta.effective_min_qty(is_market);
    double max_q = meta.effective_max_qty(is_market);

    if (step <= 0.0) return qty;

    double rounded = round_qty_down(qty, step);
    return clamp_qty(rounded, min_q, max_q);
}

// Format price for order submission (rounds to tick)
inline double format_price(double price, const SymbolMeta& meta) {
    if (meta.tick_size <= 0.0) return price;
    return round_price(price, meta.tick_size);
}

// Count decimal places from step size
inline int count_decimals(double step) {
    if (step <= 0.0 || step >= 1.0) return 0;
    int decimals = 0;
    while (step < 1.0 && decimals < params::buffers::SYMBOL_META_DECIMAL_ITERATIONS) {
        step *= 10.0;
        decimals++;
    }
    return decimals;
}

} // namespace fmt

// =============================================================================
// SymbolMetaCache - Thread-safe metadata cache with lock-free hot path
// =============================================================================
class SymbolMetaCache {
public:
    // Add or update metadata for a symbol (only call before seal())
    void set(const std::string& symbol, const SymbolMeta& meta) {
        std::lock_guard<std::mutex> lock(mtx_);
        cache_[symbol] = meta;
    }

    // Seal the cache - enables lock-free reads (call after all set() calls)
    void seal() {
        sealed_.store(true, std::memory_order_release);
    }

    // Check if cache is sealed
    bool is_sealed() const {
        return sealed_.load(std::memory_order_acquire);
    }

    // Get metadata for a symbol (returns nullptr if not found)
    const SymbolMeta* get(const std::string& symbol) const {
        // Hot path: lock-free after seal (read-only)
        if (sealed_.load(std::memory_order_acquire)) [[likely]] {
            auto it = cache_.find(symbol);
            return (it != cache_.end()) ? &it->second : nullptr;
        }
        // Cold path: during initialization
        std::lock_guard<std::mutex> lock(mtx_);
        auto it = cache_.find(symbol);
        return (it != cache_.end()) ? &it->second : nullptr;
    }

    // Format quantity using cached metadata
    double format_quantity(const std::string& symbol, double qty, bool is_market = false) const {
        // Hot path: lock-free after seal (read-only)
        if (sealed_.load(std::memory_order_acquire)) [[likely]] {
            auto it = cache_.find(symbol);
            if (it == cache_.end()) return qty;
            return fmt::format_quantity(qty, it->second, is_market);
        }
        // Cold path: during initialization
        std::lock_guard<std::mutex> lock(mtx_);
        auto it = cache_.find(symbol);
        if (it == cache_.end()) return qty;
        return fmt::format_quantity(qty, it->second, is_market);
    }

    // Format price using cached metadata
    double format_price(const std::string& symbol, double price) const {
        // Hot path: lock-free after seal (read-only)
        if (sealed_.load(std::memory_order_acquire)) [[likely]] {
            auto it = cache_.find(symbol);
            if (it == cache_.end()) return price;
            return fmt::format_price(price, it->second);
        }
        // Cold path: during initialization
        std::lock_guard<std::mutex> lock(mtx_);
        auto it = cache_.find(symbol);
        if (it == cache_.end()) return price;
        return fmt::format_price(price, it->second);
    }

    // Check if symbol exists in cache
    bool has(const std::string& symbol) const {
        if (sealed_.load(std::memory_order_acquire)) [[likely]] {
            return cache_.find(symbol) != cache_.end();
        }
        std::lock_guard<std::mutex> lock(mtx_);
        return cache_.find(symbol) != cache_.end();
    }

    // Get number of cached symbols
    size_t size() const {
        if (sealed_.load(std::memory_order_acquire)) [[likely]] {
            return cache_.size();
        }
        std::lock_guard<std::mutex> lock(mtx_);
        return cache_.size();
    }

    // Clear all cached metadata (resets sealed state)
    void clear() {
        std::lock_guard<std::mutex> lock(mtx_);
        cache_.clear();
        sealed_.store(false, std::memory_order_release);
    }

private:
    mutable std::mutex mtx_;
    std::unordered_map<std::string, SymbolMeta> cache_;
    std::atomic<bool> sealed_{false};  // Lock-free after seal()
};

} // namespace adapter
