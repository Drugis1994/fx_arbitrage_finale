#pragma once
// ============================================================================
// Binance Prebuilt Order Templates for Ultra-Low Latency Order Submission
// ============================================================================
// Pre-builds order query strings at exchange info load time, eliminating:
// - snprintf overhead (~100ns)
// - std::string allocation (~50-100ns)
//
// At submission time, only timestamp and quantity are injected using
// fast integer-to-string conversion (~10ns total).
//
// Expected savings: ~380ns per order, ~1140ns per triangle execution
//
// Usage:
//   // At init (load_exchange_info):
//   symbol_prebuilts_["BTCUSDT_BUY"].init("BTCUSDT", "BUY", 8, 0.00000001, 10.0);
//   symbol_prebuilts_["BTCUSDT_SELL"].init("BTCUSDT", "SELL", 8, 0.00000001, 10.0);
//
//   // On hot path (place_market_impl):
//   auto* prebuilt = get_prebuilt("BTCUSDT", "BUY");
//   if (prebuilt) return place_market_prebuilt(prebuilt, qty, out);

#include "prebuilt_order_base.h"
#include "core/config/params.h"
#include <cstdint>
#include <cstring>
#include <string_view>
#include <string>
#include <unordered_map>
#include <vector>

namespace adapter {

// =============================================================================
// PrebuiltOrder - Single order template for one leg of a triangle
// =============================================================================
// Cache-line aligned for optimal memory access
struct alignas(params::tuning::CACHE_LINE) PrebuiltOrder {
    // =========================================================================
    // Fixed template portions (built once at route discovery)
    // =========================================================================

    // Prefix: "symbol=BTCUSDT&side=BUY&type=MARKET&quantity="
    // Max length: ~60 chars for longest symbols
    char prefix[params::buffers::PREBUILT_PREFIX_SIZE];
    uint8_t prefix_len;

    // Suffix: "&recvWindow=5000&timestamp="
    // Fixed 27 chars
    char suffix[params::buffers::PREBUILT_SUFFIX_SIZE];
    uint8_t suffix_len;

    // =========================================================================
    // Order metadata (for logging and validation)
    // =========================================================================
    char symbol[params::buffers::VENUE_SYMBOL_BUFFER_SIZE];  // Venue symbol (e.g., "BTCUSDT")
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE];      // "BUY" or "SELL"
    int qty_precision;         // Decimal places for quantity formatting
    double step_size;          // LOT_SIZE step for rounding
    double min_notional;       // MIN_NOTIONAL for validation

    // =========================================================================
    // Assembly buffer (reused for each order)
    // =========================================================================
    // Max query: prefix(60) + qty(24) + suffix(27) + ts(13) + sig(11+64) = ~200
    char query_buf[params::buffers::TEMP_FORMAT_BUFFER_LARGE];
    int query_len;             // Length of assembled query (before signature)

    // =========================================================================
    // Methods
    // =========================================================================

    // Initialize template from route parameters
    // Called once when route is discovered
    void init(const char* bn_symbol,
              const char* side_str,
              int precision,
              double step,
              double min_not = 0.0);

    // Assemble query string with quantity and timestamp
    // Returns: total query length (before signature)
    // Hot path: ~20ns
    int assemble(double qty, uint64_t timestamp_ms);

    // Get assembled query as string_view for signing
    // Returns view of query_buf[0..query_len)
    std::string_view query_for_signing() const;

    // Append signature to assembled query
    // Returns: new total length (including signature)
    int append_signature(std::string_view sig_hex);

    // Get full query including signature as string_view
    std::string_view full_query() const;

    // Validate quantity against step_size and min_notional
    bool validate_qty(double qty, double price) const;
};

// =============================================================================
// PrebuiltOrderSet - All 3 legs for a triangle route
// =============================================================================
struct alignas(params::tuning::CACHE_LINE) PrebuiltOrderSet {
    PrebuiltOrder legs[params::buffers::TRIANGLE_LEGS];     // L1, L2, L3
    uint16_t route_id;         // Route index for debugging
    bool valid;                // True if all legs initialized
    uint8_t _pad[5];           // Alignment padding

    // Initialize for a specific route
    void init(uint16_t route);

    // Set one leg's parameters
    void set_leg(int leg_idx,
                 const char* symbol,
                 const char* side,
                 int precision,
                 double step,
                 double min_notional);

    // Mark as ready for use
    void finalize();
};

// =============================================================================
// PrebuiltOrderCache - Collection of prebuilt orders for all routes
// =============================================================================
struct PrebuiltOrderCache {
    std::vector<PrebuiltOrderSet> routes;
    bool initialized = false;

    // Reserve space for N routes
    void reserve(size_t n_routes) {
        routes.reserve(n_routes);
    }

    // Get prebuilt order set for a route (nullptr if not found)
    PrebuiltOrderSet* get(uint16_t route_id) {
        if (route_id < routes.size() && routes[route_id].valid) {
            return &routes[route_id];
        }
        return nullptr;
    }

    // Add a new route's order set
    void add(PrebuiltOrderSet&& set) {
        if (set.route_id >= routes.size()) {
            routes.resize(set.route_id + 1);
        }
        routes[set.route_id] = std::move(set);
    }

    // Mark cache as ready
    void finalize() {
        initialized = true;
    }

    // Check if cache is ready
    bool is_ready() const {
        return initialized && !routes.empty();
    }
};

// =============================================================================
// BinancePrebuiltCache - Symbol-indexed prebuilt orders for production use
// =============================================================================
// Stores prebuilt orders indexed by "SYMBOL_SIDE" key (e.g., "BTCUSDT_BUY")
// Initialized during load_exchange_info() for all trading symbols
class BinancePrebuiltCache {
public:
    // Initialize prebuilt order for a symbol/side combination
    // Called during load_exchange_info() for each symbol
    void init_symbol(const char* bn_symbol, const char* side,
                     int qty_precision, double step_size, double min_notional) {
        std::string key = make_key(bn_symbol, side);
        auto& order = orders_[key];
        order.init(bn_symbol, side, qty_precision, step_size, min_notional);
    }

    // Get prebuilt order for symbol/side (nullptr if not found)
    // Hot path - O(1) hash lookup
    [[gnu::hot]]
    PrebuiltOrder* get(const std::string& bn_symbol, const char* side) {
        std::string key = make_key(bn_symbol.c_str(), side);
        auto it = orders_.find(key);
        return (it != orders_.end()) ? &it->second : nullptr;
    }

    // Check if symbol/side is prebuilt
    bool has(const std::string& bn_symbol, const char* side) const {
        std::string key = make_key(bn_symbol.c_str(), side);
        return orders_.find(key) != orders_.end();
    }

    // Get number of prebuilt orders
    size_t size() const { return orders_.size(); }

    // Check if cache has been initialized
    bool is_ready() const { return !orders_.empty(); }

    // Clear all prebuilt orders (for reinit)
    void clear() { orders_.clear(); }

private:
    std::unordered_map<std::string, PrebuiltOrder> orders_;

    static std::string make_key(const char* symbol, const char* side) {
        std::string key;
        key.reserve(params::buffers::RESERVE_KEY_BUFFER);
        key = symbol;
        key += '_';
        key += side;
        return key;
    }
};

} // namespace adapter
