#pragma once
// ============================================================================
// PrebuiltCacheBase - Generic cache template for prebuilt orders
// ============================================================================
// Provides common cache logic for all venue-specific prebuilt orders.
// Each venue's PrebuiltCache inherits from this with their OrderType.
//
// Usage:
//   class BybitPrebuiltCache : public PrebuiltCacheBase<BybitPrebuiltOrder> {
//       // ... venue-specific additions if needed
//   };

#include <string>
#include <unordered_map>
#include "core/config/params.h"

namespace adapter {

template<typename OrderType>
class PrebuiltCacheBase {
public:
    void init_symbol(const char* symbol, const char* side,
                     int qty_precision, double step_size, double min_notional) {
        std::string key = make_key(symbol, side);
        auto& order = orders_[key];
        order.init(symbol, side, qty_precision, step_size, min_notional);
    }

    [[gnu::hot]]
    OrderType* get(const std::string& symbol, const char* side) {
        std::string key = make_key(symbol.c_str(), side);
        auto it = orders_.find(key);
        return (it != orders_.end()) ? &it->second : nullptr;
    }

    [[gnu::hot]]
    OrderType* get(const char* symbol, const char* side) {
        std::string key = make_key(symbol, side);
        auto it = orders_.find(key);
        return (it != orders_.end()) ? &it->second : nullptr;
    }

    bool has(const std::string& symbol, const char* side) const {
        std::string key = make_key(symbol.c_str(), side);
        return orders_.find(key) != orders_.end();
    }

    bool has(const char* symbol, const char* side) const {
        std::string key = make_key(symbol, side);
        return orders_.find(key) != orders_.end();
    }

    size_t size() const { return orders_.size(); }
    bool is_ready() const { return !orders_.empty(); }
    void clear() { orders_.clear(); }

protected:
    std::unordered_map<std::string, OrderType> orders_;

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
