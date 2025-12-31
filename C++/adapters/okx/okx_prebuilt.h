#pragma once
// ============================================================================
// OKX Prebuilt Order Templates for Ultra-Low Latency Order Submission
// ============================================================================
// OKX uses JSON POST body with HMAC-SHA256-Base64 signing.
//
// OKX body format:
//   {"instId":"BTC-USDT","tdMode":"cash","side":"buy","ordType":"market","sz":"0.001"}
//
// Expected savings: ~200ns per order (JSON template pre-built)

#include "prebuilt_order_base.h"
#include <cstdint>
#include <cstring>
#include <string_view>
#include <string>
#include <unordered_map>

namespace adapter {

// =============================================================================
// OkxPrebuiltOrder - JSON body template for market orders
// =============================================================================
struct alignas(64) OkxPrebuiltOrder {
    // Pre-built JSON prefix: {"instId":"BTC-USDT","tdMode":"cash","side":"buy","ordType":"market","sz":"
    char prefix[128];
    uint8_t prefix_len;

    // Pre-built JSON suffix: "}
    char suffix[4];
    uint8_t suffix_len;

    // Order metadata
    char symbol[24];           // Venue symbol (e.g., "BTC-USDT")
    char side[8];              // "buy" or "sell"
    int qty_precision;         // Decimal places for quantity
    double step_size;          // LOT_SIZE step for rounding
    double min_notional;       // Minimum notional

    // Assembly buffer (reused for each order)
    char body_buf[256];
    int body_len;

    // Initialize template
    void init(const char* okx_symbol, const char* side_str,
              int precision, double step, double min_not = 0.0);

    // Assemble JSON body with quantity
    // Returns: body length
    int assemble(double qty);

    // Get assembled body as string_view for signing
    std::string_view body_for_signing() const {
        return std::string_view(body_buf, body_len);
    }
};

// =============================================================================
// OkxPrebuiltCache - Symbol-indexed prebuilt orders
// =============================================================================
class OkxPrebuiltCache {
public:
    void init_symbol(const char* okx_symbol, const char* side,
                     int qty_precision, double step_size, double min_notional) {
        std::string key = make_key(okx_symbol, side);
        auto& order = orders_[key];
        order.init(okx_symbol, side, qty_precision, step_size, min_notional);
    }

    [[gnu::hot]]
    OkxPrebuiltOrder* get(const std::string& okx_symbol, const char* side) {
        std::string key = make_key(okx_symbol.c_str(), side);
        auto it = orders_.find(key);
        return (it != orders_.end()) ? &it->second : nullptr;
    }

    bool has(const std::string& okx_symbol, const char* side) const {
        std::string key = make_key(okx_symbol.c_str(), side);
        return orders_.find(key) != orders_.end();
    }

    size_t size() const { return orders_.size(); }
    bool is_ready() const { return !orders_.empty(); }
    void clear() { orders_.clear(); }

private:
    std::unordered_map<std::string, OkxPrebuiltOrder> orders_;

    static std::string make_key(const char* symbol, const char* side) {
        std::string key;
        key.reserve(32);
        key = symbol;
        key += '_';
        key += side;
        return key;
    }
};

} // namespace adapter
