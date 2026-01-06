// ============================================================================
// Prebuilt Order Implementation
// ============================================================================

#include "prebuilt_order.h"
#include "adapters/common/utilities/fast_u64.h"
#include "core/config/params.h"
#include <cstdio>
#include <cmath>

namespace adapter {

// =============================================================================
// PrebuiltOrder Implementation
// =============================================================================

void PrebuiltOrder::init(const char* bn_symbol,
                         const char* side_str,
                         int precision,
                         double step,
                         double min_not) {
    // Store metadata
    std::strncpy(symbol, bn_symbol, sizeof(symbol) - 1);
    symbol[sizeof(symbol) - 1] = '\0';

    std::strncpy(side, side_str, sizeof(side) - 1);
    side[sizeof(side) - 1] = '\0';

    qty_precision = precision;
    step_size = step;
    min_notional = min_not;

    // Build prefix: "symbol=X&side=Y&type=MARKET&quantity="
    // This is the fixed part that never changes for this order template
    prefix_len = static_cast<uint8_t>(
        std::snprintf(prefix, sizeof(prefix),
                      "symbol=%s&side=%s&type=MARKET&quantity=",
                      bn_symbol, side_str));

    // Build suffix: "&recvWindow=XXXX&timestamp="
    // recvWindow from params (5 second validity window)
    suffix_len = static_cast<uint8_t>(
        std::snprintf(suffix, sizeof(suffix),
                      "&recvWindow=%d&timestamp=", params::venues::binance::RECV_WINDOW_MS));

    // Initialize query buffer
    query_len = 0;
    query_buf[0] = '\0';
}

int PrebuiltOrder::assemble(double qty, uint64_t timestamp_ms) {
    // Hot path - optimized for minimal latency
    // Expected: ~20ns total

    char* p = query_buf;

    // 1. Copy prefix (pre-built): ~5ns
    std::memcpy(p, prefix, prefix_len);
    p += prefix_len;

    // 2. Write quantity using fast formatter: ~10ns
    // Use qty_to_str which strips trailing zeros for compactness
    p += fast_fmt::qty_to_str(qty, qty_precision, p);

    // 3. Copy suffix (pre-built): ~3ns
    std::memcpy(p, suffix, suffix_len);
    p += suffix_len;

    // 4. Write timestamp using fast formatter: ~5ns
    p += fast_fmt::u64_to_str(timestamp_ms, p);

    // Store length for signing
    query_len = static_cast<int>(p - query_buf);

    return query_len;
}

std::string_view PrebuiltOrder::query_for_signing() const {
    return std::string_view(query_buf, static_cast<size_t>(query_len));
}

int PrebuiltOrder::append_signature(std::string_view sig_hex) {
    char* p = query_buf + query_len;

    // Append "&signature="
    static constexpr char SIG_PREFIX[] = "&signature=";
    static constexpr size_t SIG_PREFIX_LEN = sizeof(SIG_PREFIX) - 1;  // 11

    std::memcpy(p, SIG_PREFIX, SIG_PREFIX_LEN);
    p += SIG_PREFIX_LEN;

    // Append the hex signature (64 chars for HMAC-SHA256, 88 for Ed25519 base64)
    std::memcpy(p, sig_hex.data(), sig_hex.size());
    p += sig_hex.size();

    // Null terminate for C-string compatibility
    *p = '\0';

    // Update and return total length
    query_len = static_cast<int>(p - query_buf);
    return query_len;
}

std::string_view PrebuiltOrder::full_query() const {
    return std::string_view(query_buf, static_cast<size_t>(query_len));
}

bool PrebuiltOrder::validate_qty(double qty, double price) const {
    // Check step size (LOT_SIZE filter)
    if (step_size > 0.0) {
        double remainder = std::fmod(qty, step_size);
        if (remainder > step_size * params::tuning::STEP_SIZE_ROUNDING_TOL) {  // Allow tiny floating point error
            return false;
        }
    }

    // Check min notional
    if (min_notional > 0.0 && price > 0.0) {
        double notional = qty * price;
        if (notional < min_notional) {
            return false;
        }
    }

    return true;
}

// =============================================================================
// PrebuiltOrderSet Implementation
// =============================================================================

void PrebuiltOrderSet::init(uint16_t route) {
    route_id = route;
    valid = false;

    // Zero-initialize all legs
    for (auto& leg : legs) {
        leg.prefix_len = 0;
        leg.suffix_len = 0;
        leg.query_len = 0;
    }
}

void PrebuiltOrderSet::set_leg(int leg_idx,
                                const char* symbol,
                                const char* side,
                                int precision,
                                double step,
                                double min_notional) {
    if (leg_idx < 0 || leg_idx >= params::buffers::TRIANGLE_LEGS) {
        return;  // Invalid leg index
    }

    legs[leg_idx].init(symbol, side, precision, step, min_notional);
}

void PrebuiltOrderSet::finalize() {
    // Check that all legs are initialized
    valid = true;
    for (const auto& leg : legs) {
        if (leg.prefix_len == 0) {
            valid = false;
            break;
        }
    }
}

} // namespace adapter
