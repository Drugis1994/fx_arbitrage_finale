#pragma once
/**
 * nonce_utils.h - Ultra-fast Client Order ID Generation
 *
 * Performance-optimized for HFT:
 * - generate_client_order_id(): ~5ns (atomic counter + hex encode)
 * - format_cancel_id(): formats "symbol|id" directly into buffer
 * - generate_and_format_cancel_id(): combined for typical use case
 */

#include <atomic>
#include <cstdint>
#include <cstdio>
#include <cstring>

#include "core/config/params.h"

namespace adapter {

// =============================================================================
// FAST PATH: Counter-based client order ID (~5ns)
// =============================================================================

namespace detail {
    // Global atomic counter - unique across all venues/threads
    inline std::atomic<uint64_t> g_order_id_counter{0};

    // Fast hex encoding table
    inline constexpr char kHexTable[] = "0123456789abcdef";
}

/**
 * Generate a hex client order ID directly into buffer.
 * Uses atomic counter - guaranteed unique, ~5ns.
 *
 * @param out Buffer of at least 17 bytes (16 chars + null)
 * @return Pointer to out for chaining (optional - primary effect is writing to buffer)
 */
inline char* generate_client_order_id(char* out) {
    uint64_t id = detail::g_order_id_counter.fetch_add(1, std::memory_order_relaxed);
    constexpr size_t kLen = params::buffers::CLIENT_ORDER_ID_LEN;
    // Encode 64-bit counter as hex, left-padded to kLen
    for (size_t i = 0; i < kLen; ++i) {
        size_t idx = kLen - 1 - i;
        out[idx] = detail::kHexTable[id & 0xF];
        id >>= 4;
    }
    out[kLen] = '\0';
    return out;
}

/**
 * Format "symbol|client_id" cancel ID directly into venue_fill_t.order_id.
 * Zero allocation, single snprintf call.
 *
 * @param out Destination buffer (typically venue_fill_t.order_id, 64 bytes)
 * @param out_size Size of destination buffer
 * @param symbol Venue symbol (e.g., "BTCUSDT", "BTC-USDT")
 * @param client_id Client order ID (params::buffers::CLIENT_ORDER_ID_LEN chars)
 * @return Length written (excluding null), or -1 on error (optional - primary effect is writing to buffer)
 */
inline int format_cancel_id(char* out, size_t out_size,
                            const char* symbol, const char* client_id) {
    return snprintf(out, out_size, "%s|%s", symbol, client_id);
}

/**
 * Combined: generate client ID and format cancel ID in one call.
 * Most efficient for typical use case.
 *
 * @param out Destination buffer for "symbol|client_id" format
 * @param out_size Size of destination buffer (typically 64)
 * @param symbol Venue symbol
 * @param client_id_out Optional: also store just the client ID here (17 bytes min)
 * @return Length written to out (optional - primary effect is writing to buffer)
 */
inline int generate_and_format_cancel_id(char* out, size_t out_size,
                                         const char* symbol,
                                         char* client_id_out = nullptr) {
    char client_id[17];
    generate_client_order_id(client_id);
    if (client_id_out) {
        std::memcpy(client_id_out, client_id, 17);
    }
    return snprintf(out, out_size, "%s|%s", symbol, client_id);
}

}  // namespace adapter
