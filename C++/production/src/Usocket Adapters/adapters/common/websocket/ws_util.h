#pragma once
/**
 * ws_util.h - WebSocket Utility Functions
 *
 * Split from ws_base.h for modularity.
 * Contains: Symbol normalization, side parsing, stream building helpers
 */

#include "venue/venue_types.h"
#include "core/config/params.h"

#include <string>
#include <string_view>
#include <vector>

namespace adapter {
namespace ws_util {

// Convert venue symbol format (e.g., "BTC-USDT" -> "BTCUSDT")
inline std::string normalize_symbol(std::string_view sym, char remove_char = '-') {
    std::string result;
    result.reserve(sym.size());
    for (char c : sym) {
        if (c != remove_char) result += c;
    }
    return result;
}

// Convert to lowercase
inline std::string to_lower(std::string_view s) {
    std::string result(s);
    for (char& c : result) {
        if (c >= 'A' && c <= 'Z') c += 32;
    }
    return result;
}

// Convert to uppercase
inline std::string to_upper(std::string_view s) {
    std::string result(s);
    for (char& c : result) {
        if (c >= 'a' && c <= 'z') c -= 32;
    }
    return result;
}

// Build combined stream name (Binance style)
// e.g., ["BTCUSDT", "ETHUSDT"] + CHANNEL_QUOTES -> "btcusdt@bookTicker/ethusdt@bookTicker"
inline std::string build_binance_streams(const std::vector<std::string>& symbols,
                                          int channels,
                                          const char* quote_suffix = "@bookTicker",
                                          const char* trade_suffix = "@aggTrade",
                                          const char* depth_suffix = params::venues::binance::DEPTH_STREAM_SUFFIX) {
    std::string streams;
    for (const auto& sym : symbols) {
        std::string lower = to_lower(sym);
        if (channels & CHANNEL_QUOTES) {
            if (!streams.empty()) streams += '/';
            streams += lower + quote_suffix;
        }
        if (channels & CHANNEL_TRADES) {
            if (!streams.empty()) streams += '/';
            streams += lower + trade_suffix;
        }
        if (channels & CHANNEL_DEPTH) {
            if (!streams.empty()) streams += '/';
            streams += lower + depth_suffix;
        }
    }
    return streams;
}

// Parse side string to int8_t
inline int8_t parse_side(const char* side) {
    if (!side) return 0;
    char c = side[0];
    if (c == 'B' || c == 'b') return 1;   // Buy
    if (c == 'S' || c == 's') return -1;  // Sell
    return 0;
}

// Side to string
inline const char* side_str(int8_t side) {
    return side > 0 ? "BUY" : (side < 0 ? "SELL" : "UNKNOWN");
}

} // namespace ws_util
} // namespace adapter
