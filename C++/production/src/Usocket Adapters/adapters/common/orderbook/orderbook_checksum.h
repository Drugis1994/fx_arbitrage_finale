#pragma once
// =============================================================================
// Order Book Checksums (CRC32) for WS Integrity
// =============================================================================
//
// OKX: alternate bid/ask fields, top 25 levels (or fewer).
// Kraken: asks then bids, top 10 levels (or fewer), strip '.' and leading zeros.

#include "orderbook/hft_orderbook.h"
#include "parsing/fast_format.h"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <string_view>

namespace orderbook_checksum {

constexpr size_t OKX_CHECKSUM_LEVELS = 25;
constexpr size_t KRAKEN_CHECKSUM_LEVELS = 10;

constexpr std::array<uint32_t, 256> crc32_table() {
    std::array<uint32_t, 256> table{};
    for (uint32_t i = 0; i < 256; ++i) {
        uint32_t c = i;
        for (int k = 0; k < 8; ++k) {
            c = (c & 1) ? (0xEDB88320u ^ (c >> 1)) : (c >> 1);
        }
        table[i] = c;
    }
    return table;
}

constexpr auto CRC32_TABLE = crc32_table();

inline uint32_t crc32_init() {
    return 0xFFFFFFFFu;
}

inline uint32_t crc32_update(uint32_t crc, const uint8_t* data, size_t len) {
    for (size_t i = 0; i < len; ++i) {
        crc = CRC32_TABLE[(crc ^ data[i]) & 0xFFu] ^ (crc >> 8);
    }
    return crc;
}

inline uint32_t crc32_finalize(uint32_t crc) {
    return crc ^ 0xFFFFFFFFu;
}

inline void crc32_append(uint32_t& crc, std::string_view sv) {
    crc = crc32_update(crc, reinterpret_cast<const uint8_t*>(sv.data()), sv.size());
}

inline void crc32_append_char(uint32_t& crc, char c) {
    crc = crc32_update(crc, reinterpret_cast<const uint8_t*>(&c), 1);
}

inline void crc32_append_field(uint32_t& crc, std::string_view sv, bool& first) {
    if (!first) {
        crc32_append_char(crc, ':');
    } else {
        first = false;
    }
    crc32_append(crc, sv);
}

inline size_t kraken_strip_to_buffer(char* out, size_t cap, std::string_view sv) {
    size_t pos = 0;
    bool leading = true;
    for (char c : sv) {
        if (c == '.') continue;
        if (leading && c == '0') continue;
        leading = false;
        if (pos < cap) out[pos++] = c;
    }
    if (pos == 0 && cap > 0) {
        out[pos++] = '0';
    }
    return pos;
}

inline void crc32_append_kraken(uint32_t& crc, std::string_view sv, char* scratch, size_t scratch_size) {
    size_t len = kraken_strip_to_buffer(scratch, scratch_size, sv);
    crc = crc32_update(crc, reinterpret_cast<const uint8_t*>(scratch), len);
}

inline int32_t okx_checksum(const hft::FullBook& book) {
    const size_t levels = std::min({static_cast<size_t>(book.bid_count),
                                    static_cast<size_t>(book.ask_count),
                                    OKX_CHECKSUM_LEVELS});
    uint32_t crc = crc32_init();
    bool first = true;

    for (size_t i = 0; i < levels; ++i) {
        crc32_append_field(crc, fast_fmt::price(book.bid_prices[i]), first);
        crc32_append_field(crc, fast_fmt::qty(book.bid_qtys[i]), first);
        crc32_append_field(crc, fast_fmt::price(book.ask_prices[i]), first);
        crc32_append_field(crc, fast_fmt::qty(book.ask_qtys[i]), first);
    }

    return static_cast<int32_t>(crc32_finalize(crc));
}

inline int32_t kraken_checksum(const hft::FullBook& book, int price_decimals, int qty_decimals) {
    const size_t levels = std::min({static_cast<size_t>(book.bid_count),
                                    static_cast<size_t>(book.ask_count),
                                    KRAKEN_CHECKSUM_LEVELS});
    auto clamp_decimals = [](int v) {
        if (v < 0) return 0;
        if (v > params::buffers::MAX_DECIMAL_ITERATIONS)
            return params::buffers::MAX_DECIMAL_ITERATIONS;
        return v;
    };
    price_decimals = clamp_decimals(price_decimals);
    qty_decimals = clamp_decimals(qty_decimals);

    uint32_t crc = crc32_init();
    char scratch[params::buffers::FORMAT_BUFFER_SIZE];
    auto append_field = [&](double value, int decimals) {
        std::string_view sv = fast_fmt::dbl_fixed(value, decimals);
        crc32_append_kraken(crc, sv, scratch, sizeof(scratch));
    };

    for (size_t i = 0; i < levels; ++i) {
        append_field(book.ask_prices[i], price_decimals);
        append_field(book.ask_qtys[i], qty_decimals);
    }
    for (size_t i = 0; i < levels; ++i) {
        append_field(book.bid_prices[i], price_decimals);
        append_field(book.bid_qtys[i], qty_decimals);
    }

    return static_cast<int32_t>(crc32_finalize(crc));
}

} // namespace orderbook_checksum
