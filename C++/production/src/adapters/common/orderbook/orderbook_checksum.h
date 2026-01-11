#pragma once
// =============================================================================
// Order Book Checksums (CRC32) for WS Integrity
// =============================================================================
//
// OKX: alternate bid/ask fields, top 25 levels (or fewer).
// Kraken: asks then bids, top 10 levels (or fewer), strip '.' and leading zeros.
//
// Optimization: Uses slice-by-4 technique for ~4x speedup vs byte-by-byte.
// Processes 4 bytes at a time using 4 lookup tables (4KB total).

#include "orderbook/hft_orderbook.h"
#include "parsing/fast_format.h"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <string_view>

namespace orderbook_checksum {

constexpr size_t OKX_CHECKSUM_LEVELS = 25;
constexpr size_t KRAKEN_CHECKSUM_LEVELS = 10;

// Slice-by-4 CRC32 tables (4 x 256 = 1024 entries, 4KB)
constexpr std::array<std::array<uint32_t, 256>, 4> crc32_tables() {
    std::array<std::array<uint32_t, 256>, 4> tables{};

    // Generate base table (table[0])
    for (uint32_t i = 0; i < 256; ++i) {
        uint32_t c = i;
        for (int k = 0; k < 8; ++k) {
            c = (c & 1) ? (0xEDB88320u ^ (c >> 1)) : (c >> 1);
        }
        tables[0][i] = c;
    }

    // Generate extended tables for slice-by-4
    for (uint32_t i = 0; i < 256; ++i) {
        tables[1][i] = (tables[0][i] >> 8) ^ tables[0][tables[0][i] & 0xFF];
        tables[2][i] = (tables[1][i] >> 8) ^ tables[0][tables[1][i] & 0xFF];
        tables[3][i] = (tables[2][i] >> 8) ^ tables[0][tables[2][i] & 0xFF];
    }

    return tables;
}

inline constexpr auto CRC32_TABLES = crc32_tables();
inline constexpr auto& CRC32_TABLE = CRC32_TABLES[0];  // Backward compatibility

inline uint32_t crc32_init() {
    return 0xFFFFFFFFu;
}

// Optimized slice-by-4 CRC32 update
// Processes 4 bytes at a time for ~4x speedup
inline uint32_t crc32_update(uint32_t crc, const uint8_t* data, size_t len) {
    // Process 4 bytes at a time
    while (len >= 4) {
        uint32_t val;
        std::memcpy(&val, data, sizeof(val));
        crc ^= val;
        crc = CRC32_TABLES[3][(crc      ) & 0xFF] ^
              CRC32_TABLES[2][(crc >>  8) & 0xFF] ^
              CRC32_TABLES[1][(crc >> 16) & 0xFF] ^
              CRC32_TABLES[0][(crc >> 24) & 0xFF];
        data += 4;
        len -= 4;
    }

    // Process remaining bytes
    while (len > 0) {
        crc = CRC32_TABLES[0][(crc ^ *data) & 0xFF] ^ (crc >> 8);
        ++data;
        --len;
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

// Optimized Kraken format: strip dots and leading zeros
// Branch-reduced implementation for better pipeline efficiency
inline size_t kraken_strip_to_buffer(char* out, size_t cap, std::string_view sv) {
    if (sv.empty() || cap == 0) {
        if (cap > 0) out[0] = '0';
        return cap > 0 ? 1 : 0;
    }

    const char* src = sv.data();
    const size_t len = sv.size();
    size_t out_pos = 0;

    // Phase 1: Skip leading zeros and dots until first significant digit
    size_t i = 0;
    while (i < len) {
        char c = src[i];
        if (c != '0' && c != '.') break;  // Found significant digit
        if (c == '.') { ++i; continue; }  // Skip dots
        // c == '0' - might be significant if followed by non-dot, non-zero
        size_t j = i + 1;
        while (j < len && src[j] == '.') ++j;  // Skip dots after this zero
        if (j >= len || (src[j] >= '1' && src[j] <= '9')) {
            // This is a leading zero - skip it
            ++i;
            continue;
        }
        break;  // Zero is significant
    }

    // Phase 2: Copy remaining chars, skipping only dots
    while (i < len && out_pos < cap) {
        char c = src[i++];
        // Branch-free dot skip: only write if not a dot
        bool not_dot = (c != '.');
        out[out_pos] = c;
        out_pos += not_dot;
    }

    // Handle edge case: all zeros/dots -> output "0"
    if (out_pos == 0 && cap > 0) {
        out[0] = '0';
        return 1;
    }

    return out_pos;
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
