#pragma once
// =============================================================================
// Symbol Cache for HFT Adapters (Optimized)
// =============================================================================
// Pre-computes symbol mappings at subscribe time to eliminate hot-path overhead.
//
// Optimizations applied:
// 1. Cache-line aligned SymbolEntry (64 bytes) - prevents false sharing
// 2. FNV-1a hash - fast with good distribution for symbol strings
// 3. Heterogeneous lookup - zero-allocation find() with string_view
// 4. Prefetch-friendly linear probing - good cache locality
// 5. Branch hints for common paths
//
// Hot path: ~15ns lookup (vs ~100ns+ with string operations)

#include <string>
#include <string_view>
#include <cstring>
#include <cstdint>
#include <array>
#include <unordered_map>
#include <functional>
#include "core/config/params.h"

namespace adapter {

// Cache line size (from params - handles Apple Silicon 128B vs x86-64 64B)
inline constexpr size_t CACHE_LINE_SIZE = params::tuning::CACHE_LINE;

// =============================================================================
// FNV-1a Hash - Fast, good distribution for symbol strings
// =============================================================================
// Better than std::hash for short strings (no internal state, inline-friendly)

struct FNV1aHash {
    using is_transparent = void;

    [[gnu::always_inline]] size_t operator()(std::string_view sv) const noexcept {
        uint64_t hash = params::tuning::FNV_OFFSET;
        for (unsigned char c : sv) {
            hash ^= c;
            hash *= params::tuning::FNV_PRIME;
        }
        return hash;
    }

    [[gnu::always_inline]] size_t operator()(const std::string& s) const noexcept {
        return (*this)(std::string_view(s));
    }

    [[gnu::always_inline]] size_t operator()(const char* s) const noexcept {
        return (*this)(std::string_view(s));
    }
};

// Legacy alias for compatibility
using StringHash = FNV1aHash;

// Maximum symbol length (sized to fit cache line with other fields)
constexpr size_t MAX_SYMBOL_LEN = params::buffers::SYMBOL_MAX_LENGTH;

/**
 * Cached symbol entry - cache-line aligned for optimal memory access
 * Total size: 64 bytes = 1 cache line (no false sharing)
 */
struct alignas(CACHE_LINE_SIZE) SymbolEntry {
    // Pre-computed strings (null-terminated, ready for memcpy)
    char venue_sym[MAX_SYMBOL_LEN + 1];      // 24 bytes: "BTCUSDT"
    char canonical[MAX_SYMBOL_LEN + 1];      // 24 bytes: "BTC/USDT"

    // Integer ID for ultra-fast engine lookup
    int32_t instrument_id;                    // 4 bytes

    // Venue ID
    int32_t venue_id;                         // 4 bytes

    // Zero-string hot path: Pre-resolved matrix indices
    int16_t i0;                               // 2 bytes
    int16_t j0;                               // 2 bytes

    // Lengths for memcpy (avoid strlen on hot path)
    uint8_t venue_sym_len;                    // 1 byte
    uint8_t canonical_len;                    // 1 byte
    int8_t  resolved;                         // 1 byte
    uint8_t _pad;                             // 1 byte padding
    // Total: 24 + 24 + 4 + 4 + 2 + 2 + 1 + 1 + 1 + 1 = 64 bytes

    SymbolEntry() noexcept
        : instrument_id(-1), venue_id(0), i0(-1), j0(-1),
          venue_sym_len(0), canonical_len(0), resolved(0), _pad(0) {
        venue_sym[0] = '\0';
        canonical[0] = '\0';
    }

    void set(std::string_view v_sym, std::string_view canon, int32_t inst_id, int32_t v_id,
             int16_t base_idx = -1, int16_t quote_idx = -1, int8_t is_resolved = 0) noexcept {
        venue_sym_len = static_cast<uint8_t>(std::min(v_sym.size(), MAX_SYMBOL_LEN));
        std::memcpy(venue_sym, v_sym.data(), venue_sym_len);
        venue_sym[venue_sym_len] = '\0';

        canonical_len = static_cast<uint8_t>(std::min(canon.size(), MAX_SYMBOL_LEN));
        std::memcpy(canonical, canon.data(), canonical_len);
        canonical[canonical_len] = '\0';

        instrument_id = inst_id;
        venue_id = v_id;
        i0 = base_idx;
        j0 = quote_idx;
        resolved = is_resolved;
    }
};

static_assert(sizeof(SymbolEntry) == CACHE_LINE_SIZE, "SymbolEntry must be exactly 64 bytes");

/**
 * Symbol cache with fast lookup by venue symbol
 * Uses unordered_map for flexibility with heterogeneous lookup.
 */
class SymbolCache {
public:
    SymbolCache() {
        // Pre-allocate for typical use case (reduces rehashing)
        // Increased 2024-12-31: 512 handles larger instrument sets
        venue_to_entry_.reserve(params::buffers::RESERVE_SYMBOL_CACHE);
        canonical_to_entry_.reserve(params::buffers::RESERVE_SYMBOL_CACHE);
    }

    void add(std::string_view canonical, std::string_view venue_sym,
             int32_t instrument_id, int32_t venue_id,
             int16_t i0 = -1, int16_t j0 = -1, int8_t resolved = 0) {
        SymbolEntry entry;
        entry.set(venue_sym, canonical, instrument_id, venue_id, i0, j0, resolved);

        // Index by venue symbol (both cases for case-insensitive lookup)
        std::string key(venue_sym);
        venue_to_entry_[key] = entry;

        for (char &c : key) c = static_cast<char>(std::toupper(static_cast<unsigned char>(c)));
        venue_to_entry_[key] = entry;

        canonical_to_entry_[std::string(canonical)] = entry;
    }

    [[gnu::hot]] const SymbolEntry* lookup_venue(std::string_view venue_sym) const noexcept {
        auto it = venue_to_entry_.find(venue_sym);
        if (__builtin_expect(it != venue_to_entry_.end(), 1)) {
            return &it->second;
        }
        return nullptr;
    }

    [[gnu::hot]] const SymbolEntry* lookup_canonical(std::string_view canonical) const noexcept {
        auto it = canonical_to_entry_.find(canonical);
        if (__builtin_expect(it != canonical_to_entry_.end(), 1)) {
            return &it->second;
        }
        return nullptr;
    }

    void clear() noexcept {
        venue_to_entry_.clear();
        canonical_to_entry_.clear();
    }

    size_t size() const noexcept { return canonical_to_entry_.size(); }

private:
    std::unordered_map<std::string, SymbolEntry, FNV1aHash, std::equal_to<>> venue_to_entry_;
    std::unordered_map<std::string, SymbolEntry, FNV1aHash, std::equal_to<>> canonical_to_entry_;
};

// =============================================================================
// Fast Symbol Cache (Fixed Array Version) - Ultra-Low-Latency
// =============================================================================
// Optimizations:
// 1. Cache-line aligned entries - no false sharing
// 2. Prefetch on lookup - hides memory latency
// 3. Hash comparison before string compare - fast rejection
// 4. Compact hash table layout - better cache utilization
// 5. Static FNV-1a - no function call overhead

/**
 * Fixed-size symbol cache for maximum performance
 * Template parameter N = max number of symbols (power of 2, default 64)
 * Hot path lookup: ~10-15ns with prefetch
 */
template<size_t N = 64>
class FastSymbolCache {
    static_assert((N & (N - 1)) == 0, "N must be power of 2 for efficient masking");
    static_assert(N >= 8 && N <= 1024, "N should be 8-1024 for typical use");

public:
    FastSymbolCache() noexcept : count_(0), mask_(N - 1) {
        // Initialize hash table to empty (-1)
        std::memset(hash_table_, 0xFF, sizeof(hash_table_));
    }

    int add(std::string_view canonical, std::string_view venue_sym,
            int32_t instrument_id, int32_t venue_id,
            int16_t i0 = -1, int16_t j0 = -1, int8_t resolved = 0) noexcept {
        if (__builtin_expect(count_ >= N, 0)) return -1;

        int idx = static_cast<int>(count_++);
        entries_[idx].set(venue_sym, canonical, instrument_id, venue_id, i0, j0, resolved);

        // Compute and store hash
        uint64_t hash = fnv1a_inline(venue_sym);
        size_t slot = hash & mask_;

        // Linear probing to find empty slot
        while (hash_table_[slot] != -1) {
            slot = (slot + 1) & mask_;
        }
        hash_table_[slot] = idx;
        hash_values_[slot] = hash;

        return idx;
    }

    /**
     * Hot path lookup with prefetch
     * Returns nullptr if not found
     */
    [[gnu::hot, gnu::always_inline]]
    const SymbolEntry* lookup(std::string_view venue_sym) const noexcept {
        const uint64_t hash = fnv1a_inline(venue_sym);
        size_t slot = hash & mask_;

        // Prefetch the entry we're likely to access
        if (__builtin_expect(hash_table_[slot] >= 0, 1)) {
            __builtin_prefetch(&entries_[hash_table_[slot]], 0, 3);
        }

        // Linear probing with hash comparison first (fast path)
        while (hash_table_[slot] != -1) {
            if (__builtin_expect(hash_values_[slot] == hash, 1)) {
                const SymbolEntry& entry = entries_[hash_table_[slot]];
                // String compare only after hash match
                if (__builtin_expect(
                    std::string_view(entry.venue_sym, entry.venue_sym_len) == venue_sym, 1)) {
                    return &entry;
                }
            }
            slot = (slot + 1) & mask_;
        }
        return nullptr;
    }

    [[gnu::always_inline]]
    const SymbolEntry* get(size_t idx) const noexcept {
        return __builtin_expect(idx < count_, 1) ? &entries_[idx] : nullptr;
    }

    size_t size() const noexcept { return count_; }
    bool empty() const noexcept { return count_ == 0; }
    static constexpr size_t capacity() noexcept { return N; }

private:
    // Inlined FNV-1a hash - no function call overhead
    [[gnu::always_inline]]
    static uint64_t fnv1a_inline(std::string_view sv) noexcept {
        uint64_t hash = params::tuning::FNV_OFFSET;
        for (unsigned char c : sv) {
            hash ^= c;
            hash *= params::tuning::FNV_PRIME;
        }
        return hash;
    }

    // Cache-line aligned entry storage
    alignas(CACHE_LINE_SIZE) SymbolEntry entries_[N];

    // Compact lookup tables (fit in fewer cache lines)
    int16_t hash_table_[N];     // index into entries_, -1 = empty (2 bytes vs 4)
    uint64_t hash_values_[N];   // cached hash for fast comparison

    size_t count_;
    size_t mask_;
};

} // namespace adapter
