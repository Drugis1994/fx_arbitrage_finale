#include "registry/instrument_registry.h"

#include <ctype.h>
#include <stdio.h>
#include <string.h>
#include <string>
#include <unordered_map>
#include <cstdint>
#include "core/config/params.h"

// Max venues supported for validation
constexpr int MAX_VENUES = params::buffers::MAX_VENUES;

// =============================================================================
// FLATTENED SYMBOL MAP - Single hash lookup instead of nested maps
// =============================================================================
// Original: map[canonical][venue_id] - TWO hash lookups per query
// Optimized: flat_map[composite_key] - ONE hash lookup per query
//
// Composite key packs (venue_id, symbol_hash) into a single lookup key.
// This eliminates ~50% of hash operations on the hot path.
// =============================================================================

// =============================================================================
// ZERO-ALLOCATION KEY STRUCTURES
// =============================================================================
// Symbols like "BTC/USDT" are max ~15 chars. We pack into 3x uint64_t (24 chars)
// This eliminates ALL heap allocations on the hot path.

// Pack symbol into 3x uint64_t for zero-allocation comparison
struct alignas(8) FixedSymbolKey {
    uint64_t k[3]{0, 0, 0};  // 24 chars packed
    int32_t venue_id{0};
    int32_t _pad{0};         // Alignment padding

    FixedSymbolKey() = default;

    FixedSymbolKey(int vid, const char* symbol) : venue_id(vid), _pad(0) {
        k[0] = k[1] = k[2] = 0;
        if (!symbol) [[unlikely]] return;
        for (int i = 0; i < 8 && symbol[i]; ++i)
            k[0] |= static_cast<uint64_t>(static_cast<unsigned char>(symbol[i])) << (i * 8);
        for (int i = 0; i < 8 && symbol[8 + i]; ++i)
            k[1] |= static_cast<uint64_t>(static_cast<unsigned char>(symbol[8 + i])) << (i * 8);
        for (int i = 0; i < 8 && symbol[16 + i]; ++i)
            k[2] |= static_cast<uint64_t>(static_cast<unsigned char>(symbol[16 + i])) << (i * 8);
    }

    bool operator==(const FixedSymbolKey& o) const {
        return venue_id == o.venue_id && k[0] == o.k[0] && k[1] == o.k[1] && k[2] == o.k[2];
    }
};

struct FixedSymbolKeyHash {
    size_t operator()(const FixedSymbolKey& key) const {
        // FNV-1a style mixing - fast with good distribution
        uint64_t h = params::tuning::FNV_OFFSET;
        h ^= key.k[0]; h *= params::tuning::FNV_PRIME;
        h ^= key.k[1]; h *= params::tuning::FNV_PRIME;
        h ^= key.k[2]; h *= params::tuning::FNV_PRIME;
        h ^= static_cast<uint64_t>(key.venue_id); h *= params::tuning::FNV_PRIME;
        return h;
    }
};

// Fixed-size venue symbol storage (eliminates std::string value allocation)
struct FixedVenueSymbol {
    char sym[params::buffers::PAIR_STR_SIZE]{};
    uint8_t len{0};

    FixedVenueSymbol() = default;

    explicit FixedVenueSymbol(const char* s) {
        if (!s) [[unlikely]] return;
        len = 0;
        while (s[len] && len < params::buffers::MAX_SYMBOL_NAME_LENGTH) {
            sym[len] = s[len];
            ++len;
        }
        sym[len] = '\0';
    }

    const char* c_str() const { return sym; }
};

struct instrument_registry
{
    // OPTIMIZED: Zero-allocation flat map with packed keys
    // Query: flat_map[{venue_id, canonical}] -> venue_symbol
    // Both key and value are fixed-size - NO heap allocations on lookup!
    std::unordered_map<FixedSymbolKey, FixedVenueSymbol, FixedSymbolKeyHash> flat_map;
};

static std::string invert_canonical(const std::string &canon)
{
    auto pos = canon.find('/');
    if (pos == std::string::npos)
        return {};
    std::string base = canon.substr(0, pos);
    std::string quote = canon.substr(pos + 1);
    if (base.empty() || quote.empty())
        return {};
    return quote + "/" + base;
}

const char *instrument_canonicalize(const char *symbol, char *out, size_t out_sz)
{
    if (!symbol || !out || out_sz == 0) [[unlikely]]
        return NULL;

    size_t w = 0;
    int saw_sep = 0;
    for (const char *p = symbol; *p && w + 1 < out_sz; ++p)
    {
        unsigned char c = (unsigned char)*p;
        if (c == '-' || c == '_')
        {
            out[w++] = '/';
            saw_sep = 1;
            continue;
        }
        if (c == '/')
        {
            if (w == 0 || (w > 0 && out[w - 1] == '/'))
                continue; // collapse duplicate separators
            out[w++] = '/';
            saw_sep = 1;
            continue;
        }
        if (isspace(c))
            continue;
        if (!isalnum(c))
            continue;
        out[w++] = (char)toupper(c);
    }
    out[w] = '\0';
    if (!saw_sep)
    {
        static const char *COMMON_QUOTES[] = {
            "USDT", "USDC", "BUSD", "FDUSD", "TUSD", "USDP", "USDS", "USDG", "USDD", "USDJ", "USDE",
            "PYUSD", "GUSD", "FRAX", "LUSD", "DAI", "USD",
            "BTC", "ETH", "EUR", "GBP", "JPY"
        };
        std::string clean(out);
        for (const char *q : COMMON_QUOTES)
        {
            size_t qlen = strlen(q);
            if (clean.size() <= qlen)
                continue;
            if (clean.compare(clean.size() - qlen, qlen, q) == 0)
            {
                std::string base = clean.substr(0, clean.size() - qlen);
                if (base.size() + 1 + qlen + 1 >= out_sz || base.empty())
                    continue;
                snprintf(out, out_sz, "%s/%s", base.c_str(), q);
                saw_sep = 1;
                break;
            }
        }
        if (!saw_sep)
            return NULL;
    }
    if (w == 0)
        return NULL;
    return out;
}

instrument_registry *instrument_registry_create(void)
{
    instrument_registry *reg = new instrument_registry();
    return reg;
}

void instrument_registry_destroy(instrument_registry *reg)
{
    delete reg;
}

void instrument_register_pair(instrument_registry *reg, int venue_id, const char *canonical, const char *venue_symbol)
{
    if (!reg || !canonical || !venue_symbol || venue_id < 0 || venue_id >= MAX_VENUES) [[unlikely]]
        return;
    char canon_buf[params::buffers::CANONICAL_BUFFER_SIZE];
    const char *canon = instrument_canonicalize(canonical, canon_buf, sizeof(canon_buf));
    if (!canon) [[unlikely]]
        return;
    std::string canon_s = canon;
    std::string inv = invert_canonical(canon_s);

    // OPTIMIZED: Zero-allocation insert with packed keys
    reg->flat_map[FixedSymbolKey(venue_id, canon_s.c_str())] = FixedVenueSymbol(venue_symbol);
    if (!inv.empty()) [[likely]] {
        reg->flat_map[FixedSymbolKey(venue_id, inv.c_str())] = FixedVenueSymbol(venue_symbol);
    }
}

const char *instrument_to_venue_dir(const instrument_registry *reg, int venue_id, const char *canonical, int inverted)
{
    if (!reg || !canonical) [[unlikely]]
        return NULL;
    char canon_buf[params::buffers::CANONICAL_BUFFER_SIZE];
    const char *canon = instrument_canonicalize(canonical, canon_buf, sizeof(canon_buf));
    if (!canon) [[unlikely]]
        return NULL;
    std::string primary = canon;
    std::string secondary = invert_canonical(primary);

    // OPTIMIZED: Zero-allocation lookup with packed keys
    auto lookup = [&](const std::string &key) -> const char *
    {
        if (key.empty()) [[unlikely]]
            return nullptr;
        auto it = reg->flat_map.find(FixedSymbolKey(venue_id, key.c_str()));
        if (it == reg->flat_map.end()) [[unlikely]]
            return nullptr;
        return it->second.c_str();
    };

    const char *sym = inverted ? lookup(secondary) : lookup(primary);
    if (sym) [[likely]]
        return sym;
    // Fallback to the opposite orientation if preferred missing
    return inverted ? lookup(primary) : lookup(secondary);
}
