#include "registry/symbol_limits_registry.h"
#include "core/config/params.h"

#include <mutex>
#include <string>
#include <unordered_map>

namespace {

struct SymbolKey {
    int venue_id;
    std::string symbol;

    bool operator==(const SymbolKey& other) const {
        return venue_id == other.venue_id && symbol == other.symbol;
    }
};

struct SymbolKeyHash {
    size_t operator()(const SymbolKey& key) const {
        size_t h1 = std::hash<int>{}(key.venue_id);
        size_t h2 = std::hash<std::string>{}(key.symbol);
        return h1 ^ (h2 + 0x9e3779b97f4a7c15ULL + (h1 << 6) + (h1 >> 2));
    }
};

static const symbol_limits_t kDefaultLimits = {
    .min_qty = 0.0,
    .max_qty = params::risk::DEFAULT_MAX_QTY,
    .step_size = 0.0,     // 0 = no step checking
    .min_notional = 0.0,  // 0 = no notional checking
    .price_precision = params::buffers::DEFAULT_PRICE_PRECISION,
    .qty_precision = params::buffers::DEFAULT_QTY_PRECISION
};

static std::unordered_map<SymbolKey, symbol_limits_t, SymbolKeyHash> g_limits;
static std::mutex g_limits_mtx;

static SymbolKey make_key(int venue_id, const char *canonical) {
    SymbolKey key;
    key.venue_id = venue_id;
    if (canonical) {
        key.symbol = canonical;
    }
    return key;
}

}  // namespace

void symbol_limits_register(int venue_id, const char *canonical, const symbol_limits_t *limits) {
    if (venue_id < 0 || !canonical || !limits || !canonical[0]) {
        return;
    }
    std::lock_guard<std::mutex> lock(g_limits_mtx);
    g_limits[make_key(venue_id, canonical)] = *limits;
}

bool symbol_limits_lookup(int venue_id, const char *canonical, symbol_limits_t *out) {
    if (!out) {
        return false;
    }
    if (venue_id < 0 || !canonical || !canonical[0]) {
        *out = kDefaultLimits;
        return false;
    }
    std::lock_guard<std::mutex> lock(g_limits_mtx);
    auto it = g_limits.find(make_key(venue_id, canonical));
    if (it == g_limits.end()) {
        *out = kDefaultLimits;
        return false;
    }
    *out = it->second;
    return true;
}

symbol_limits_t symbol_limits_default(void) {
    return kDefaultLimits;
}
