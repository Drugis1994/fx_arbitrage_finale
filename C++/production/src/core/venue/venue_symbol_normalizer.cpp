#include "venue/venue_symbol_normalizer.h"

#include <algorithm>
#include <cctype>
#include <cstring>

// =============================================================================
// Known Quote Currencies (for splitting concatenated symbols like "BTCUSDT")
// Ordered longest-first for greedy matching
// =============================================================================
static const char* QUOTE_SUFFIXES[] = {
    // Stablecoins (longest first)
    "FDUSD", "TUSD", "BUSD", "USDT", "USDC", "USDP", "GUSD", "PYUSD",
    // Fiat
    "USD", "EUR", "GBP", "JPY", "AUD", "CAD", "CHF", "NZD", "SGD", "HKD",
    // Major crypto
    "BTC", "ETH", "BNB", "SOL", "XRP", "DOGE", "ADA", "DOT", "AVAX",
    nullptr
};

// =============================================================================
// Currency Aliases (venue-specific → canonical)
// =============================================================================
struct CcyAlias {
    const char* alias;
    const char* canonical;
};

static const CcyAlias CCY_TO_CANONICAL[] = {
    // Kraken prefixes
    {"XBT", "BTC"},    // Kraken uses XBT for Bitcoin
    {"XXBT", "BTC"},   // Kraken REST format
    {"XETH", "ETH"},   // Kraken REST format
    {"XLTC", "LTC"},   // Kraken REST format
    {"XXRP", "XRP"},   // Kraken REST format
    {"XXLM", "XLM"},   // Kraken REST format
    {"XDOGE", "DOGE"}, // Kraken REST format
    {"XXMR", "XMR"},   // Kraken REST format
    {"ZUSD", "USD"},   // Kraken fiat prefix
    {"ZEUR", "EUR"},   // Kraken fiat prefix
    {"ZGBP", "GBP"},   // Kraken fiat prefix
    {"ZJPY", "JPY"},   // Kraken fiat prefix
    {"ZCAD", "CAD"},   // Kraken fiat prefix
    {"ZAUD", "AUD"},   // Kraken fiat prefix
    // Wrapped/staked variants
    {"ETH2", "ETH"},   // Staked ETH variants
    {"WETH", "ETH"},   // Wrapped ETH
    {"WBTC", "BTC"},   // Wrapped BTC
    // NOTE: USD is NOT converted to USDT - they are different currencies!
    {nullptr, nullptr}
};

// =============================================================================
// Venue-specific Currency Mappings (canonical → venue)
// =============================================================================
struct VenueCcyMap {
    const char* venue;
    const char* canonical;
    const char* venue_ccy;
};

static const VenueCcyMap CCY_TO_VENUE[] = {
    // Kraken REST uses concatenated format with prefixes
    {"kraken", "BTC", "XBT"},
    {"kraken", "ETH", "ETH"},    // ETH stays as ETH
    {"kraken", "USD", "USD"},    // Fiat stays as-is
    {"kraken", "EUR", "EUR"},
    {"kraken", "USDT", "USDT"},  // Stablecoins stay as-is
    {"kraken", "USDC", "USDC"},
    // Kraken WebSocket uses slash format
    {"kraken_ws", "BTC", "XBT"},
    {"kraken_ws", "ETH", "ETH"},
    {"kraken_ws", "USD", "USD"},
    {"kraken_ws", "EUR", "EUR"},
    {"kraken_ws", "USDT", "USDT"},
    {"kraken_ws", "USDC", "USDC"},
    // OKX uses standard names
    {"okx", "USDT", "USDT"},
    {"okx", "USDC", "USDC"},
    {"okx", "EUR", "EUR"},
    // Binance uses standard names
    {"binance", "USDT", "USDT"},
    {"binance", "USDC", "USDC"},
    {"binance", "EUR", "EUR"},
    {"binance", "FDUSD", "FDUSD"},
    {"binance", "BNB", "BNB"},
    // Coinbase uses standard names but USD not USDT
    {"coinbase", "USD", "USD"},
    {"coinbase", "USDT", "USDT"},
    {"coinbase", "USDC", "USDC"},
    {"coinbase", "EUR", "EUR"},
    {nullptr, nullptr, nullptr}
};

// =============================================================================
// Helper Functions
// =============================================================================

static std::string to_upper(std::string_view sv) {
    std::string result;
    result.reserve(sv.size());
    for (char c : sv) {
        result += static_cast<char>(std::toupper(static_cast<unsigned char>(c)));
    }
    return result;
}

static std::string strip_spaces(std::string_view sv) {
    std::string result;
    result.reserve(sv.size());
    for (char c : sv) {
        if (!std::isspace(static_cast<unsigned char>(c))) {
            result += c;
        }
    }
    return result;
}

// =============================================================================
// Core Implementation
// =============================================================================

std::string ccy_normalize(std::string_view ccy) {
    std::string upper = to_upper(ccy);

    // Check aliases
    for (int i = 0; CCY_TO_CANONICAL[i].alias; ++i) {
        if (upper == CCY_TO_CANONICAL[i].alias) {
            return CCY_TO_CANONICAL[i].canonical;
        }
    }
    return upper;
}

static std::string ccy_to_venue(std::string_view ccy, std::string_view venue) {
    std::string normalized = ccy_normalize(ccy);

    // Check venue-specific mappings
    for (int i = 0; CCY_TO_VENUE[i].venue; ++i) {
        if (venue == CCY_TO_VENUE[i].venue && normalized == CCY_TO_VENUE[i].canonical) {
            return CCY_TO_VENUE[i].venue_ccy;
        }
    }
    return normalized;
}

bool sym_parse(std::string_view sym, std::string& base, std::string& quote) {
    if (sym.empty()) return false;

    // Strip spaces and uppercase
    std::string clean = strip_spaces(sym);
    std::transform(clean.begin(), clean.end(), clean.begin(),
                   [](unsigned char c) { return std::toupper(c); });

    // Replace common delimiters with /
    for (char& c : clean) {
        if (c == '-' || c == '_') c = '/';
    }

    // Find delimiter
    auto pos = clean.find('/');
    if (pos != std::string::npos && pos > 0 && pos < clean.size() - 1) {
        base = ccy_normalize(clean.substr(0, pos));
        quote = ccy_normalize(clean.substr(pos + 1));
        return !base.empty() && !quote.empty();
    }

    // No delimiter: try to split concatenated symbols (e.g., "BTCUSDT")
    for (int i = 0; QUOTE_SUFFIXES[i]; ++i) {
        std::string_view suffix = QUOTE_SUFFIXES[i];
        if (clean.size() > suffix.size()) {
            size_t base_len = clean.size() - suffix.size();
            if (clean.substr(base_len) == suffix) {
                base = ccy_normalize(clean.substr(0, base_len));
                quote = ccy_normalize(suffix);
                if (!base.empty()) {
                    return true;
                }
            }
        }
    }

    return false;
}

std::string sym_to_canonical(std::string_view sym) {
    std::string base, quote;
    if (!sym_parse(sym, base, quote)) {
        return "";
    }
    return base + "/" + quote;
}

std::string sym_to_venue(std::string_view canonical, std::string_view venue) {
    std::string base, quote;
    if (!sym_parse(canonical, base, quote)) {
        return std::string(canonical);
    }

    // Get venue-specific currency codes
    std::string venue_base = ccy_to_venue(base, venue);
    std::string venue_quote = ccy_to_venue(quote, venue);

    // Format based on venue
    if (venue == VENUE_BINANCE) {
        // Binance: no delimiter (BTCUSDT)
        return venue_base + venue_quote;
    }
    if (venue == VENUE_KRAKEN) {
        // Kraken REST: no delimiter (XBTUSD)
        return venue_base + venue_quote;
    }
    if (venue == VENUE_KRAKEN_WS) {
        // Kraken WebSocket: slash delimiter (XBT/USD)
        return venue_base + "/" + venue_quote;
    }
    if (venue == VENUE_COINBASE) {
        // Coinbase: dash delimiter (BTC-USD)
        return venue_base + "-" + venue_quote;
    }
    if (venue == VENUE_BYBIT) {
        // Bybit: no delimiter (BTCUSDT)
        return venue_base + venue_quote;
    }
    if (venue == VENUE_OKX) {
        // OKX: dash delimiter (BTC-USDT)
        return venue_base + "-" + venue_quote;
    }
    if (venue == VENUE_GATEIO) {
        // Gate.io: underscore delimiter (BTC_USDT)
        return venue_base + "_" + venue_quote;
    }
    if (venue == VENUE_KUCOIN) {
        // KuCoin: dash delimiter (BTC-USDT)
        return venue_base + "-" + venue_quote;
    }

    // Default: canonical format
    return venue_base + "/" + venue_quote;
}

std::string sym_from_venue(std::string_view venue_sym, std::string_view venue) {
    (void)venue;
    // For most venues, sym_to_canonical handles it
    // Special handling for venue-specific delimiters is already in sym_parse
    return sym_to_canonical(venue_sym);
}
