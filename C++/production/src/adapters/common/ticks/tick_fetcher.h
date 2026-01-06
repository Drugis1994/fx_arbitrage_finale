#pragma once
// =============================================================================
// Tick Fetcher - REST API Fetchers for Exchange Instrument Info
// =============================================================================
//
// Fetches tick_size and lot_size from each venue's REST API.
// Called at startup to populate the TickTable.
//
// Each venue has different API format:
//   - Binance: GET /api/v3/exchangeInfo
//   - Bybit: GET /v5/market/instruments-info
//   - OKX: GET /api/v5/public/instruments
//   - Coinbase: GET /api/v3/brokerage/market/products
//   - Kraken: GET /0/public/AssetPairs
//   - GateIO: GET /api/v4/spot/currency_pairs
//   - KuCoin: GET /api/v1/symbols
//

#include "ticks/tick_table.h"
#include <string>
#include <functional>

namespace tick_fetcher {

// =============================================================================
// SYMBOL FORMAT CONVERSION
// =============================================================================
// Our internal format is "BASE/QUOTE" but exchanges use different formats

namespace detail {

// Convert "BASE/QUOTE" to exchange-specific format
inline std::string to_binance_symbol(const std::string& sym) {
    // BTC/USDT -> BTCUSDT
    std::string result;
    for (char c : sym) {
        if (c != '/') result += c;
    }
    return result;
}

inline std::string to_bybit_symbol(const std::string& sym) {
    // BTC/USDT -> BTCUSDT
    return to_binance_symbol(sym);
}

inline std::string to_okx_symbol(const std::string& sym) {
    // BTC/USDT -> BTC-USDT
    std::string result;
    for (char c : sym) {
        result += (c == '/') ? '-' : c;
    }
    return result;
}

inline std::string to_coinbase_symbol(const std::string& sym) {
    // BTC/USDT -> BTC-USDT
    return to_okx_symbol(sym);
}

inline std::string to_kraken_symbol(const std::string& sym) {
    // BTC/USDT -> XBTUSDT (Kraken uses XBT for BTC)
    std::string result;
    bool is_btc = (sym.substr(0, 3) == "BTC");
    for (size_t i = 0; i < sym.size(); ++i) {
        if (i < 3 && is_btc) {
            if (i == 0) result += "XBT";
            // skip B,T,C
        } else if (sym[i] != '/') {
            result += sym[i];
        }
    }
    return result;
}

inline std::string to_gateio_symbol(const std::string& sym) {
    // BTC/USDT -> BTC_USDT
    std::string result;
    for (char c : sym) {
        result += (c == '/') ? '_' : c;
    }
    return result;
}

inline std::string to_kucoin_symbol(const std::string& sym) {
    // BTC/USDT -> BTC-USDT
    return to_okx_symbol(sym);
}

}  // namespace detail

// =============================================================================
// REST RESPONSE PARSERS (simdjson-based)
// =============================================================================
// These parse the JSON response and populate TickTable

// Forward declarations - implementations in tick_fetcher.cpp
bool parse_binance_exchange_info(const std::string& json);
bool parse_bybit_instruments(const std::string& json);
bool parse_okx_instruments(const std::string& json);
bool parse_coinbase_products(const std::string& json);
bool parse_kraken_asset_pairs(const std::string& json);
bool parse_gateio_currency_pairs(const std::string& json);
bool parse_kucoin_symbols(const std::string& json);

// =============================================================================
// HIGH-LEVEL FETCH API
// =============================================================================

// Fetch function type: takes URL, returns response body
using HttpFetcher = std::function<std::string(const std::string& url)>;

// Fetch tick info for a venue using provided HTTP fetcher
// Returns number of symbols populated, -1 on error
int fetch_venue_ticks(uint8_t venue_id, HttpFetcher fetcher);

// Fetch all venues (convenience)
int fetch_all_venues(HttpFetcher fetcher);

// =============================================================================
// REST ENDPOINTS
// =============================================================================

namespace endpoints {

constexpr const char* BINANCE_EXCHANGE_INFO = "https://api.binance.com/api/v3/exchangeInfo";
constexpr const char* BYBIT_INSTRUMENTS = "https://api.bybit.com/v5/market/instruments-info?category=spot";
constexpr const char* OKX_INSTRUMENTS = "https://eea.okx.com/api/v5/public/instruments?instType=SPOT";  // EEA for Europe
constexpr const char* COINBASE_PRODUCTS = "https://api.coinbase.com/api/v3/brokerage/market/products";
constexpr const char* KRAKEN_ASSET_PAIRS = "https://api.kraken.com/0/public/AssetPairs";
constexpr const char* GATEIO_CURRENCY_PAIRS = "https://api.gateio.ws/api/v4/spot/currency_pairs";
constexpr const char* KUCOIN_SYMBOLS = "https://api.kucoin.com/api/v1/symbols";

}  // namespace endpoints

}  // namespace tick_fetcher