/**
 * tick_fetcher.cpp - REST API Parsers for Exchange Instrument Info
 *
 * Parses tick_size and lot_size from each venue's REST API response.
 */

#include "ticks/tick_fetcher.h"
#include "parsing/fast_parser.h"
#include <simdjson.h>
#include <iostream>

using namespace simdjson;

namespace tick_fetcher {

// =============================================================================
// BINANCE: /api/v3/exchangeInfo
// =============================================================================
// Response format:
// {
//   "symbols": [{
//     "symbol": "BTCUSDT",
//     "filters": [
//       {"filterType": "PRICE_FILTER", "tickSize": "0.01"},
//       {"filterType": "LOT_SIZE", "stepSize": "0.00001"}
//     ]
//   }]
// }

bool parse_binance_exchange_info(const std::string& json) {
    dom::parser parser;
    padded_string padded(json.data(), json.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    auto symbols_result = doc["symbols"];
    if (symbols_result.error() || !symbols_result.is_array()) return false;

    auto& table = tick_table::TickTable::instance();
    int count = 0;

    for (dom::element sym : symbols_result.get_array().value()) {
        std::string_view symbol_sv;
        if (sym["symbol"].get_string().get(symbol_sv)) continue;

        double tick_size = 0.0, lot_size = 0.0;

        auto filters = sym["filters"];
        if (!filters.error() && filters.is_array()) {
            for (dom::element f : filters.get_array().value()) {
                std::string_view filter_type;
                if (f["filterType"].get_string().get(filter_type)) continue;

                if (filter_type == "PRICE_FILTER") {
                    std::string_view ts;
                    if (!f["tickSize"].get_string().get(ts)) {
                        fast_parse::parse_double(ts, tick_size);
                    }
                } else if (filter_type == "LOT_SIZE") {
                    std::string_view ss;
                    if (!f["stepSize"].get_string().get(ss)) {
                        fast_parse::parse_double(ss, lot_size);
                    }
                }
            }
        }

        if (tick_size > 0 && lot_size > 0) {
            // Convert BTCUSDT to BTC/USDT for internal format
            // We store with the exchange format as key since that's what adapters use
            table.set_info(tick_table::BINANCE, symbol_sv, tick_size, lot_size);
            ++count;
        }
    }

    std::cerr << "[tick_fetcher] Binance: loaded " << count << " symbols\n";
    return count > 0;
}

// =============================================================================
// BYBIT: /v5/market/instruments-info
// =============================================================================
// Response format:
// {
//   "result": {
//     "list": [{
//       "symbol": "BTCUSDT",
//       "priceFilter": {"tickSize": "0.01"},
//       "lotSizeFilter": {"basePrecision": "0.000001", "quotePrecision": "0.00000001", "minOrderQty": "0.000048"}
//     }]
//   }
// }

bool parse_bybit_instruments(const std::string& json) {
    dom::parser parser;
    padded_string padded(json.data(), json.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    auto result = doc["result"];
    if (result.error()) return false;

    auto list = result["list"];
    if (list.error() || !list.is_array()) return false;

    auto& table = tick_table::TickTable::instance();
    int count = 0;

    for (dom::element sym : list.get_array().value()) {
        std::string_view symbol_sv;
        if (sym["symbol"].get_string().get(symbol_sv)) continue;

        double tick_size = 0.0, lot_size = 0.0;

        auto price_filter = sym["priceFilter"];
        if (!price_filter.error()) {
            std::string_view ts;
            if (!price_filter["tickSize"].get_string().get(ts)) {
                fast_parse::parse_double(ts, tick_size);
            }
        }

        auto lot_filter = sym["lotSizeFilter"];
        if (!lot_filter.error()) {
            std::string_view bp;
            if (!lot_filter["basePrecision"].get_string().get(bp)) {
                fast_parse::parse_double(bp, lot_size);
            }
        }

        if (tick_size > 0 && lot_size > 0) {
            table.set_info(tick_table::BYBIT, symbol_sv, tick_size, lot_size);
            ++count;
        }
    }

    std::cerr << "[tick_fetcher] Bybit: loaded " << count << " symbols\n";
    return count > 0;
}

// =============================================================================
// OKX: /api/v5/public/instruments
// =============================================================================
// Response format:
// {
//   "data": [{
//     "instId": "BTC-USDT",
//     "tickSz": "0.1",
//     "lotSz": "0.00000001"
//   }]
// }

bool parse_okx_instruments(const std::string& json) {
    dom::parser parser;
    padded_string padded(json.data(), json.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    auto data = doc["data"];
    if (data.error() || !data.is_array()) return false;

    auto& table = tick_table::TickTable::instance();
    int count = 0;

    for (dom::element sym : data.get_array().value()) {
        std::string_view symbol_sv;
        if (sym["instId"].get_string().get(symbol_sv)) continue;

        double tick_size = 0.0, lot_size = 0.0;

        std::string_view ts, ls;
        if (!sym["tickSz"].get_string().get(ts)) {
            fast_parse::parse_double(ts, tick_size);
        }
        if (!sym["lotSz"].get_string().get(ls)) {
            fast_parse::parse_double(ls, lot_size);
        }

        if (tick_size > 0 && lot_size > 0) {
            table.set_info(tick_table::OKX, symbol_sv, tick_size, lot_size);
            ++count;
        }
    }

    std::cerr << "[tick_fetcher] OKX: loaded " << count << " symbols\n";
    return count > 0;
}

// =============================================================================
// COINBASE: /api/v3/brokerage/market/products
// =============================================================================
// Response format:
// {
//   "products": [{
//     "product_id": "BTC-USD",
//     "quote_increment": "0.01",
//     "base_increment": "0.00000001"
//   }]
// }

bool parse_coinbase_products(const std::string& json) {
    dom::parser parser;
    padded_string padded(json.data(), json.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    auto products = doc["products"];
    if (products.error() || !products.is_array()) return false;

    auto& table = tick_table::TickTable::instance();
    int count = 0;

    for (dom::element sym : products.get_array().value()) {
        std::string_view symbol_sv;
        if (sym["product_id"].get_string().get(symbol_sv)) continue;

        double tick_size = 0.0, lot_size = 0.0;

        std::string_view qi, bi;
        if (!sym["quote_increment"].get_string().get(qi)) {
            fast_parse::parse_double(qi, tick_size);
        }
        if (!sym["base_increment"].get_string().get(bi)) {
            fast_parse::parse_double(bi, lot_size);
        }

        if (tick_size > 0 && lot_size > 0) {
            table.set_info(tick_table::COINBASE, symbol_sv, tick_size, lot_size);
            ++count;
        }
    }

    std::cerr << "[tick_fetcher] Coinbase: loaded " << count << " symbols\n";
    return count > 0;
}

// =============================================================================
// KRAKEN: /0/public/AssetPairs
// =============================================================================
// Response format:
// {
//   "result": {
//     "XXBTZUSD": {
//       "pair_decimals": 1,
//       "lot_decimals": 8
//     }
//   }
// }
// tick_size = 10^(-pair_decimals), lot_size = 10^(-lot_decimals)

bool parse_kraken_asset_pairs(const std::string& json) {
    dom::parser parser;
    padded_string padded(json.data(), json.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    auto result = doc["result"];
    if (result.error() || !result.is_object()) return false;

    auto& table = tick_table::TickTable::instance();
    int count = 0;

    for (auto [key, value] : result.get_object().value()) {
        // Skip error field
        if (key == "error") continue;

        int64_t pair_decimals = 0, lot_decimals = 0;
        if (value["pair_decimals"].get_int64().get(pair_decimals)) continue;
        if (value["lot_decimals"].get_int64().get(lot_decimals)) continue;

        // Calculate tick/lot size from decimals
        double tick_size = 1.0;
        for (int i = 0; i < pair_decimals; ++i) tick_size *= 0.1;
        double lot_size = 1.0;
        for (int i = 0; i < lot_decimals; ++i) lot_size *= 0.1;

        if (tick_size > 0 && lot_size > 0) {
            table.set_info(tick_table::KRAKEN, key, tick_size, lot_size);
            ++count;
        }
    }

    std::cerr << "[tick_fetcher] Kraken: loaded " << count << " symbols\n";
    return count > 0;
}

// =============================================================================
// GATEIO: /api/v4/spot/currency_pairs
// =============================================================================
// Response format (array):
// [{
//   "id": "BTC_USDT",
//   "precision": 2,
//   "amount_precision": 4
// }]
// tick_size = 10^(-precision), lot_size = 10^(-amount_precision)

bool parse_gateio_currency_pairs(const std::string& json) {
    dom::parser parser;
    padded_string padded(json.data(), json.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    if (!doc.is_array()) return false;

    auto& table = tick_table::TickTable::instance();
    int count = 0;

    for (dom::element sym : doc.get_array().value()) {
        std::string_view symbol_sv;
        if (sym["id"].get_string().get(symbol_sv)) continue;

        int64_t precision = 0, amount_precision = 0;
        if (sym["precision"].get_int64().get(precision)) continue;
        if (sym["amount_precision"].get_int64().get(amount_precision)) continue;

        // Calculate tick/lot size from precision
        double tick_size = 1.0;
        for (int i = 0; i < precision; ++i) tick_size *= 0.1;
        double lot_size = 1.0;
        for (int i = 0; i < amount_precision; ++i) lot_size *= 0.1;

        if (tick_size > 0 && lot_size > 0) {
            table.set_info(tick_table::GATEIO, symbol_sv, tick_size, lot_size);
            ++count;
        }
    }

    std::cerr << "[tick_fetcher] GateIO: loaded " << count << " symbols\n";
    return count > 0;
}

// =============================================================================
// KUCOIN: /api/v1/symbols
// =============================================================================
// Response format:
// {
//   "data": [{
//     "symbol": "BTC-USDT",
//     "priceIncrement": "0.1",
//     "baseIncrement": "0.0001"
//   }]
// }

bool parse_kucoin_symbols(const std::string& json) {
    dom::parser parser;
    padded_string padded(json.data(), json.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    auto data = doc["data"];
    if (data.error() || !data.is_array()) return false;

    auto& table = tick_table::TickTable::instance();
    int count = 0;

    for (dom::element sym : data.get_array().value()) {
        std::string_view symbol_sv;
        if (sym["symbol"].get_string().get(symbol_sv)) continue;

        double tick_size = 0.0, lot_size = 0.0;

        std::string_view pi, bi;
        if (!sym["priceIncrement"].get_string().get(pi)) {
            fast_parse::parse_double(pi, tick_size);
        }
        if (!sym["baseIncrement"].get_string().get(bi)) {
            fast_parse::parse_double(bi, lot_size);
        }

        if (tick_size > 0 && lot_size > 0) {
            table.set_info(tick_table::KUCOIN, symbol_sv, tick_size, lot_size);
            ++count;
        }
    }

    std::cerr << "[tick_fetcher] KuCoin: loaded " << count << " symbols\n";
    return count > 0;
}

// =============================================================================
// HIGH-LEVEL FETCH API
// =============================================================================

int fetch_venue_ticks(uint8_t venue_id, HttpFetcher fetcher) {
    std::string url;
    bool (*parser)(const std::string&) = nullptr;

    switch (venue_id) {
    case tick_table::BINANCE:
        url = endpoints::BINANCE_EXCHANGE_INFO;
        parser = parse_binance_exchange_info;
        break;
    case tick_table::BYBIT:
        url = endpoints::BYBIT_INSTRUMENTS;
        parser = parse_bybit_instruments;
        break;
    case tick_table::OKX:
        url = endpoints::OKX_INSTRUMENTS;
        parser = parse_okx_instruments;
        break;
    case tick_table::COINBASE:
        url = endpoints::COINBASE_PRODUCTS;
        parser = parse_coinbase_products;
        break;
    case tick_table::KRAKEN:
        url = endpoints::KRAKEN_ASSET_PAIRS;
        parser = parse_kraken_asset_pairs;
        break;
    case tick_table::GATEIO:
        url = endpoints::GATEIO_CURRENCY_PAIRS;
        parser = parse_gateio_currency_pairs;
        break;
    case tick_table::KUCOIN:
        url = endpoints::KUCOIN_SYMBOLS;
        parser = parse_kucoin_symbols;
        break;
    default:
        std::cerr << "[tick_fetcher] Unknown venue_id: " << static_cast<int>(venue_id) << "\n";
        return -1;
    }

    std::string response = fetcher(url);
    if (response.empty()) {
        std::cerr << "[tick_fetcher] Empty response from " << url << "\n";
        return -1;
    }

    if (!parser(response)) {
        std::cerr << "[tick_fetcher] Failed to parse response from " << url << "\n";
        return -1;
    }

    auto& table = tick_table::TickTable::instance();
    table.clear_pending(venue_id);
    return static_cast<int>(table.count_supported());
}

int fetch_all_venues(HttpFetcher fetcher) {
    int total = 0;
    for (uint8_t venue : {tick_table::BINANCE, tick_table::BYBIT, tick_table::OKX,
                          tick_table::COINBASE, tick_table::KRAKEN, tick_table::GATEIO,
                          tick_table::KUCOIN}) {
        int count = fetch_venue_ticks(venue, fetcher);
        if (count > 0) total += count;
    }
    tick_table::TickTable::instance().set_initialized();
    return total;
}

}  // namespace tick_fetcher