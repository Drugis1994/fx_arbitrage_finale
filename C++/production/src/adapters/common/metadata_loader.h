#pragma once
// =============================================================================
// MetadataLoader - Consolidated exchange info loading
// =============================================================================
//
// DRY CONSOLIDATION: Replaces ~350 lines of duplicated load_exchange_info()
// logic across 7 adapters with a single template-based implementation.
//
// Each adapter provides a MetadataTraits specialization with:
//   - url_path: REST endpoint path
//   - parse_instruments: Extract InstrumentMeta from JSON response
//
// Usage:
//   // In adapter .cpp file:
//   void MyAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
//       metadata::load_exchange_info(*this, symbols);
//   }
//

#include "adapter_state.h"
#include "http/http_client.h"
#include "http/http_helpers.h"
#include "parsing/fast_parser.h"
#include "parsing/simdjson_helpers.h"
#include "utils/logger.h"
#include "core/config/params.h"
#include <nlohmann/json.hpp>
#include <unordered_set>
#include <vector>
#include <string>
#include <mutex>

namespace adapter {
namespace metadata {

// =============================================================================
// Common parsing patterns used across exchanges
// =============================================================================

// Parse double from string field (common pattern: many exchanges send numbers as strings)
// Note: always_inline removed - init-time only
inline double parse_double_field(simdjson::dom::element& item, const char* key) {
    return fast_json::dom_get_double_str(item, key);
}

// Parse double from nlohmann::json string field
// Note: always_inline removed - init-time only, uses std::stod()
inline double parse_double_field(const nlohmann::json& item, const char* key) {
    if (item.contains(key)) {
        return std::stod(item[key].get<std::string>());
    }
    return 0.0;
}

// =============================================================================
// Generic load_exchange_info template
// =============================================================================
// Adapter must implement:
//   - rest_allow()
//   - sleep_backoff()
//   - decay_backoff()
//   - backoff_on_429()
//   - state_.rest_url
//   - state_.meta_mtx
//   - state_.meta
//   - symbol_to_venue()
//
// Traits must define:
//   - static constexpr const char* url_path
//   - static bool parse_response(simdjson::dom::element& doc,
//                                 const std::unordered_set<std::string>& wanted,
//                                 std::unordered_map<std::string, CommonState::InstrumentMeta>& out)
//

template<typename Adapter, typename Traits>
inline void load_exchange_info_impl(
    Adapter& adapter,
    const std::vector<std::string>& symbols,
    const char* venue_name
) {
    if (!adapter.rest_allow()) return;
    adapter.sleep_backoff();

    std::string url = adapter.get_state().rest_url + Traits::url_path;
    HttpResponse resp;

    int ret = http_get(url.c_str(), {}, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [&adapter]{ adapter.backoff_on_429(); })) {
        log_event(venue_name, "exchange_info_failed", "status=%ld", resp.status);
        return;
    }
    adapter.decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event(venue_name, "metadata_parse_error", "invalid JSON");
        return;
    }

    // Build set of wanted symbols (converted to venue format)
    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) {
        wanted.insert(adapter.symbol_to_venue(sym));
    }

    // Parse using venue-specific traits
    std::unordered_map<std::string, CommonState::InstrumentMeta> parsed;
    if (!Traits::parse_response(doc, wanted, parsed)) {
        log_event(venue_name, "metadata_parse_error", "failed to parse instruments");
        return;
    }

    // Store in adapter state
    {
        std::lock_guard<std::mutex> lock(adapter.get_state().meta_mtx);
        for (auto& [sym, meta] : parsed) {
            adapter.get_state().meta[sym] = meta;
        }
    }

    log_event(venue_name, "metadata_loaded", "n=%zu", parsed.size());
}

// Version with post-processing callback (for prebuilt order initialization etc.)
template<typename Adapter, typename Traits, typename PostProcess>
inline void load_exchange_info_impl(
    Adapter& adapter,
    const std::vector<std::string>& symbols,
    const char* venue_name,
    PostProcess&& post_process
) {
    if (!adapter.rest_allow()) return;
    adapter.sleep_backoff();

    std::string url = adapter.get_state().rest_url + Traits::url_path;
    HttpResponse resp;

    int ret = http_get(url.c_str(), {}, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [&adapter]{ adapter.backoff_on_429(); })) {
        log_event(venue_name, "exchange_info_failed", "status=%ld", resp.status);
        return;
    }
    adapter.decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event(venue_name, "metadata_parse_error", "invalid JSON");
        return;
    }

    // Build set of wanted symbols (converted to venue format)
    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) {
        wanted.insert(adapter.symbol_to_venue(sym));
    }

    // Parse using venue-specific traits
    std::unordered_map<std::string, CommonState::InstrumentMeta> parsed;
    if (!Traits::parse_response(doc, wanted, parsed)) {
        log_event(venue_name, "metadata_parse_error", "failed to parse instruments");
        return;
    }

    // Store in adapter state and call post-process for each symbol
    {
        std::lock_guard<std::mutex> lock(adapter.get_state().meta_mtx);
        for (auto& [sym, meta] : parsed) {
            adapter.get_state().meta[sym] = meta;
            post_process(sym, meta);
        }
    }

    log_event(venue_name, "metadata_loaded", "n=%zu", parsed.size());
}

// =============================================================================
// Venue-specific parsing traits
// =============================================================================

// Bybit: {"retCode":0, "result":{"list":[{symbol, lotSizeFilter, priceFilter}]}}
struct BybitMetadataTraits {
    static constexpr const char* url_path = "/v5/market/instruments-info?category=spot";

    static bool parse_response(
        simdjson::dom::element& doc,
        const std::unordered_set<std::string>& wanted,
        std::unordered_map<std::string, CommonState::InstrumentMeta>& out
    ) {
        if (!sj::is_success_bybit(doc)) return false;

        simdjson::dom::element result;
        if (doc["result"].get(result)) return false;

        simdjson::dom::array list;
        if (result["list"].get_array().get(list)) return false;

        for (simdjson::dom::element item : list) {
            std::string_view sym_sv;
            if (item["symbol"].get_string().get(sym_sv)) continue;
            std::string sym(sym_sv);

            if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

            CommonState::InstrumentMeta m;

            simdjson::dom::element lot_filter;
            if (!item["lotSizeFilter"].get(lot_filter)) {
                m.min_qty = fast_json::dom_get_double_str(lot_filter, "minOrderQty");
                m.max_qty = fast_json::dom_get_double_str(lot_filter, "maxOrderQty");
                m.lot_step = fast_json::dom_get_double_str(lot_filter, "basePrecision");
            }

            simdjson::dom::element price_filter;
            if (!item["priceFilter"].get(price_filter)) {
                m.price_tick = fast_json::dom_get_double_str(price_filter, "tickSize");
            }

            out[sym] = m;
        }
        return true;
    }
};

// OKX: {"code":"0", "data":[{instId, minSz, maxLmtSz, lotSz, tickSz}]}
struct OkxMetadataTraits {
    static constexpr const char* url_path = "/api/v5/public/instruments?instType=SPOT";

    static bool parse_response(
        simdjson::dom::element& doc,
        const std::unordered_set<std::string>& wanted,
        std::unordered_map<std::string, CommonState::InstrumentMeta>& out
    ) {
        if (!sj::is_success_okx(doc)) return false;

        simdjson::dom::array data_arr;
        if (doc["data"].get_array().get(data_arr)) return false;

        for (simdjson::dom::element item : data_arr) {
            std::string_view sym_sv;
            if (item["instId"].get_string().get(sym_sv)) continue;
            std::string sym(sym_sv);

            if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

            CommonState::InstrumentMeta m;
            m.min_qty = fast_json::dom_get_double_str(item, "minSz");
            m.max_qty = fast_json::dom_get_double_str(item, "maxLmtSz");
            m.lot_step = fast_json::dom_get_double_str(item, "lotSz");
            m.price_tick = fast_json::dom_get_double_str(item, "tickSz");

            out[sym] = m;
        }
        return true;
    }
};

// GateIO: Array of {id, min_quote_amount, min_base_amount, amount_precision}
struct GateioMetadataTraits {
    static constexpr const char* url_path = "/api/v4/spot/currency_pairs";

    static bool parse_response(
        simdjson::dom::element& doc,
        const std::unordered_set<std::string>& /*wanted*/,  // Gate.io loads all
        std::unordered_map<std::string, CommonState::InstrumentMeta>& out
    ) {
        simdjson::dom::array arr;
        if (doc.get_array().get(arr)) return false;

        for (simdjson::dom::element item : arr) {
            std::string_view id_sv;
            if (item["id"].get_string().get(id_sv)) continue;

            CommonState::InstrumentMeta m;
            m.min_notional = fast_json::dom_get_double_str(item, "min_quote_amount");
            m.min_qty = fast_json::dom_get_double_str(item, "min_base_amount");

            int64_t precision = params::venues::gateio::DEFAULT_QTY_DECIMALS;
            (void)item["amount_precision"].get_int64().get(precision);
            m.lot_step = std::pow(10.0, -static_cast<double>(precision));

            out[std::string(id_sv)] = m;
        }
        return true;
    }
};

// KuCoin: {"code":"200000", "data":[{symbol, baseMinSize, baseMaxSize, baseIncrement, priceIncrement, quoteMinSize}]}
struct KucoinMetadataTraits {
    static constexpr const char* url_path = "/api/v2/symbols";

    static bool parse_response(
        simdjson::dom::element& doc,
        const std::unordered_set<std::string>& wanted,
        std::unordered_map<std::string, CommonState::InstrumentMeta>& out
    ) {
        std::string_view code_sv;
        if (doc["code"].get_string().get(code_sv) || code_sv != params::venues::kucoin::SUCCESS_CODE) return false;

        simdjson::dom::array data_arr;
        if (doc["data"].get_array().get(data_arr)) return false;

        for (simdjson::dom::element item : data_arr) {
            std::string_view sym_sv;
            if (item["symbol"].get_string().get(sym_sv)) continue;
            std::string sym(sym_sv);

            if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

            CommonState::InstrumentMeta m;
            m.min_qty = fast_json::dom_get_double_str(item, "baseMinSize");
            m.max_qty = fast_json::dom_get_double_str(item, "baseMaxSize");
            m.lot_step = fast_json::dom_get_double_str(item, "baseIncrement");
            m.price_tick = fast_json::dom_get_double_str(item, "priceIncrement");
            m.min_notional = fast_json::dom_get_double_str(item, "quoteMinSize");

            out[sym] = m;
        }
        return true;
    }
};

// Binance: {"symbols":[{symbol, filters:[{filterType, ...}]}]}
struct BinanceMetadataTraits {
    static constexpr const char* url_path = "/api/v3/exchangeInfo";

    static bool parse_response(
        simdjson::dom::element& doc,
        const std::unordered_set<std::string>& wanted,
        std::unordered_map<std::string, CommonState::InstrumentMeta>& out
    ) {
        simdjson::dom::array symbols_arr;
        if (doc["symbols"].get_array().get(symbols_arr)) return false;

        for (simdjson::dom::element sym_info : symbols_arr) {
            std::string_view sym_sv;
            if (sym_info["symbol"].get_string().get(sym_sv)) continue;
            std::string sym(sym_sv);

            if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

            CommonState::InstrumentMeta m;

            simdjson::dom::array filters;
            if (!sym_info["filters"].get_array().get(filters)) {
                for (simdjson::dom::element f : filters) {
                    std::string_view ft_sv;
                    if (f["filterType"].get_string().get(ft_sv)) continue;

                    if (ft_sv == "LOT_SIZE") {
                        m.min_qty = fast_json::dom_get_double_str(f, "minQty");
                        m.max_qty = fast_json::dom_get_double_str(f, "maxQty");
                        m.lot_step = fast_json::dom_get_double_str(f, "stepSize");
                    } else if (ft_sv == "PRICE_FILTER") {
                        m.price_tick = fast_json::dom_get_double_str(f, "tickSize");
                    } else if (ft_sv == "NOTIONAL" || ft_sv == "MIN_NOTIONAL") {
                        m.min_notional = fast_json::dom_get_double_str(f, "minNotional");
                    }
                }
            }

            out[sym] = m;
        }
        return true;
    }
};

// Kraken: {"error":[], "result":{"PAIRNAME":{ordermin, pair_decimals, lot_decimals, wsname}}}
// Note: Kraken uses object keys as pair names (not array), so parsing is different
struct KrakenMetadataTraits {
    static constexpr const char* url_path = "/0/public/AssetPairs";

    static bool parse_response(
        simdjson::dom::element& doc,
        const std::unordered_set<std::string>& /*wanted*/,  // Kraken filters via URL params
        std::unordered_map<std::string, CommonState::InstrumentMeta>& out
    ) {
        // Check for errors
        simdjson::dom::array err_arr;
        if (!doc["error"].get_array().get(err_arr) && err_arr.size() > 0) {
            return false;
        }

        simdjson::dom::object result;
        if (doc["result"].get_object().get(result)) return false;

        for (auto [pair_sv, info] : result) {
            std::string pair(pair_sv);

            // Skip alt name entries (have null wsname)
            simdjson::dom::element wsname_el;
            if (!info["wsname"].get(wsname_el) && wsname_el.is_null()) continue;

            CommonState::InstrumentMeta m;

            // Kraken uses "ordermin" for minimum order size
            m.min_qty = fast_json::dom_get_double_str(info, "ordermin");

            // Calculate tick/lot step from decimals
            int64_t price_dec = params::venues::kraken::DEFAULT_PRICE_DECIMALS;
            int64_t qty_dec = params::venues::kraken::DEFAULT_QTY_DECIMALS;
            (void)info["pair_decimals"].get_int64().get(price_dec);
            (void)info["lot_decimals"].get_int64().get(qty_dec);

            m.price_tick = 1.0;
            for (int i = 0; i < price_dec; ++i) m.price_tick /= 10.0;

            m.lot_step = 1.0;
            for (int i = 0; i < qty_dec; ++i) m.lot_step /= 10.0;

            // Kraken doesn't have explicit max_qty or min_notional
            m.max_qty = params::risk::DEPTH_UNLIMITED_QTY;
            m.min_notional = 0.0;

            out[pair] = m;
        }
        return true;
    }
};

// Coinbase: {"products":[{product_id, base_min_size, base_max_size, base_increment, quote_increment}]}
struct CoinbaseMetadataTraits {
    static constexpr const char* url_path = "/api/v3/brokerage/products";

    static bool parse_response(
        simdjson::dom::element& doc,
        const std::unordered_set<std::string>& wanted,
        std::unordered_map<std::string, CommonState::InstrumentMeta>& out
    ) {
        // Response may have "products" key or be direct array
        simdjson::dom::array products_arr;
        auto products_result = doc["products"];
        if (products_result.error()) {
            if (doc.get_array().get(products_arr)) return false;
        } else {
            if (products_result.get_array().get(products_arr)) return false;
        }

        for (simdjson::dom::element product : products_arr) {
            std::string_view product_id_sv;

            // Try "product_id" first, then "id"
            auto pid = product["product_id"].get_string();
            if (pid.error()) {
                pid = product["id"].get_string();
            }
            if (pid.error()) continue;
            product_id_sv = pid.value_unsafe();

            std::string product_id(product_id_sv);
            if (!wanted.empty() && wanted.find(product_id) == wanted.end()) continue;

            CommonState::InstrumentMeta m;
            m.min_qty = fast_json::dom_get_double_str(product, "base_min_size");
            m.max_qty = fast_json::dom_get_double_str(product, "base_max_size");
            m.lot_step = fast_json::dom_get_double_str(product, "base_increment");
            m.price_tick = fast_json::dom_get_double_str(product, "quote_increment");

            out[product_id] = m;
        }
        return true;
    }
};

}  // namespace metadata
}  // namespace adapter
