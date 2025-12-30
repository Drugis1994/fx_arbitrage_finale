#pragma once
// fee_loader.h - Generic fee loading utilities for adapters
// Consolidates duplicate load_trading_fees() logic

#include "venue_registry.h"
#include "http_client.h"
#include "http_helpers.h"
#include "fast_parser.h"
#include "utils/logger.h"
#include <string>
#include <functional>

namespace adapter {

// =============================================================================
// Fee Loading Result
// =============================================================================
struct FeeLoadResult {
    bool success{false};
    double maker_fee_bps{0.0};
    double taker_fee_bps{0.0};
    std::string error_msg;
};

// =============================================================================
// Generic Fee Parser Interface
// Each venue implements this to parse their specific JSON response
// =============================================================================
using FeeParser = std::function<FeeLoadResult(simdjson::dom::element& response)>;

// =============================================================================
// Pre-built Fee Parsers for Common Patterns
// =============================================================================
namespace fee_parsers {

// Helper to get double from string field
inline double get_double_str(simdjson::dom::element& e, const char* key) {
    std::string_view sv;
    if (!e[key].get_string().get(sv)) {
        double out = 0.0;
        fast_parse::parse_double(sv, out);
        return out;
    }
    return 0.0;
}

// Bybit: {"retCode":0, "result":{"list":[{"makerFeeRate":"0.001","takerFeeRate":"0.001"}]}}
inline FeeLoadResult bybit_parser(simdjson::dom::element& j) {
    FeeLoadResult result;
    int64_t ret_code = -1;
    (void)j["retCode"].get_int64().get(ret_code);
    if (ret_code != 0) {
        result.error_msg = "retCode != 0";
        return result;
    }

    simdjson::dom::element res;
    if (j["result"].get(res)) {
        result.error_msg = "missing result";
        return result;
    }

    simdjson::dom::array list;
    if (res["list"].get_array().get(list)) {
        result.error_msg = "missing list";
        return result;
    }

    for (simdjson::dom::element item : list) {
        double maker = get_double_str(item, "makerFeeRate");
        double taker = get_double_str(item, "takerFeeRate");
        if (maker > 0 || taker > 0) {
            result.maker_fee_bps = maker * 10000.0;
            result.taker_fee_bps = taker * 10000.0;
            result.success = true;
            return result;
        }
    }
    result.error_msg = "missing fee rates";
    return result;
}

// OKX: {"code":"0", "data":[{"maker":"-0.0008","taker":"-0.001"}]}
// IMPORTANT: OKX uses INVERTED sign convention!
//   - Negative value = commission (you PAY)
//   - Positive value = rebate (you GET PAID)
// We negate to convert to standard convention (positive = fee you pay)
inline FeeLoadResult okx_parser(simdjson::dom::element& j) {
    FeeLoadResult result;
    std::string_view code_sv;
    if (j["code"].get_string().get(code_sv) || code_sv != "0") {
        result.error_msg = "code != 0";
        return result;
    }

    simdjson::dom::array data_arr;
    if (j["data"].get_array().get(data_arr)) {
        result.error_msg = "missing data";
        return result;
    }

    for (simdjson::dom::element item : data_arr) {
        double maker = get_double_str(item, "maker");
        double taker = get_double_str(item, "taker");

        // Debug: log raw OKX API values
        fprintf(stderr, "[OKX fee_loader] raw API: maker=%f taker=%f\n", maker, taker);

        // OKX inverted convention: negate to get standard (positive = fee you pay)
        result.maker_fee_bps = -maker * 10000.0;
        result.taker_fee_bps = -taker * 10000.0;

        fprintf(stderr, "[OKX fee_loader] converted: maker=%.2f bps, taker=%.2f bps\n",
                result.maker_fee_bps, result.taker_fee_bps);

        result.success = true;
        return result;
    }
    result.error_msg = "empty data array";
    return result;
}

// Binance: {"makerCommission":10, "takerCommission":10} (already in bps * 100)
inline FeeLoadResult binance_parser(simdjson::dom::element& j) {
    FeeLoadResult result;
    int64_t maker = 10, taker = 10;
    (void)j["makerCommission"].get_int64().get(maker);
    (void)j["takerCommission"].get_int64().get(taker);
    result.maker_fee_bps = maker / 100.0;
    result.taker_fee_bps = taker / 100.0;
    result.success = true;
    return result;
}

// GateIO: {"maker_fee":"0.001", "taker_fee":"0.001"}
inline FeeLoadResult gateio_parser(simdjson::dom::element& j) {
    FeeLoadResult result;
    double maker = get_double_str(j, "maker_fee");
    double taker = get_double_str(j, "taker_fee");
    if (maker > 0 || taker > 0) {
        result.maker_fee_bps = maker * 10000.0;
        result.taker_fee_bps = taker * 10000.0;
        result.success = true;
    } else {
        result.error_msg = "missing fee fields";
    }
    return result;
}

// KuCoin: {"code":"200000", "data":{"makerFeeRate":"0.001","takerFeeRate":"0.001"}}
inline FeeLoadResult kucoin_parser(simdjson::dom::element& j) {
    FeeLoadResult result;
    std::string_view code_sv;
    if (j["code"].get_string().get(code_sv) || code_sv != "200000") {
        result.error_msg = "code != 200000";
        return result;
    }

    simdjson::dom::element data;
    if (j["data"].get(data)) {
        result.error_msg = "missing data";
        return result;
    }

    double maker = get_double_str(data, "makerFeeRate");
    double taker = get_double_str(data, "takerFeeRate");
    result.maker_fee_bps = maker * 10000.0;
    result.taker_fee_bps = taker * 10000.0;
    result.success = true;
    return result;
}

// Kraken: {"error":[], "result":{"fees":{"XXBTZUSD":{"fee":"0.26"}}}}
inline FeeLoadResult kraken_parser(simdjson::dom::element& j) {
    FeeLoadResult result;

    simdjson::dom::array error_arr;
    if (!j["error"].get_array().get(error_arr) && error_arr.size() > 0) {
        result.error_msg = "API error";
        return result;
    }

    simdjson::dom::element res;
    if (j["result"].get(res)) {
        result.error_msg = "missing result";
        return result;
    }

    simdjson::dom::object fees;
    if (res["fees"].get_object().get(fees)) {
        result.error_msg = "missing fees";
        return result;
    }

    // Kraken returns volume-based fees, use first available
    for (auto [key, val] : fees) {
        simdjson::dom::element info = val;
        double fee = get_double_str(info, "fee");
        if (fee > 0) {
            result.maker_fee_bps = fee;
            result.taker_fee_bps = fee;
            result.success = true;
            return result;
        }
    }
    result.error_msg = "no fees in response";
    return result;
}

// Get parser by venue ID
inline FeeParser get_parser(int venue_id) {
    switch (venue_id) {
        case 1: return binance_parser;
        case 3: return kraken_parser;
        case 4: return bybit_parser;
        case 5: return okx_parser;
        case 6: return gateio_parser;
        case 7: return kucoin_parser;
        default: return nullptr;
    }
}

} // namespace fee_parsers

// =============================================================================
// Generic Fee Loader
// Handles the common pattern: check keys, rate limit, request, parse
// =============================================================================
template<typename Adapter>
FeeLoadResult load_fees_generic(
    Adapter& /*adapter*/,
    int venue_id,
    const std::string& url,
    const std::vector<std::string>& headers,
    FeeParser parser
) {
    const auto& cfg = get_venue_config(venue_id);
    FeeLoadResult result;
    result.maker_fee_bps = cfg.default_maker_fee_bps;
    result.taker_fee_bps = cfg.default_taker_fee_bps;

    HttpResponse resp;
    int ret = http_get(url.c_str(), headers, resp);

    if (!http_helpers::check_http_result(ret, resp, 200)) {
        result.error_msg = "HTTP " + std::to_string(resp.status);
        log_event(cfg.name, "fees_error", "HTTP %ld: %s",
                  resp.status, resp.body.substr(0, 200).c_str());
        return result;
    }

    // Parse with simdjson DOM
    auto& dom_parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (dom_parser.parse(padded).get(doc)) {
        log_event(cfg.name, "fees_parse_error", "JSON parse failed");
        result.error_msg = "JSON parse failed";
        return result;
    }

    if (parser) {
        result = parser(doc);
        if (!result.success) {
            log_event(cfg.name, "fees_parse_error", "%s", result.error_msg.c_str());
            result.maker_fee_bps = cfg.default_maker_fee_bps;
            result.taker_fee_bps = cfg.default_taker_fee_bps;
        } else {
            log_event(cfg.name, "fees_loaded", "maker=%.2f bps, taker=%.2f bps",
                      result.maker_fee_bps, result.taker_fee_bps);
        }
    }

    return result;
}

} // namespace adapter
