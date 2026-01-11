#pragma once
// time_sync.h - Generic server time synchronization utilities for adapters
// Consolidates duplicate fetch_server_time_ms() logic

#include "venue_registry.h"
#include "http/http_client.h"
#include "http/http_helpers.h"
#include "parsing/fast_parser.h"
#include "utils/timer.h"
#include "core/config/params.h"
#include <string>
#include <functional>

namespace adapter {

// =============================================================================
// Time Sync Configuration per Venue
// =============================================================================
struct TimeSyncConfig {
    const char* endpoint;
    bool needs_rtt_compensation;
    // Parser returns server time in milliseconds, or 0 on failure
    std::function<int64_t(simdjson::dom::element&)> parser;
};

// =============================================================================
// Pre-built Time Parsers for Each Venue
// =============================================================================
namespace time_parsers {

// Binance: {"serverTime": 1234567890123}
inline int64_t binance_parser(simdjson::dom::element& j) {
    int64_t val = 0;
    if (!j["serverTime"].get_int64().get(val)) return val;
    return 0;
}

// OKX: {"code":"0", "data":[{"ts":"1234567890123"}]}
inline int64_t okx_parser(simdjson::dom::element& j) {
    std::string_view code_sv;
    if (j["code"].get_string().get(code_sv) || code_sv != "0") return 0;

    simdjson::dom::array data_arr;
    if (j["data"].get_array().get(data_arr)) return 0;

    for (simdjson::dom::element item : data_arr) {
        std::string_view ts_sv;
        if (!item["ts"].get_string().get(ts_sv)) {
            uint64_t out = 0;
            fast_parse::parse_uint64(ts_sv, out);
            return static_cast<int64_t>(out);
        }
    }
    return 0;
}

// Bybit: {"retCode":0, "result":{"timeSecond":"1234567890"}}
inline int64_t bybit_parser(simdjson::dom::element& j) {
    int64_t ret_code = -1;
    (void)j["retCode"].get_int64().get(ret_code);
    if (ret_code != 0) return 0;

    simdjson::dom::element res;
    if (j["result"].get(res)) return 0;

    std::string_view ts_sv;
    if (!res["timeSecond"].get_string().get(ts_sv)) {
        uint64_t out = 0;
        fast_parse::parse_uint64(ts_sv, out);
        return static_cast<int64_t>(out) * params::timing::MS_PER_SEC;
    }
    return 0;
}

// GateIO: {"server_time": 1234567890}  (seconds)
inline int64_t gateio_parser(simdjson::dom::element& j) {
    int64_t val = 0;
    if (!j["server_time"].get_int64().get(val)) return val * params::timing::MS_PER_SEC;
    return 0;
}

// KuCoin: {"code":"200000", "data": 1234567890123}
inline int64_t kucoin_parser(simdjson::dom::element& j) {
    std::string_view code_sv;
    if (j["code"].get_string().get(code_sv) || code_sv != params::venues::kucoin::SUCCESS_CODE) return 0;

    int64_t val = 0;
    if (!j["data"].get_int64().get(val)) return val;
    return 0;
}

// Kraken: {"error":[], "result":{"unixtime": 1234567890}}  (seconds)
inline int64_t kraken_parser(simdjson::dom::element& j) {
    simdjson::dom::element res;
    if (j["result"].get(res)) return 0;

    int64_t val = 0;
    if (!res["unixtime"].get_int64().get(val)) return val * params::timing::MS_PER_SEC;
    return 0;
}

// Coinbase: {"epochMillis":"1234567890123"} or {"epochSeconds":"1234567890"}
inline int64_t coinbase_parser(simdjson::dom::element& j) {
    std::string_view sv;
    if (!j["epochMillis"].get_string().get(sv)) {
        int64_t out = 0;
        fast_parse::parse_int64(sv, out);
        return out;
    }
    if (!j["epochSeconds"].get_string().get(sv)) {
        int64_t out = 0;
        fast_parse::parse_int64(sv, out);
        return out * params::timing::MS_PER_SEC;
    }
    return 0;
}

} // namespace time_parsers

// =============================================================================
// Time Sync Configurations
// =============================================================================
inline TimeSyncConfig get_time_sync_config(VenueId id) {
    switch (id) {
        case VenueId::Binance:
            return {"/api/v3/time", false, time_parsers::binance_parser};
        case VenueId::OKX:
            return {"/api/v5/public/time", false, time_parsers::okx_parser};
        case VenueId::Bybit:
            return {"/v5/market/time", false, time_parsers::bybit_parser};
        case VenueId::GateIO:
            return {"/api/v4/spot/time", false, time_parsers::gateio_parser};
        case VenueId::KuCoin:
            return {"/api/v1/timestamp", true, time_parsers::kucoin_parser};
        case VenueId::Kraken:
            return {"/0/public/Time", true, time_parsers::kraken_parser};
        case VenueId::Coinbase:
            return {"/api/v3/brokerage/time", true, time_parsers::coinbase_parser};
        default:
            return {"", false, nullptr};
    }
}

// =============================================================================
// Generic Time Fetch Function
// =============================================================================
inline int64_t fetch_server_time_generic(
    const std::string& rest_url,
    VenueId venue_id,
    const HttpOptions* opts = nullptr
) {
    auto cfg = get_time_sync_config(venue_id);
    if (!cfg.parser) return 0;

    std::string url = rest_url + cfg.endpoint;
    HttpResponse resp;

    uint64_t t0 = 0, t1 = 0;
    if (cfg.needs_rtt_compensation) {
        t0 = timer::wall_ms();
    }

    int ret = opts ? http_get(url.c_str(), {}, resp, *opts)
                   : http_get(url.c_str(), {}, resp);

    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK)) {
        return 0;
    }

    if (cfg.needs_rtt_compensation) {
        t1 = timer::wall_ms();
    }

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) return 0;

    int64_t server_ms = cfg.parser(doc);
    if (server_ms > 0 && cfg.needs_rtt_compensation) {
        server_ms += static_cast<int64_t>(t1 - t0) / 2;
    }

    return server_ms;
}

} // namespace adapter
