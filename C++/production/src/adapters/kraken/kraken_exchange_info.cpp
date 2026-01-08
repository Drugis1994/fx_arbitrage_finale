// kraken_exchange_info.cpp - Kraken exchange info, fees, and time sync
// Split from kraken_adapter.cpp for modularity

#include "kraken_adapter.h"
#include "http/http_client.h"
#include "parsing/fast_format.h"
#include "parsing/fast_parser.h"
#include "http/http_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "registry/symbol_limits_registry.h"
#include "core/config/params.h"

namespace adapter {

// =============================================================================
// Trading Fees
// =============================================================================

void KrakenAdapter::load_trading_fees() {
    // Kraken has a PUBLIC fee API - use it even without API keys
    std::string pub_url = state_.rest_url + "/0/public/AssetPairs?pair=XBTUSD";
    HttpResponse pub_resp;
    if (http_helpers::check_http_result(http_get(pub_url.c_str(), {}, pub_resp), pub_resp)) {
        auto& parser = fast_json::get_dom_parser();
        simdjson::padded_string padded(pub_resp.body);
        simdjson::dom::element doc;
        if (parser.parse(padded).get(doc)) {
            log_warn("kraken", "parse_failed", "failed to parse public fee API response");
        } else {
            simdjson::dom::object result;
            if (!doc["result"].get_object().get(result)) {
                for (auto field : result) {
                    simdjson::dom::element info = field.value;
                    auto parse_fee = [&](const char* key) -> double {
                        simdjson::dom::array fees;
                        if (info[key].get_array().get(fees)) return 0.0;
                        for (simdjson::dom::element tier_elem : fees) {
                            simdjson::dom::array tier;
                            if (tier_elem.get_array().get(tier)) continue;
                            size_t idx = 0;
                            for (simdjson::dom::element tier_val : tier) {
                                if (idx == 1) {
                                    double fee_pct = fast_json::get_double(tier_val);
                                    return fee_pct * params::tuning::PERCENT_TO_BPS;
                                }
                                ++idx;
                            }
                            break;
                        }
                        return 0.0;
                    };
                    state_.taker_fee_bps = parse_fee("fees");
                    state_.maker_fee_bps = parse_fee("fees_maker");
                    break;
                }
            }
            if (state_.taker_fee_bps > 0.0) {
                log_event("kraken", "fees_public", "taker=%.2f maker=%.2f bps (from public API)",
                          state_.taker_fee_bps, state_.maker_fee_bps);
            }
        }
    } else {
        log_warn("kraken", "api_failed", "public fee API request failed");
    }

    // If we have API keys, try to get user-specific fees (may be lower due to volume)
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        if (state_.taker_fee_bps == 0.0) {
            log_warn("kraken", "no_fees", "no fee information available");
        }
        return;
    }
    if (!rest_allow()) return;

    uint64_t nonce = timer::wall_ms() * params::timing::US_PER_MS;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
    snprintf(postdata, sizeof(postdata), "nonce=%s", nonce_str.c_str());

    std::string uri = "/0/private/TradeVolume";
    std::string sig = sign_request(uri, nonce_str, postdata);

    if (sig.empty()) {
        log_event("kraken", "fees_failed", "signing error");
        return;
    }

    std::string url = state_.rest_url + uri;
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("API-Key", state_.api_key.c_str());
    hb.add("API-Sign", sig.c_str());
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    auto headers = hb.to_vector();

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp)) {
        log_event("kraken", "fees_failed", "status=%ld", resp.status);
        return;
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return;
    }

    simdjson::dom::array errors;
    if (!doc["error"].get_array().get(errors)) {
        auto it = errors.begin();
        if (it != errors.end()) {
            std::string_view err_sv;
            if (!(*it).get_string().get(err_sv)) {
                log_event("kraken", "fees_error", "%.*s", (int)err_sv.size(), err_sv.data());
            }
            return;
        }
    }

    simdjson::dom::object result;
    if (!doc["result"].get_object().get(result)) {
        simdjson::dom::object fees;
        if (!result["fees"].get_object().get(fees)) {
            for (auto field : fees) {
                simdjson::dom::element fee_obj = field.value;
                simdjson::dom::element fee;
                if (!fee_obj["fee"].get(fee)) {
                    double fee_pct = fast_json::get_double(fee);
                    state_.taker_fee_bps = fee_pct * params::tuning::PERCENT_TO_BPS;
                    break;
                }
            }
        }
        simdjson::dom::object fees_maker;
        if (!result["fees_maker"].get_object().get(fees_maker)) {
            for (auto field : fees_maker) {
                simdjson::dom::element fee_obj = field.value;
                simdjson::dom::element fee;
                if (!fee_obj["fee"].get(fee)) {
                    double fee_pct = fast_json::get_double(fee);
                    state_.maker_fee_bps = fee_pct * params::tuning::PERCENT_TO_BPS;
                    break;
                }
            }
        }
    }
    if (state_.taker_fee_bps > 0.0) {
        log_event("kraken", "fees_loaded", "taker=%.2f maker=%.2f bps (from private API)",
                  state_.taker_fee_bps, state_.maker_fee_bps);
    } else {
        log_warn("kraken", "zero_fees", "private API returned 0 fees");
    }
}

// =============================================================================
// Exchange Info (Asset Pairs)
// =============================================================================

void KrakenAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;

    // Build pair query string
    std::string pairs;
    for (const auto& sym : symbols) {
        if (!pairs.empty()) pairs += ",";
        pairs += symbol_to_venue(sym);
    }

    std::string url = state_.rest_url + "/0/public/AssetPairs";
    if (!pairs.empty()) {
        url += "?pair=" + pairs;
    }

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp)) {
        log_event("kraken", "exchange_info_failed", "status=%ld", resp.status);
        return;
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    simdjson::dom::object result;
    if (doc["result"].get_object().get(result)) return;

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (auto field : result) {
        std::string_view pair_sv = field.key;
        simdjson::dom::element info = field.value;
        simdjson::dom::element wsname;
        if (!info["wsname"].get(wsname) && wsname.is_null()) continue;

        CommonState::InstrumentMeta m;

        simdjson::dom::element field_val;
        if (!info["ordermin"].get(field_val)) {
            m.min_qty = fast_json::get_double(field_val);
        }

        int price_dec = params::venues::kraken::DEFAULT_PRICE_DECIMALS;
        int qty_dec = params::venues::kraken::DEFAULT_QTY_DECIMALS;
        if (!info["pair_decimals"].get(field_val)) {
            price_dec = static_cast<int>(fast_json::get_int64(field_val));
        }
        if (!info["lot_decimals"].get(field_val)) {
            qty_dec = static_cast<int>(fast_json::get_int64(field_val));
        }

        // Calculate tick size from decimals
        m.price_tick = 1.0;
        for (int i = 0; i < price_dec; ++i) m.price_tick /= 10.0;

        m.lot_step = 1.0;
        for (int i = 0; i < qty_dec; ++i) m.lot_step /= 10.0;

        // Kraken doesn't have explicit max_qty or min_notional in this endpoint
        m.max_qty = params::risk::DEPTH_UNLIMITED_QTY;  // Large default
        m.min_notional = 0.0;

        std::string pair(pair_sv);
        state_.meta[pair] = m;

        // Push to risk controller
        std::string canonical = symbol_from_venue(pair);
        if (!canonical.empty()) {
            symbol_limits_t lim = {
                .min_qty = m.min_qty, .max_qty = m.max_qty,
                .step_size = m.lot_step, .min_notional = m.min_notional,
                .price_precision = price_dec, .qty_precision = qty_dec
            };
            symbol_limits_register(state_.venue_id, canonical.c_str(), &lim);
        }
    }
    log_event("kraken", "metadata_loaded", "n=%zu", state_.meta.size());
}

// =============================================================================
// Time Synchronization
// =============================================================================

int64_t KrakenAdapter::fetch_server_time_ms() {
    if (!rest_allow()) return 0;

    std::string url = state_.rest_url + "/0/public/Time";
    HttpResponse resp;

    uint64_t t0 = timer::wall_ms();
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp)) {
        log_event("kraken", "time_sync_failed", "status=%ld", resp.status);
        return 0;
    }
    uint64_t t1 = timer::wall_ms();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return 0;
    }
    simdjson::dom::element result;
    if (!doc["result"].get(result)) {
        simdjson::dom::element unixtime;
        if (!result["unixtime"].get(unixtime)) {
            int64_t server_sec = 0;
            if (unixtime.get_int64().get(server_sec)) {
                std::string_view sv;
                if (!unixtime.get_string().get(sv)) {
                    fast_parse::parse_int64(sv, server_sec);
                }
            }
            if (server_sec > 0) {
                return server_sec * params::timing::MS_PER_SEC + (int64_t)(t1 - t0) / 2;
            }
        }
    }
    return 0;
}

// =============================================================================
// Request Signing
// =============================================================================

std::string KrakenAdapter::sign_request(const std::string& uri, const std::string& nonce,
                                         const std::string& postdata) {
    return auth::kraken_sign(state_.api_secret, uri, nonce, postdata);
}

} // namespace adapter
