// kraken_exchange_info.cpp - Kraken exchange info, fees, and time sync
// Split from kraken_adapter.cpp for modularity

#include "kraken_adapter.h"
#include "kraken_nonce.h"
#include "http/http_client.h"
#include "parsing/fast_format.h"
#include "parsing/json_helpers.h"
#include "http/http_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "registry/symbol_limits_registry.h"
#include "core/config/params.h"

using json = nlohmann::json;

namespace adapter {

// =============================================================================
// Trading Fees
// =============================================================================

void KrakenAdapter::load_trading_fees() {
    // Kraken has a PUBLIC fee API - use it even without API keys
    std::string pub_url = state_.rest_url + "/0/public/AssetPairs?pair=XBTUSD";
    HttpResponse pub_resp;
    if (http_helpers::check_http_result(http_get(pub_url.c_str(), {}, pub_resp), pub_resp)) {
        auto j = json_helpers::try_parse(pub_resp.body);
        if (j && j->contains("result") && !(*j)["result"].empty()) {
            for (auto& [pair, info] : (*j)["result"].items()) {
                if (info.contains("fees") && info["fees"].is_array() && !info["fees"].empty()) {
                    auto& base_tier = info["fees"][0];
                    if (base_tier.is_array() && base_tier.size() >= 2) {
                        state_.taker_fee_bps = base_tier[1].get<double>() * params::tuning::PERCENT_TO_BPS;
                    }
                }
                if (info.contains("fees_maker") && info["fees_maker"].is_array() && !info["fees_maker"].empty()) {
                    auto& base_tier = info["fees_maker"][0];
                    if (base_tier.is_array() && base_tier.size() >= 2) {
                        state_.maker_fee_bps = base_tier[1].get<double>() * params::tuning::PERCENT_TO_BPS;
                    }
                }
                break;
            }
        }
        if (state_.taker_fee_bps > 0.0) {
            log_event("kraken", "fees_public", "taker=%.2f maker=%.2f bps (from public API)",
                      state_.taker_fee_bps, state_.maker_fee_bps);
        } else if (!j) {
            log_warn("kraken", "parse_failed", "failed to parse public fee API response");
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

    sleep_backoff();
    sleep_adaptive();

    uint64_t nonce = kraken_next_nonce();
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
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp,
                                         params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kraken", "fees_failed", "status=%ld", resp.status);
        return;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "fees");
    if (!j) return;

    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "fees_error", "%s", err.c_str());
        if (err.find("Rate limit exceeded") != std::string::npos) {
            backoff_on_429();
        }
        return;
    }
    on_rest_success();
    if (j->contains("result")) {
        auto& result = (*j)["result"];
        if (result.contains("fees")) {
            for (auto& [pair, fee_obj] : result["fees"].items()) {
                if (fee_obj.contains("fee")) {
                    double fee_pct = std::stod(fee_obj["fee"].get<std::string>());
                    state_.taker_fee_bps = fee_pct * params::tuning::PERCENT_TO_BPS;
                    break;
                }
            }
        }
        if (result.contains("fees_maker")) {
            for (auto& [pair, fee_obj] : result["fees_maker"].items()) {
                if (fee_obj.contains("fee")) {
                    double fee_pct = std::stod(fee_obj["fee"].get<std::string>());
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
    sleep_backoff();
    sleep_adaptive();

    // Build pair query string
    std::string pairs;
    for (const auto& sym : symbols) {
        if (!pairs.empty()) pairs += ",";
        pairs += sym_to_venue(sym, VENUE_KRAKEN);
    }

    std::string url = state_.rest_url + "/0/public/AssetPairs";
    if (!pairs.empty()) {
        url += "?pair=" + pairs;
    }

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp,
                                         params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kraken", "exchange_info_failed", "status=%ld", resp.status);
        return;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "AssetPairs");
    if (!j || !j->contains("result")) return;
    on_rest_success();

    size_t meta_count = 0;
    {
        std::lock_guard<std::mutex> lock(state_.meta_mtx);
        for (auto& [pair, info] : (*j)["result"].items()) {
            // Skip alt name entries
            if (info.contains("wsname") && info["wsname"].is_null()) continue;

            CommonState::InstrumentMeta m;

            // Kraken uses "ordermin" for minimum order size
            if (info.contains("ordermin")) {
                m.min_qty = std::stod(info["ordermin"].get<std::string>());
            }

            // Kraken uses pair_decimals for price precision, lot_decimals for qty precision
            int price_dec = params::venues::kraken::DEFAULT_PRICE_DECIMALS;
            int qty_dec = params::venues::kraken::DEFAULT_QTY_DECIMALS;
            if (info.contains("pair_decimals")) {
                price_dec = info["pair_decimals"].get<int>();
            }
            if (info.contains("lot_decimals")) {
                qty_dec = info["lot_decimals"].get<int>();
            }

            // Calculate tick size from decimals
            m.price_tick = 1.0;
            for (int i = 0; i < price_dec; ++i) m.price_tick /= 10.0;

            m.lot_step = 1.0;
            for (int i = 0; i < qty_dec; ++i) m.lot_step /= 10.0;

            // Kraken doesn't have explicit max_qty or min_notional in this endpoint
            m.max_qty = params::risk::DEPTH_UNLIMITED_QTY;  // Large default
            m.min_notional = 0.0;

            std::string wsname;
            if (info.contains("wsname") && info["wsname"].is_string()) {
                wsname = info["wsname"].get<std::string>();
            }
            std::string altname;
            if (info.contains("altname") && info["altname"].is_string()) {
                altname = info["altname"].get<std::string>();
            }

            state_.meta[pair] = m;
            if (!altname.empty()) {
                state_.meta[altname] = m;
            }
            if (!wsname.empty()) {
                state_.meta[wsname] = m;
            }

            // Push to risk controller
            std::string canonical;
            if (!wsname.empty()) {
                canonical = symbol_from_venue(wsname);
            }
            if (canonical.empty() && !altname.empty()) {
                canonical = sym_to_canonical(altname);
            }
            if (!canonical.empty()) {
                symbol_limits_t lim = {
                    .min_qty = m.min_qty, .max_qty = m.max_qty,
                    .step_size = m.lot_step, .min_notional = m.min_notional,
                    .price_precision = price_dec, .qty_precision = qty_dec
                };
                symbol_limits_register(state_.venue_id, canonical.c_str(), &lim);
            }
        }
        meta_count = state_.meta.size();
    }
    state_.meta_sealed.store(true, std::memory_order_release);
    log_event("kraken", "metadata_loaded", "n=%zu", meta_count);
}

// =============================================================================
// Time Synchronization
// =============================================================================

int64_t KrakenAdapter::fetch_server_time_ms() {
    if (!rest_allow()) return 0;

    std::string url = state_.rest_url + "/0/public/Time";
    HttpResponse resp;

    sleep_backoff();
    sleep_adaptive();

    uint64_t t0 = timer::wall_ms();
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp,
                                         params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kraken", "time_sync_failed", "status=%ld", resp.status);
        return 0;
    }
    uint64_t t1 = timer::wall_ms();

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "time");
    if (j && j->contains("result") && (*j)["result"].contains("unixtime")) {
        int64_t server_sec = (*j)["result"]["unixtime"].get<int64_t>();
        // Return server time adjusted for half RTT
        on_rest_success();
        return server_sec * params::timing::MS_PER_SEC + (int64_t)(t1 - t0) / 2;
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
