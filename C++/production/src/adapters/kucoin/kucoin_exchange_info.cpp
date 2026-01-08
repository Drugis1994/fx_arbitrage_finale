// kucoin_exchange_info.cpp - KuCoin exchange info, fees, and time sync
// Split from kucoin_adapter.cpp for modularity

#include "kucoin_adapter.h"
#include "http/http_client.h"
#include "http/http_helpers.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "registry/symbol_limits_registry.h"
#include "core/config/params.h"
#include <unordered_set>
#include <cmath>

namespace adapter {

// =============================================================================
// Trading Fees
// =============================================================================

void KucoinAdapter::load_trading_fees() {
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        log_event("kucoin", "fees_skipped", "no API credentials");
        return;
    }
    if (!rest_allow()) return;

    std::string path = "/api/v1/base-fee";
    std::string url = state_.rest_url + path;
    auto headers = auth_headers("GET", path, "");

    HttpResponse resp;
    int ret = http_get(url.c_str(), headers, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kucoin", "fees_failed", "status=%ld", resp.status);
        return;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("kucoin", "fees_parse_error", "invalid JSON");
        return;
    }

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) ||
        code_sv != params::venues::kucoin::SUCCESS_CODE) {
        log_event("kucoin", "fees_error", "%.*s", (int)code_sv.size(), code_sv.data());
        return;
    }

    simdjson::dom::element data;
    if (doc["data"].get(data)) {
        log_event("kucoin", "fees_error", "missing data");
        return;
    }

    double taker = fast_json::dom_get_double_str(data, "takerFeeRate");
    double maker = fast_json::dom_get_double_str(data, "makerFeeRate");
    state_.taker_fee_bps = taker * BPS_SCALE;
    state_.maker_fee_bps = maker * BPS_SCALE;
    log_event("kucoin", "fees_loaded", "taker=%.2f maker=%.2f bps",
              state_.taker_fee_bps, state_.maker_fee_bps);
}

// =============================================================================
// Exchange Info
// =============================================================================

void KucoinAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;

    std::string url = state_.rest_url + "/api/v2/symbols";
    HttpResponse resp;
    int ret = http_get(url.c_str(), {}, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kucoin", "exchange_info_failed", "status=%ld", resp.status);
        return;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("kucoin", "symbols_parse_error", "invalid JSON");
        return;
    }

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) ||
        code_sv != params::venues::kucoin::SUCCESS_CODE) {
        log_event("kucoin", "symbols_error", "%.*s", (int)code_sv.size(), code_sv.data());
        return;
    }

    simdjson::dom::array data_arr;
    if (doc["data"].get_array().get(data_arr)) return;

    // Build lookup set for wanted symbols
    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) {
        wanted.insert(symbol_to_venue(sym));
    }

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (simdjson::dom::element sym_info : data_arr) {
        std::string_view sym_sv;
        if (sym_info["symbol"].get_string().get(sym_sv)) continue;
        std::string sym(sym_sv);
        if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

        CommonState::InstrumentMeta m;

        // KuCoin provides these fields directly
        m.min_qty = fast_json::dom_get_double_str(sym_info, "baseMinSize");
        m.max_qty = fast_json::dom_get_double_str(sym_info, "baseMaxSize");
        m.lot_step = fast_json::dom_get_double_str(sym_info, "baseIncrement");
        m.price_tick = fast_json::dom_get_double_str(sym_info, "priceIncrement");
        m.min_notional = fast_json::dom_get_double_str(sym_info, "quoteMinSize");

        state_.meta[sym] = m;

        // Push to risk controller
        std::string canonical = symbol_from_venue(sym);
        if (!canonical.empty()) {
            // Calculate precision from tick/step sizes
            int price_prec = params::buffers::DEFAULT_PRICE_PRECISION;
            int qty_prec = params::buffers::DEFAULT_QTY_PRECISION;
            if (m.price_tick > 0.0) {
                price_prec = (int)(-std::log10(m.price_tick) + 0.5);
                if (price_prec < 0) price_prec = 0;
                if (price_prec > params::buffers::MAX_DECIMAL_PLACES) {
                    price_prec = params::buffers::MAX_DECIMAL_PLACES;
                }
            }
            if (m.lot_step > 0.0) {
                qty_prec = (int)(-std::log10(m.lot_step) + 0.5);
                if (qty_prec < 0) qty_prec = 0;
                if (qty_prec > params::buffers::MAX_DECIMAL_PLACES) {
                    qty_prec = params::buffers::MAX_DECIMAL_PLACES;
                }
            }

            symbol_limits_t lim = {
                .min_qty = m.min_qty, .max_qty = m.max_qty,
                .step_size = m.lot_step, .min_notional = m.min_notional,
                .price_precision = price_prec, .qty_precision = qty_prec
            };
            symbol_limits_register(state_.venue_id, canonical.c_str(), &lim);
        }
    }
    log_event("kucoin", "metadata_loaded", "n=%zu", state_.meta.size());
}

// =============================================================================
// Time Synchronization
// =============================================================================

int64_t KucoinAdapter::fetch_server_time_ms() {
    if (!rest_allow()) return 0;

    std::string url = state_.rest_url + "/api/v1/timestamp";
    HttpResponse resp;

    uint64_t t0 = timer::wall_ms();
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp)) {
        return 0;
    }
    uint64_t t1 = timer::wall_ms();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (!parser.parse(padded).get(doc)) {
        std::string_view code_sv;
        if (!doc["code"].get_string().get(code_sv) &&
            code_sv == params::venues::kucoin::SUCCESS_CODE) {
            int64_t server_ms = 0;
            (void)doc["data"].get_int64().get(server_ms);
            if (server_ms > 0) {
                return server_ms + (int64_t)(t1 - t0) / 2;
            }
        }
    }
    return 0;
}

// =============================================================================
// Request Signing
// =============================================================================

std::string KucoinAdapter::sign_request(uint64_t timestamp, const std::string& method,
                                         const std::string& path, const std::string& body) {
    // Fast prehash building
    char prehash_buf[params::buffers::SIGN_BUFFER_SIZE];
    size_t pos = snprintf(prehash_buf, sizeof(prehash_buf), "%llu", (unsigned long long)timestamp);
    size_t method_len = method.size();
    size_t path_len = path.size();
    size_t body_len = body.size();
    if (pos + method_len + path_len + body_len < sizeof(prehash_buf)) {
        memcpy(prehash_buf + pos, method.data(), method_len);
        pos += method_len;
        memcpy(prehash_buf + pos, path.data(), path_len);
        pos += path_len;
        memcpy(prehash_buf + pos, body.data(), body_len);
        pos += body_len;
        return auth::hmac_sha256_base64(state_.api_secret, std::string(prehash_buf, pos));
    }
    // Fallback for very long bodies
    std::string prehash;
    prehash.reserve(32 + method_len + path_len + body_len);
    prehash.append(prehash_buf, pos);
    prehash.append(method);
    prehash.append(path);
    prehash.append(body);
    return auth::hmac_sha256_base64(state_.api_secret, prehash);
}

std::vector<std::string> KucoinAdapter::auth_headers(const std::string& method,
                                                      const std::string& path,
                                                      const std::string& body) {
    uint64_t timestamp = timer::wall_ms();
    std::string sign = sign_request(timestamp, method, path, body);
    std::string passphrase_enc = auth::hmac_sha256_base64(state_.api_secret, state_.api_passphrase);

    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("KC-API-KEY", state_.api_key.c_str());
    hb.add("KC-API-SIGN", sign.c_str());
    hb.add("KC-API-TIMESTAMP", fast_fmt::u64(timestamp));
    hb.add("KC-API-PASSPHRASE", passphrase_enc.c_str());
    hb.add_literal("KC-API-KEY-VERSION: 2");
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

} // namespace adapter
