// coinbase_exchange_info.cpp - Coinbase exchange info, fees, and time sync
// Split from coinbase_adapter.cpp for modularity

#include "coinbase_adapter.h"
#include "http/http_client.h"
#include "http/http_helpers.h"
#include "parsing/fast_parser.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "core/config/params.h"
#include <unordered_set>

namespace adapter {

// Coinbase CDP requires HTTP/1.1 (HTTP/2 causes ALPN negotiation issues)
static const HttpOptions kCoinbaseHttpOpts = {
    .connect_timeout_ms = params::venues::coinbase::CONNECT_TIMEOUT_MS,
    .request_timeout_ms = params::venues::coinbase::REQUEST_TIMEOUT_MS,
    .verify_tls = true,
    .verbose = false,
    .force_http11 = true          // Critical: Coinbase CDP needs HTTP/1.1
};

// =============================================================================
// Exchange Info
// =============================================================================

void CoinbaseAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;
    sleep_backoff();

    std::string path = "/api/v3/brokerage/products";
    std::vector<std::string> headers;
    if (!state_.api_key.empty() && !state_.api_secret.empty() && ec_key_) {
        std::string jwt = create_jwt("GET", path);
        if (jwt.empty()) {
            log_event("coinbase", "auth_error", "CDP JWT creation failed");
            return;
        }
        headers.push_back("Authorization: Bearer " + jwt);
    } else {
        log_event("coinbase", "auth_skip", "no CDP credentials; requesting public products");
    }
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    if (http_get(url.c_str(), headers, resp, kCoinbaseHttpOpts) != 0 || resp.status != params::http::STATUS_OK) {
        if (resp.status == params::http::STATUS_UNAUTHORIZED || resp.status == params::http::STATUS_FORBIDDEN) {
            log_event("coinbase", "auth_error", "products HTTP %ld: check API key/secret", resp.status);
        } else {
            log_event("coinbase", "products_failed", "status=%ld body=%s",
                      resp.status, resp.body.substr(0, params::buffers::HTTP_BODY_PREVIEW_CHARS).c_str());
        }
        return;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("coinbase", "products_parse_error", "invalid json");
        return;
    }

    // Build set of wanted symbols (converted to Coinbase format)
    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) {
        wanted.insert(symbol_to_venue(sym));
    }

    simdjson::dom::array products;
    if (doc["products"].get_array().get(products)) {
        if (doc.get_array().get(products)) {
            log_event("coinbase", "products_parse_error", "missing products array");
            return;
        }
    }

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    size_t found = 0;
    for (simdjson::dom::element product : products) {
        std::string_view product_id_sv;
        if (product["product_id"].get_string().get(product_id_sv)) {
            if (product["id"].get_string().get(product_id_sv)) {
                continue;
            }
        }
        if (product_id_sv.empty()) continue;

        std::string product_id(product_id_sv);
        if (!wanted.empty() && wanted.find(product_id) == wanted.end()) continue;

        CommonState::InstrumentMeta m;

        simdjson::dom::element field;
        if (!product["base_min_size"].get(field)) {
            m.min_qty = fast_json::get_double(field);
        }
        if (!product["base_max_size"].get(field)) {
            m.max_qty = fast_json::get_double(field);
        }
        if (!product["base_increment"].get(field)) {
            m.lot_step = fast_json::get_double(field);
        }
        if (!product["quote_increment"].get(field)) {
            m.price_tick = fast_json::get_double(field);
        }

        state_.meta[product_id] = m;
        found++;
    }

    log_event("coinbase", "metadata_loaded", "n=%zu wanted=%zu", found, wanted.size());

    for (const auto& w : wanted) {
        if (state_.meta.find(w) == state_.meta.end()) {
            log_event("coinbase", "product_not_found", "%s", w.c_str());
        }
    }
}

// =============================================================================
// Trading Fees
// =============================================================================

void CoinbaseAdapter::load_trading_fees() {
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        log_warn("coinbase", "no_api_keys", "cannot fetch real fees without API credentials");
        return;
    }
    if (!rest_allow()) return;

    if (!ec_key_) {
        log_event("coinbase", "auth_error", "CDP EC key invalid; cannot fetch fees");
        return;
    }
    std::string path = "/api/v3/brokerage/transaction_summary";
    std::string jwt = create_jwt("GET", path);
    if (jwt.empty()) {
        log_event("coinbase", "auth_error", "CDP JWT creation failed");
        return;
    }

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (http_get(url.c_str(), headers, resp, kCoinbaseHttpOpts) != 0 || resp.status != params::http::STATUS_OK) {
        if (resp.status == params::http::STATUS_UNAUTHORIZED || resp.status == params::http::STATUS_FORBIDDEN) {
            log_event("coinbase", "auth_error", "fees HTTP %ld: check API key/secret", resp.status);
        } else {
            log_event("coinbase", "fees_failed", "status=%ld body=%s",
                      resp.status, resp.body.substr(0, params::buffers::HTTP_BODY_PREVIEW_CHARS).c_str());
        }
        return;
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("coinbase", "fees_parse_error", "invalid json");
        return;
    }

    simdjson::dom::element tier;
    if (!doc["fee_tier"].get(tier)) {
        simdjson::dom::element field;
        if (!tier["taker_fee_rate"].get(field)) {
            double rate = fast_json::get_double(field);
            state_.taker_fee_bps = rate * BPS_SCALE;
        }
        if (!tier["maker_fee_rate"].get(field)) {
            double rate = fast_json::get_double(field);
            state_.maker_fee_bps = rate * BPS_SCALE;
        }
    }
    if (state_.taker_fee_bps > 0.0) {
        log_event("coinbase", "fees_loaded", "taker=%.1f maker=%.1f bps (CDP)",
                  state_.taker_fee_bps, state_.maker_fee_bps);
    } else {
        log_warn("coinbase", "zero_fees", "CDP API returned 0 fees");
    }
}

// =============================================================================
// Time Synchronization
// =============================================================================

int64_t CoinbaseAdapter::fetch_server_time_ms() {
    if (!rest_allow()) return 0;

    std::string url = state_.rest_url + "/api/v3/brokerage/time";

    HttpResponse resp;
    uint64_t t0 = timer::wall_ms();
    if (http_get(url.c_str(), {}, resp, kCoinbaseHttpOpts) != 0 || resp.status != params::http::STATUS_OK) {
        return 0;
    }
    uint64_t t1 = timer::wall_ms();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return 0;
    }

    int64_t server_ms = 0;
    simdjson::dom::element field;
    if (!doc["epochMillis"].get(field)) {
        if (field.get_int64().get(server_ms)) {
            std::string_view sv;
            if (!field.get_string().get(sv)) {
                fast_parse::parse_int64(sv, server_ms);
            }
        }
    } else if (!doc["epochSeconds"].get(field)) {
        int64_t server_sec = 0;
        if (field.get_int64().get(server_sec)) {
            std::string_view sv;
            if (!field.get_string().get(sv)) {
                fast_parse::parse_int64(sv, server_sec);
            }
        }
        server_ms = server_sec * params::timing::MS_PER_SEC;
    }

    if (server_ms > 0) {
        return server_ms + (int64_t)(t1 - t0) / 2;
    }
    return 0;
}

} // namespace adapter
