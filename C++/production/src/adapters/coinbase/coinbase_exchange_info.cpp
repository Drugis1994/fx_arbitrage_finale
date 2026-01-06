// coinbase_exchange_info.cpp - Coinbase exchange info, fees, and time sync
// Split from coinbase_adapter.cpp for modularity

#include "coinbase_adapter.h"
#include "http/http_client.h"
#include "parsing/json_helpers.h"
#include "http/http_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "core/config/params.h"
#include <nlohmann/json.hpp>
#include <unordered_set>

using json = nlohmann::json;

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

    try {
        auto j = json::parse(resp.body);

        // Build set of wanted symbols (converted to Coinbase format)
        std::unordered_set<std::string> wanted;
        for (const auto& sym : symbols) {
            wanted.insert(symbol_to_venue(sym));
        }

        // Parse products array (response shape can vary)
        json products_array;
        if (j.contains("products")) {
            products_array = j["products"];
        } else if (j.is_array()) {
            products_array = j;
        }

        std::lock_guard<std::mutex> lock(state_.meta_mtx);
        size_t found = 0;
        for (const auto& product : products_array) {
            std::string product_id;
            if (product.contains("product_id")) {
                product_id = product["product_id"].get<std::string>();
            } else if (product.contains("id")) {
                product_id = product["id"].get<std::string>();
            }

            if (product_id.empty()) continue;

            // Check if this is a product we want
            if (!wanted.empty() && wanted.find(product_id) == wanted.end()) continue;

            CommonState::InstrumentMeta m;

            // Parse trading constraints
            if (product.contains("base_min_size"))
                m.min_qty = std::stod(product["base_min_size"].get<std::string>());
            if (product.contains("base_max_size"))
                m.max_qty = std::stod(product["base_max_size"].get<std::string>());
            if (product.contains("base_increment"))
                m.lot_step = std::stod(product["base_increment"].get<std::string>());
            if (product.contains("quote_increment"))
                m.price_tick = std::stod(product["quote_increment"].get<std::string>());

            state_.meta[product_id] = m;
            found++;
        }

        log_event("coinbase", "metadata_loaded", "n=%zu wanted=%zu", found, wanted.size());

        // Warn about missing products
        for (const auto& w : wanted) {
            if (state_.meta.find(w) == state_.meta.end()) {
                log_event("coinbase", "product_not_found", "%s", w.c_str());
            }
        }
    } catch (const std::exception& e) {
        log_event("coinbase", "products_parse_error", "%s", e.what());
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

    try {
        auto j = json::parse(resp.body);
        if (j.contains("fee_tier")) {
            auto& tier = j["fee_tier"];
            if (tier.contains("taker_fee_rate")) {
                double rate = std::stod(tier["taker_fee_rate"].get<std::string>());
                state_.taker_fee_bps = rate * BPS_SCALE;
            }
            if (tier.contains("maker_fee_rate")) {
                double rate = std::stod(tier["maker_fee_rate"].get<std::string>());
                state_.maker_fee_bps = rate * BPS_SCALE;
            }
        }
    } catch (const std::exception& e) {
        log_event("coinbase", "fees_parse_error", "%s", e.what());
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

    try {
        auto j = json::parse(resp.body);
        int64_t server_ms = 0;

        if (j.contains("epochMillis")) {
            server_ms = std::stoll(j["epochMillis"].get<std::string>());
        } else if (j.contains("epochSeconds")) {
            server_ms = std::stoll(j["epochSeconds"].get<std::string>()) * params::timing::MS_PER_SEC;
        }

        if (server_ms > 0) {
            return server_ms + (int64_t)(t1 - t0) / 2;
        }
    } catch (...) {}
    return 0;
}

} // namespace adapter
