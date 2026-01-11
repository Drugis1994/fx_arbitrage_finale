// coinbase_exchange_info.cpp - Coinbase exchange info, fees, and time sync
// Split from coinbase_adapter.cpp for modularity

#include "coinbase_adapter.h"
#include "http/us_http_client.h"
#include "parsing/json_helpers.h"
#include "http/http_helpers.h"
#include "parsing/fast_parser.h"
#include "coinbase_http_utils.h"
#include "coinbase_metrics.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "core/config/params.h"
#include <nlohmann/json.hpp>
#include <unordered_set>
#include <cctype>

using json = nlohmann::json;

namespace adapter {

namespace {
inline std::string sanitize_preview(std::string_view body, size_t max_len) {
    std::string out;
    out.reserve(max_len);
    for (size_t i = 0; i < body.size() && out.size() < max_len; ++i) {
        unsigned char c = static_cast<unsigned char>(body[i]);
        if (c == '\n' || c == '\r' || c == '\t') {
            out.push_back(' ');
        } else if (std::isprint(c)) {
            out.push_back(static_cast<char>(c));
        } else {
            out.push_back('.');
        }
    }
    return out;
}

inline void log_http_failure(const char* event, int ret, const HttpResponse& resp) {
    std::string preview = sanitize_preview(resp.body, params::buffers::HTTP_BODY_PREVIEW_CHARS);
    log_warn("coinbase", event, "ret=%d status=%ld body=%s", ret, resp.status, preview.c_str());
}

inline void log_parse_missing(const char* event, const char* missing, const std::string& body) {
    std::string preview = sanitize_preview(body, params::buffers::HTTP_BODY_PREVIEW_CHARS);
    log_warn("coinbase", event, "missing=%s body=%s", missing, preview.c_str());
}

inline void log_parse_error(const char* event, const char* err, const std::string& body) {
    std::string preview = sanitize_preview(body, params::buffers::HTTP_BODY_PREVIEW_CHARS);
    log_warn("coinbase", event, "%s body=%s", err, preview.c_str());
}
} // namespace

// =============================================================================
// Exchange Info
// =============================================================================

void CoinbaseAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow("products")) return;
    sleep_backoff();

    std::string path = coinbase::kPathProducts;
    thread_local std::vector<std::string> headers;
    headers.clear();
    const bool have_auth = (!state_.api_key.empty() && !state_.api_secret.empty() && ec_key_);
    bool use_auth = have_auth;
    if (use_auth) {
        std::string jwt = create_jwt("GET", path);
        if (jwt.empty()) {
            log_warn("coinbase", "auth_error", "CDP JWT creation failed; falling back to public products");
            use_auth = false;
        } else {
            headers.emplace_back("Authorization: Bearer " + jwt);
        }
    }
    if (!use_auth) {
        log_event("coinbase", "auth_skip", "no CDP credentials; using public products");
    }
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    auto do_request = [&](const std::string& req_url, const std::vector<std::string>& req_headers) -> bool {
        int ret = us_http_get(req_url.c_str(), req_headers, resp, coinbase::http_opts());
        return ret == 0 && resp.status == params::http::STATUS_OK;
    };

    bool ok = do_request(url, headers);
    if (!ok) {
        if (!use_auth &&
            (resp.status == params::http::STATUS_UNAUTHORIZED || resp.status == params::http::STATUS_FORBIDDEN)) {
            std::string public_url = std::string(coinbase::kRestPublicBaseUrl) + coinbase::kPathProductsPublic;
            headers.clear();
            log_warn("coinbase", "auth_error", "products HTTP %ld; trying public endpoint", resp.status);
            ok = do_request(public_url, headers);
        }
    }
    if (!ok) {
        if (resp.status == params::http::STATUS_UNAUTHORIZED || resp.status == params::http::STATUS_FORBIDDEN) {
            log_warn("coinbase", "auth_error", "products HTTP %ld: check API key/secret", resp.status);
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

        auto read_double = [](const json& v, double& out) {
            if (v.is_string()) {
                fast_parse::parse_double(v.get_ref<const std::string&>(), out);
            } else if (v.is_number()) {
                out = v.get<double>();
            }
        };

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
            if (product.contains("base_min_size")) read_double(product["base_min_size"], m.min_qty);
            if (product.contains("base_max_size")) read_double(product["base_max_size"], m.max_qty);
            if (product.contains("base_increment")) read_double(product["base_increment"], m.lot_step);
            if (product.contains("quote_increment")) read_double(product["quote_increment"], m.price_tick);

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
    state_.fees_confirmed.store(false, std::memory_order_relaxed);
    state_.taker_fee_bps = 0.0;
    state_.maker_fee_bps = 0.0;

    if (state_.api_key.empty() || state_.api_secret.empty()) {
        log_warn("coinbase", "no_api_keys", "cannot fetch real fees without API credentials");
        return;
    }
    if (!rest_allow("transaction_summary")) return;

    if (!ec_key_) {
        log_warn("coinbase", "auth_error", "CDP EC key invalid; cannot fetch fees");
        return;
    }
    std::string path = coinbase::kPathTransactionSummary;
    std::string jwt = create_jwt("GET", path);
    if (jwt.empty()) {
        log_warn("coinbase", "fees_jwt_failed", "path=%s", path.c_str());
        return;
    }

    std::string url = state_.rest_url + path;
    log_warn("coinbase", "fees_request", "method=GET path=%s url=%s", path.c_str(), url.c_str());
    log_warn("coinbase", "fees_start", "url=%s key_len=%zu secret_len=%zu ec=%d",
              url.c_str(),
              state_.api_key.size(),
              state_.api_secret.size(),
              ec_key_ ? 1 : 0);
    const auto& headers = coinbase::auth_headers(jwt);

    HttpResponse resp;
    int ret = us_http_get(url.c_str(), headers, resp, coinbase::http_opts());
    log_warn("coinbase", "fees_http_result", "ret=%d status=%ld body_size=%zu",
             ret, resp.status, resp.body.size());
    if (ret != 0 || resp.status != params::http::STATUS_OK) {
        coinbase_metrics::fees_http_fail.fetch_add(1, std::memory_order_relaxed);
        if (resp.status == params::http::STATUS_UNAUTHORIZED || resp.status == params::http::STATUS_FORBIDDEN) {
            std::string preview = sanitize_preview(resp.body, params::buffers::HTTP_BODY_PREVIEW_CHARS);
            log_warn("coinbase", "auth_error", "fees HTTP %ld body=%s", resp.status, preview.c_str());
        } else {
            std::string preview = sanitize_preview(resp.body, params::buffers::HTTP_BODY_PREVIEW_CHARS);
            log_warn("coinbase", "fees_http_error",
                     "reason=http_status ret=%d status=%ld body=%s",
                     ret, resp.status, preview.c_str());
        }
        return;
    }
    coinbase_metrics::fees_http_ok.fetch_add(1, std::memory_order_relaxed);

    std::string tier_id;
    try {
        auto j = json::parse(resp.body);
        if (!j.contains("fee_tier")) {
            coinbase_metrics::fees_parse_fail.fetch_add(1, std::memory_order_relaxed);
            log_parse_missing("fees_parse_missing", "fee_tier", resp.body);
            return;
        }
        auto& tier = j["fee_tier"];
        if (!tier.contains("taker_fee_rate")) {
            coinbase_metrics::fees_parse_fail.fetch_add(1, std::memory_order_relaxed);
            log_parse_missing("fees_parse_missing", "taker_fee_rate", resp.body);
            return;
        }
        {
            double rate = 0.0;
            const auto& v = tier["taker_fee_rate"];
            if (v.is_string()) {
                fast_parse::parse_double(v.get_ref<const std::string&>(), rate);
            } else if (v.is_number()) {
                rate = v.get<double>();
            }
            state_.taker_fee_bps = rate * BPS_SCALE;
        }
        if (tier.contains("maker_fee_rate")) {
            double rate = 0.0;
            const auto& v = tier["maker_fee_rate"];
            if (v.is_string()) {
                fast_parse::parse_double(v.get_ref<const std::string&>(), rate);
            } else if (v.is_number()) {
                rate = v.get<double>();
            }
            state_.maker_fee_bps = rate * BPS_SCALE;
        }
        if (tier.contains("tier_id")) {
            if (tier["tier_id"].is_string()) {
                tier_id = tier["tier_id"].get<std::string>();
            } else if (tier["tier_id"].is_number_integer()) {
                tier_id = std::to_string(tier["tier_id"].get<long long>());
            }
        } else if (tier.contains("fee_tier_id")) {
            if (tier["fee_tier_id"].is_string()) {
                tier_id = tier["fee_tier_id"].get<std::string>();
            } else if (tier["fee_tier_id"].is_number_integer()) {
                tier_id = std::to_string(tier["fee_tier_id"].get<long long>());
            }
        }
        coinbase_metrics::fees_parse_ok.fetch_add(1, std::memory_order_relaxed);
    } catch (const std::exception& e) {
        coinbase_metrics::fees_parse_fail.fetch_add(1, std::memory_order_relaxed);
        log_parse_error("fees_parse_error", e.what(), resp.body);
        return;
    }
    if (state_.taker_fee_bps > 0.0) {
        if (!tier_id.empty()) {
            log_warn("coinbase", "fees_loaded", "taker=%.1f maker=%.1f bps tier=%s (CDP)",
                      state_.taker_fee_bps, state_.maker_fee_bps, tier_id.c_str());
        } else {
            log_warn("coinbase", "fees_loaded", "taker=%.1f maker=%.1f bps (CDP)",
                      state_.taker_fee_bps, state_.maker_fee_bps);
        }
        state_.fees_confirmed.store(true, std::memory_order_relaxed);
    } else {
        log_warn("coinbase", "zero_fees", "CDP API returned 0 fees");
    }
}

// =============================================================================
// Time Synchronization
// =============================================================================

int64_t CoinbaseAdapter::fetch_server_time_ms() {
    if (!rest_allow("time")) return 0;

    std::string url = state_.rest_url + coinbase::kPathTime;

    HttpResponse resp;
    uint64_t t0 = timer::wall_ms();
    int ret = us_http_get(url.c_str(), {}, resp, coinbase::http_opts());
    if (ret != 0 || resp.status != params::http::STATUS_OK) {
        log_http_failure("time_http_error", ret, resp);
        return 0;
    }
    uint64_t t1 = timer::wall_ms();

    try {
        auto j = json::parse(resp.body);
        int64_t server_ms = 0;

        if (j.contains("epochMillis")) {
            const auto& v = j["epochMillis"];
            if (v.is_string()) {
                fast_parse::parse_int64(v.get_ref<const std::string&>(), server_ms);
            } else if (v.is_number_integer()) {
                server_ms = v.get<int64_t>();
            }
        } else if (j.contains("epochSeconds")) {
            const auto& v = j["epochSeconds"];
            int64_t seconds = 0;
            if (v.is_string()) {
                fast_parse::parse_int64(v.get_ref<const std::string&>(), seconds);
            } else if (v.is_number_integer()) {
                seconds = v.get<int64_t>();
            }
            if (seconds > 0) {
                server_ms = seconds * params::timing::MS_PER_SEC;
            }
        } else {
            log_parse_missing("time_parse_missing", "epochMillis|epochSeconds", resp.body);
            return 0;
        }

        if (server_ms > 0) {
            return server_ms + (int64_t)(t1 - t0) / 2;
        }
    } catch (const std::exception& e) {
        log_parse_error("time_parse_error", e.what(), resp.body);
    }
    return 0;
}

} // namespace adapter
