// kraken_rest_orders.cpp - Kraken REST order execution
// Split from kraken_adapter.cpp for modularity

#include "kraken_adapter.h"
#include "http/http_client.h"
#include "parsing/fast_format.h"
#include "parsing/json_helpers.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "core/config/params.h"

using json = nlohmann::json;

namespace adapter {

// =============================================================================
// Balance Operations
// =============================================================================

int KrakenAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!out || !n || state_.api_key.empty() || state_.api_secret.empty())
        return rest_helpers::clear_count_and_fail(n);
    if (!rest_allow())
        return rest_helpers::clear_count_and_fail(n);

    uint64_t nonce = timer::wall_ms() * params::timing::US_PER_MS;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER];
    snprintf(postdata, sizeof(postdata), "nonce=%s", nonce_str.c_str());

    std::string uri = "/0/private/Balance";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty())
        return rest_helpers::clear_count_and_fail(n);

    std::string url = state_.rest_url + uri;
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("API-Key", state_.api_key.c_str());
    hb.add("API-Sign", sig.c_str());
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    auto headers = hb.to_vector();

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "balances");
    if (!j)
        return rest_helpers::clear_count_and_fail(n);

    if (j->contains("error") && !(*j)["error"].empty()) {
        log_event("kraken", "balances_error", "%s", (*j)["error"][0].get<std::string>().c_str());
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!j->contains("result")) {
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    for (auto& [asset, val] : (*j)["result"].items()) {
        if (count >= max) break;
        double total = 0.0;
        if (val.is_string()) {
            total = std::stod(val.get<std::string>());
        } else if (val.is_number()) {
            total = val.get<double>();
        }
        if (!(total > 0.0))
            continue;

        std::string canon = ccy_normalize(asset);
        if (canon.empty())
            canon = asset;

        out[count].venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out[count].currency, canon);
        out[count].free = total;
        out[count].locked = 0.0;
        out[count].total = total;
        out[count].ts_local = tsc_cycles();
        count++;
    }

    *n = count;
    return 0;
}

int KrakenAdapter::get_balance_impl(const char* /*ccy*/, double* free, double* locked) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (free) *free = 0.0;
    if (locked) *locked = 0.0;
    return -1;
}

// =============================================================================
// Market Order
// =============================================================================

int KrakenAdapter::place_market_impl(const char* symbol, const char* side,
                                      double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    rest_helpers::clear_output(out);

    if (state_.api_key.empty() || state_.api_secret.empty()) {
        emit_error("market rejected: no API credentials");
        return -1;
    }
    if (!rest_allow()) {
        emit_error("market rejected: rate limit");
        return -1;
    }

    std::string kr_pair = symbol_to_venue(symbol);
    const char* type_str = (strcmp(side, "buy") == 0) ? "buy" : "sell";

    // Build POST data for Kraken AddOrder (market)
    uint64_t nonce = timer::wall_ms() * params::timing::US_PER_MS;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&pair=%s&type=%s&ordertype=market&volume=%.*f",
        nonce_str.c_str(), kr_pair.c_str(), type_str,
        params::buffers::DEFAULT_QTY_PRECISION, size);

    std::string uri = "/0/private/AddOrder";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty()) {
        emit_error("market rejected: signing failed");
        return -1;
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
        log_event("kraken", "market_failed", "status=%ld", resp.status);
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "market");
    if (!j) return -1;

    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "market_error", "%s", err.c_str());
        return -1;
    }
    if (j->contains("result")) {
        auto& result = (*j)["result"];
        if (result.contains("txid") && !result["txid"].empty()) {
            out->venue_id = state_.venue_id;
            rest_helpers::safe_strcpy(out->order_id, result["txid"][0].get<std::string>());
            rest_helpers::safe_strcpy(out->symbol, kr_pair);
            rest_helpers::safe_strcpy(out->side, side);
            out->size = size;
            out->ts_local = tsc_cycles();
            log_event("kraken", "market_placed", "txid=%s", out->order_id);
            return 0;
        }
    }
    return -1;
}

// =============================================================================
// Limit Order
// =============================================================================

int KrakenAdapter::place_limit_impl(const char* symbol, const char* side,
                                     double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    rest_helpers::clear_output(out);

    if (state_.api_key.empty() || state_.api_secret.empty()) {
        emit_error("limit rejected: no API credentials");
        return -1;
    }
    if (!rest_allow()) {
        emit_error("limit rejected: rate limit");
        return -1;
    }

    std::string kr_pair = symbol_to_venue(symbol);
    const char* type_str = (strcmp(side, "buy") == 0) ? "buy" : "sell";

    // Build POST data for Kraken AddOrder (limit GTC)
    uint64_t nonce = timer::wall_ms() * params::timing::US_PER_MS;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&pair=%s&type=%s&ordertype=limit&price=%.*f&volume=%.*f",
        nonce_str.c_str(), kr_pair.c_str(), type_str,
        params::buffers::DEFAULT_PRICE_PRECISION, price,
        params::buffers::DEFAULT_QTY_PRECISION, size);

    std::string uri = "/0/private/AddOrder";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty()) {
        emit_error("limit rejected: signing failed");
        return -1;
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
        log_event("kraken", "limit_failed", "status=%ld", resp.status);
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "limit");
    if (!j) return -1;

    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "limit_error", "%s", err.c_str());
        return -1;
    }
    if (j->contains("result")) {
        auto& result = (*j)["result"];
        if (result.contains("txid") && !result["txid"].empty()) {
            out->venue_id = state_.venue_id;
            rest_helpers::safe_strcpy(out->order_id, result["txid"][0].get<std::string>());
            rest_helpers::safe_strcpy(out->symbol, kr_pair);
            rest_helpers::safe_strcpy(out->side, side);
            rest_helpers::safe_strcpy(out->type, "limit");
            rest_helpers::safe_strcpy(out->status, "new");
            out->price = price;
            out->size = size;
            out->filled = 0;
            out->ts_local = tsc_cycles();
            log_event("kraken", "limit_placed", "txid=%s price=%.8f size=%.8f",
                      out->order_id, price, size);
            return 0;
        }
    }
    return -1;
}

// =============================================================================
// IOC Order
// =============================================================================

int KrakenAdapter::place_ioc_impl(const char* symbol, const char* side,
                                   double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    rest_helpers::clear_output(out);

    if (state_.api_key.empty() || state_.api_secret.empty()) {
        emit_error("ioc rejected: no API credentials");
        return -1;
    }
    if (!rest_allow()) {
        emit_error("ioc rejected: rate limit");
        return -1;
    }

    std::string kr_pair = symbol_to_venue(symbol);
    const char* type_str = (strcmp(side, "buy") == 0) ? "buy" : "sell";

    // Build POST data for Kraken AddOrder
    uint64_t nonce = timer::wall_ms() * params::timing::US_PER_MS;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&pair=%s&type=%s&ordertype=limit&price=%.*f&volume=%.*f&timeinforce=ioc",
        nonce_str.c_str(), kr_pair.c_str(), type_str,
        params::buffers::DEFAULT_PRICE_PRECISION, price,
        params::buffers::DEFAULT_QTY_PRECISION, size);

    std::string uri = "/0/private/AddOrder";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty()) {
        emit_error("ioc rejected: signing failed");
        return -1;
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
        log_event("kraken", "ioc_failed", "status=%ld", resp.status);
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "ioc");
    if (!j) return -1;

    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "ioc_error", "%s", err.c_str());
        return -1;
    }
    if (j->contains("result")) {
        auto& result = (*j)["result"];
        if (result.contains("txid") && !result["txid"].empty()) {
            out->venue_id = state_.venue_id;
            rest_helpers::safe_strcpy(out->order_id, result["txid"][0].get<std::string>());
            rest_helpers::safe_strcpy(out->symbol, kr_pair);
            rest_helpers::safe_strcpy(out->side, side);
            // Note: Kraken AddOrder doesn't return fill info immediately
            // Would need to query order status for actual fill
            out->price = price;
            out->size = size;
            out->ts_local = tsc_cycles();
            log_event("kraken", "ioc_placed", "txid=%s", out->order_id);
            return 0;
        }
    }
    return -1;
}

// =============================================================================
// FOK Order (not supported by Kraken)
// =============================================================================

int KrakenAdapter::place_fok_impl(const char* /*symbol*/, const char* /*side*/,
                                   double /*size*/, double /*price*/, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    rest_helpers::clear_output(out);
    // Kraken does not support Fill-or-Kill (FOK) orders natively
    log_event("kraken", "fok_not_supported", "Kraken API does not support FOK orders");
    emit_error("fok rejected: not supported by Kraken");
    return -1;
}

// =============================================================================
// Cancel Order
// =============================================================================

int KrakenAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!order_id || !*order_id) return -1;
    if (state_.api_key.empty() || state_.api_secret.empty()) return -1;
    if (!rest_allow()) return -1;

    uint64_t nonce = timer::wall_ms() * params::timing::US_PER_MS;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER_LARGE];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&txid=%s", nonce_str.c_str(), order_id);

    std::string uri = "/0/private/CancelOrder";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty()) return -1;

    std::string url = state_.rest_url + uri;
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("API-Key", state_.api_key.c_str());
    hb.add("API-Sign", sig.c_str());
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    auto headers = hb.to_vector();

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp)) {
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "cancel");
    if (!j) return -1;
    if (j->contains("error") && !(*j)["error"].empty()) {
        log_event("kraken", "cancel_error", "%s", (*j)["error"][0].get<std::string>().c_str());
        return -1;
    }
    if (j->contains("result") && (*j)["result"].contains("count")) {
        int count = (*j)["result"]["count"].get<int>();
        return (count > 0) ? 0 : -1;
    }
    return -1;
}

// =============================================================================
// Open Orders
// =============================================================================

int KrakenAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!out || !n || state_.api_key.empty() || state_.api_secret.empty())
        return rest_helpers::clear_count_and_fail(n);
    if (!rest_allow())
        return rest_helpers::clear_count_and_fail(n);

    uint64_t nonce = timer::wall_ms() * params::timing::US_PER_MS;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER];
    snprintf(postdata, sizeof(postdata), "nonce=%s", nonce_str.c_str());

    std::string uri = "/0/private/OpenOrders";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty())
        return rest_helpers::clear_count_and_fail(n);

    std::string url = state_.rest_url + uri;
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("API-Key", state_.api_key.c_str());
    hb.add("API-Sign", sig.c_str());
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    auto headers = hb.to_vector();

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp)) {
        log_event("kraken", "open_orders_failed", "status=%ld", resp.status);
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "open_orders");
    if (!j)
        return rest_helpers::clear_count_and_fail(n);

    if (j->contains("error") && !(*j)["error"].empty()) {
        log_event("kraken", "open_orders_error", "%s", (*j)["error"][0].get<std::string>().c_str());
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!j->contains("result") || !(*j)["result"].contains("open")) {
        // No open orders is a valid response
        *n = 0;
        return 0;
    }

    // Parse open orders: result.open is object keyed by txid
    size_t count = 0;
    auto& open_orders = (*j)["result"]["open"];
    for (auto& [txid, order] : open_orders.items()) {
        if (count >= max) break;

        out[count].venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out[count].order_id, txid);

        // Parse order details
        if (order.contains("descr")) {
            auto& descr = order["descr"];
            if (descr.contains("pair")) {
                rest_helpers::safe_strcpy(out[count].symbol, descr["pair"].get<std::string>());
            }
            if (descr.contains("type")) {
                rest_helpers::safe_strcpy(out[count].side, descr["type"].get<std::string>());
            }
            if (descr.contains("ordertype")) {
                rest_helpers::safe_strcpy(out[count].type, descr["ordertype"].get<std::string>());
            }
            if (descr.contains("price")) {
                std::string price_str = descr["price"].get<std::string>();
                out[count].price = price_str.empty() ? 0.0 : std::stod(price_str);
            }
        }

        // Volume and fill info
        if (order.contains("vol")) {
            std::string vol_str = order["vol"].get<std::string>();
            out[count].size = vol_str.empty() ? 0.0 : std::stod(vol_str);
        }
        if (order.contains("vol_exec")) {
            std::string exec_str = order["vol_exec"].get<std::string>();
            out[count].filled = exec_str.empty() ? 0.0 : std::stod(exec_str);
        }

        // Status
        if (order.contains("status")) {
            rest_helpers::safe_strcpy(out[count].status, order["status"].get<std::string>());
        } else {
            rest_helpers::safe_strcpy(out[count].status, "open");
        }

        out[count].ts_local = tsc_cycles();
        count++;
    }

    *n = count;
    log_event("kraken", "open_orders", "count=%zu", count);
    return 0;
}

} // namespace adapter
