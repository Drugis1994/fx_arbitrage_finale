// binance_rest_orders.cpp - REST trading order execution
// Split from binance_adapter.cpp for modularity
// Handles: market, limit, IOC, FOK orders, balances, cancel, open orders

#include "binance_adapter.h"
#include "prebuilt_order.h"
#include "utilities/fast_u64.h"
#include "http/http_client.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "utilities/lock_free_pool.h"
#include "parsing/simdjson_helpers.h"
#include "config/params.h"
#include "utils/logger.h"
#include "utils/order_payload_log.h"
#include "utils/timer.h"
#include <chrono>

using namespace simdjson;

namespace adapter {

// =============================================================================
// REST Trading
// =============================================================================
int BinanceAdapter::place_market_rest(const std::string& bn_sym, const char* side,
                                       double qty, venue_fill_t* out) {
    uint64_t ts = server_time_ms();
    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";

    char query[params::buffers::QUERY_BUFFER_SIZE];
    int qlen = snprintf(query, sizeof(query),
        "symbol=%s&side=%s&type=MARKET&quantity=%.*f&recvWindow=%d&timestamp=%llu",
        bn_sym.c_str(), side_str, params::buffers::DEFAULT_QTY_PRECISION, qty,
        params::venues::binance::RECV_WINDOW_MS, (unsigned long long)ts);
    if (qlen < 0 || qlen >= (int)sizeof(query)) return -1;  // Buffer overflow protection

    std::string sig = sign_query(std::string(query, qlen));
    qlen += snprintf(query + qlen, sizeof(query) - qlen, "&signature=%s", sig.c_str());

    char url[params::buffers::URL_BUFFER_SIZE];
    snprintf(url, sizeof(url), "%s/api/v3/order?%s", state_.rest_url.c_str(), query);
    if (order_payload_log::enabled()) {
        std::string redacted = order_payload_log::redact_query_params(std::string_view(query, qlen),
                                                                      {"signature"});
        std::string payload = std::string("/api/v3/order?") + redacted;
        order_payload_log::log("binance", "rest", payload, "market");
    }

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    if (http_post(url, headers, "", resp, hft_order_options()) != 0 || resp.status != params::http::STATUS_OK) {
        if (resp.status == params::http::STATUS_RATE_LIMIT) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!doc["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    rest_helpers::safe_strcpy(out->symbol, bn_sym);
    rest_helpers::safe_strcpy(out->side, side);

    std::string_view exec_qty_sv, cum_quote_sv;
    if (!doc["executedQty"].get_string().get(exec_qty_sv))
        fast_parse::parse_double(exec_qty_sv, out->size);
    if (!doc["cummulativeQuoteQty"].get_string().get(cum_quote_sv)) {
        double cum_quote = 0.0;
        fast_parse::parse_double(cum_quote_sv, cum_quote);
        out->price = (out->size > 0) ? cum_quote / out->size : 0.0;
    }
    out->ts_local_cycles = tsc_cycles();
    return 0;
}

// =============================================================================
// Prebuilt Order Execution (Ultra-low latency path)
// =============================================================================
// Eliminates snprintf and std::string allocation overhead (~380ns per order)
// Uses pre-built query templates with fast timestamp/quantity injection
int BinanceAdapter::place_market_prebuilt(PrebuiltOrder* order, double qty,
                                           venue_fill_t* out) {
    // 1. Get timestamp (~5ns via cached server time)
    uint64_t ts = server_time_ms();

    // 2. Assemble query with quantity and timestamp (~20ns)
    order->assemble(qty, ts);

    // 3. Get query as string_view for signing
    std::string_view query = order->query_for_signing();

    // 4. Sign query (~50ns HMAC, zero allocation)
    std::string_view sig = sign_query_view(query);

    // 5. Append signature to query buffer (~10ns)
    order->append_signature(sig);

    // 6. Build URL (still uses snprintf - could optimize later)
    char url[params::buffers::URL_BUFFER_SIZE];
    snprintf(url, sizeof(url), "%s/api/v3/order?%s",
             state_.rest_url.c_str(), order->query_buf);

    // 7. Optional: log payload (disabled in production)
    if (order_payload_log::enabled()) {
        std::string_view full_query = order->full_query();
        std::string redacted = order_payload_log::redact_query_params(full_query, {"signature"});
        std::string payload = std::string("/api/v3/order?") + redacted;
        order_payload_log::log("binance", "rest_prebuilt", payload, "market");
    }

    // 8. Send HTTP request
    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    if (http_post(url, headers, "", resp, hft_order_options()) != 0 || resp.status != params::http::STATUS_OK) {
        if (resp.status == params::http::STATUS_RATE_LIMIT) backoff_on_429();
        return -1;
    }
    decay_backoff();

    // 9. Parse response
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!doc["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    rest_helpers::safe_strcpy(out->symbol, std::string(order->symbol));
    rest_helpers::safe_strcpy(out->side, order->side);

    std::string_view exec_qty_sv, cum_quote_sv;
    if (!doc["executedQty"].get_string().get(exec_qty_sv))
        fast_parse::parse_double(exec_qty_sv, out->size);
    if (!doc["cummulativeQuoteQty"].get_string().get(cum_quote_sv)) {
        double cum_quote = 0.0;
        fast_parse::parse_double(cum_quote_sv, cum_quote);
        out->price = (out->size > 0) ? cum_quote / out->size : 0.0;
    }
    out->ts_local_cycles = tsc_cycles();
    return 0;
}

int BinanceAdapter::place_market_impl(const char* symbol, const char* side,
                                       double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("market") != 0) return -1;

    std::string bn_sym = symbol_to_venue(symbol);
    double ref_price = get_book_reference_price(bn_sym, side);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, ref_price, &adj_qty)) [[unlikely]] {
        emit_error("order rejected: validation failed");
        return -1;
    }

    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";

    // REST path - try prebuilt first for lower latency (~380ns faster)
    PrebuiltOrder* prebuilt = get_prebuilt(bn_sym, side_str);
    if (prebuilt) {
        return place_market_prebuilt(prebuilt, adj_qty, out);
    }
    // Standard REST path (for symbols without prebuilt templates)
    return place_market_rest(bn_sym, side, adj_qty, out);
}

int BinanceAdapter::place_limit_impl(const char* symbol, const char* side,
                                      double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("limit") != 0) return -1;

    std::string bn_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, price, &adj_qty)) {
        emit_error("limit rejected: validation failed");
        return -1;
    }

    uint64_t ts = server_time_ms();
    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";

    char query[params::buffers::QUERY_BUFFER_SIZE];
    int qlen = snprintf(query, sizeof(query),
        "symbol=%s&side=%s&type=LIMIT&timeInForce=GTC&quantity=%.*f&price=%.*f&recvWindow=%d&timestamp=%llu",
        bn_sym.c_str(), side_str,
        params::buffers::DEFAULT_QTY_PRECISION, adj_qty,
        params::buffers::DEFAULT_PRICE_PRECISION, price,
        params::venues::binance::RECV_WINDOW_MS, (unsigned long long)ts);
    if (qlen < 0 || qlen >= (int)sizeof(query)) return -1;

    std::string sig = sign_query(std::string(query, qlen));
    qlen += snprintf(query + qlen, sizeof(query) - qlen, "&signature=%s", sig.c_str());

    char url[params::buffers::URL_BUFFER_SIZE];
    snprintf(url, sizeof(url), "%s/api/v3/order?%s", state_.rest_url.c_str(), query);
    if (order_payload_log::enabled()) {
        std::string redacted = order_payload_log::redact_query_params(std::string_view(query, qlen),
                                                                      {"signature"});
        std::string payload = std::string("/api/v3/order?") + redacted;
        order_payload_log::log("binance", "rest", payload, "limit");
    }

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    if (http_post(url, headers, "", resp) != 0 || resp.status != params::http::STATUS_OK) {
        if (resp.status == params::http::STATUS_RATE_LIMIT) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!doc["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    rest_helpers::safe_strcpy(out->symbol, bn_sym);
    rest_helpers::safe_strcpy(out->side, side);
    rest_helpers::safe_strcpy(out->type, "limit");

    std::string_view status_sv;
    if (!doc["status"].get_string().get(status_sv))
        fast_parse::copy_to_buffer(status_sv, out->status, sizeof(out->status));

    out->price = price;
    out->size = adj_qty;
    out->filled = 0;
    out->ts_local_cycles = tsc_cycles();
    return 0;
}

// =============================================================================
// IOC/FOK Order Execution
// =============================================================================
int BinanceAdapter::place_limit_tif_rest(const std::string& bn_sym, const char* side,
                                          double qty, double price, const char* tif,
                                          venue_fill_t* out) {
    uint64_t ts = server_time_ms();
    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";

    char query[params::buffers::QUERY_BUFFER_SIZE];
    int qlen = snprintf(query, sizeof(query),
        "symbol=%s&side=%s&type=LIMIT&timeInForce=%s&quantity=%.*f&price=%.*f&recvWindow=%d&timestamp=%llu",
        bn_sym.c_str(), side_str, tif,
        params::buffers::DEFAULT_QTY_PRECISION, qty,
        params::buffers::DEFAULT_PRICE_PRECISION, price,
        params::venues::binance::RECV_WINDOW_MS, (unsigned long long)ts);
    if (qlen < 0 || qlen >= (int)sizeof(query)) return -1;

    std::string sig = sign_query(std::string(query, qlen));
    qlen += snprintf(query + qlen, sizeof(query) - qlen, "&signature=%s", sig.c_str());

    char url[params::buffers::URL_BUFFER_SIZE];
    snprintf(url, sizeof(url), "%s/api/v3/order?%s", state_.rest_url.c_str(), query);
    if (order_payload_log::enabled()) {
        std::string redacted = order_payload_log::redact_query_params(std::string_view(query, qlen),
                                                                      {"signature"});
        std::string payload = std::string("/api/v3/order?") + redacted;
        order_payload_log::log("binance", "rest", payload, tif);
    }

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    if (http_post(url, headers, "", resp, hft_order_options()) != 0 || resp.status != params::http::STATUS_OK) {
        if (resp.status == params::http::STATUS_RATE_LIMIT) backoff_on_429();
        log_event("binance", "order_failed", "tif=%s status=%ld body=%s",
                  tif, resp.status, resp.body.substr(0, params::buffers::HTTP_BODY_PREVIEW_CHARS).c_str());
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    // Check order status - FOK will be EXPIRED if not fully filled
    std::string_view status_sv;
    if (!doc["status"].get_string().get(status_sv)) {
        if (status_sv == "EXPIRED" || status_sv == "REJECTED") {
            log_event("binance", "order_expired", "tif=%s status=%.*s",
                      tif, (int)status_sv.size(), status_sv.data());
            return -1;  // Order was not filled (FOK failed or IOC got nothing)
        }
    }

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!doc["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    rest_helpers::safe_strcpy(out->symbol, bn_sym);
    rest_helpers::safe_strcpy(out->side, side);

    std::string_view exec_qty_sv, cum_quote_sv;
    if (!doc["executedQty"].get_string().get(exec_qty_sv))
        fast_parse::parse_double(exec_qty_sv, out->size);
    if (!doc["cummulativeQuoteQty"].get_string().get(cum_quote_sv)) {
        double cum_quote = 0.0;
        fast_parse::parse_double(cum_quote_sv, cum_quote);
        out->price = (out->size > 0) ? cum_quote / out->size : 0.0;
    }
    out->ts_local_cycles = tsc_cycles();

    log_event("binance", "order_filled", "tif=%s qty=%.8f avg_px=%.8f",
              tif, out->size, out->price);
    return 0;
}

int BinanceAdapter::place_ioc_impl(const char* symbol, const char* side,
                                    double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("ioc") != 0) return -1;

    std::string bn_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, price, &adj_qty)) {
        emit_error("ioc rejected: validation failed");
        return -1;
    }

    return place_limit_tif_rest(bn_sym, side, adj_qty, price, "IOC", out);
}

int BinanceAdapter::place_fok_impl(const char* symbol, const char* side,
                                    double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("fok") != 0) return -1;

    std::string bn_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, price, &adj_qty)) {
        emit_error("fok rejected: validation failed");
        return -1;
    }

    return place_limit_tif_rest(bn_sym, side, adj_qty, price, "FOK", out);
}

int BinanceAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    char query_buf[params::buffers::TEMP_FORMAT_BUFFER];
    snprintf(query_buf, sizeof(query_buf), "timestamp=%llu", (unsigned long long)timer::wall_ms());
    std::string query = query_buf;
    std::string sig = sign_query(query);
    query += "&signature=" + sig;

    std::string url = state_.rest_url + "/api/v3/account?" + query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp), resp)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return rest_helpers::clear_count_and_fail(n);

    dom::array balances_arr;
    if (doc["balances"].get_array().get(balances_arr)) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (dom::element b : balances_arr) {
        if (count >= max) break;
        double free = fast_json::dom_get_double_str(b, "free");
        double locked = fast_json::dom_get_double_str(b, "locked");
        if (free > 0.0 || locked > 0.0) {
            out[count].venue_id = state_.venue_id;
            std::string_view asset_sv;
            if (!b["asset"].get_string().get(asset_sv)) {
                rest_helpers::safe_strcpy(out[count].currency, std::string(asset_sv));
            }
            out[count].free = free;
            out[count].locked = locked;
            out[count].total = free + locked;
            out[count].ts_local_cycles = tsc_cycles();
            count++;
        }
    }
    *n = count;
    return 0;
}

// get_balance_impl: Uses default from BaseAdapter

int BinanceAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!order_id || !*order_id) return -1;
    if (state_.api_key.empty() || state_.api_secret.empty()) return -1;
    if (!rest_allow()) return -1;
    sleep_backoff();

    std::string raw(order_id);
    std::string symbol;
    std::string oid;
    size_t sep = raw.find('|');
    if (sep != std::string::npos) {
        symbol = raw.substr(0, sep);
        oid = raw.substr(sep + 1);
    } else {
        oid = raw;
    }

    if (symbol.empty()) {
        log_warn("binance", "cancel_missing_symbol", "order_id=%s", raw.c_str());
        return -1;
    }

    // Convert canonical symbol (e.g., BTC/USDT) to venue symbol if needed
    if (symbol.find('/') != std::string::npos) {
        symbol = symbol_to_venue(symbol);
    }

    uint64_t ts = server_time_ms();
    char query[params::buffers::QUERY_BUFFER_SIZE];
    int qlen = snprintf(query, sizeof(query),
        "symbol=%s&orderId=%s&recvWindow=%d&timestamp=%llu",
        symbol.c_str(), oid.c_str(), params::venues::binance::RECV_WINDOW_MS, (unsigned long long)ts);
    if (qlen < 0 || qlen >= (int)sizeof(query)) return -1;
    std::string sig = sign_query(std::string(query, qlen));
    qlen += snprintf(query + qlen, sizeof(query) - qlen, "&signature=%s", sig.c_str());

    std::string url = state_.rest_url + "/api/v3/order?" + std::string(query, qlen);
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_delete(url.c_str(), headers, resp), resp)) {
        return -1;
    }
    return 0;
}

int BinanceAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    char query_buf[params::buffers::TEMP_FORMAT_BUFFER];
    snprintf(query_buf, sizeof(query_buf), "timestamp=%llu", (unsigned long long)timer::wall_ms());
    std::string query = query_buf;
    std::string sig = sign_query(query);
    query += "&signature=" + sig;

    std::string url = state_.rest_url + "/api/v3/openOrders?" + query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp), resp)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return rest_helpers::clear_count_and_fail(n);

    dom::array orders_arr;
    if (doc.get_array().get(orders_arr)) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (dom::element o : orders_arr) {
        if (count >= max) break;
        out[count].venue_id = state_.venue_id;

        int64_t order_id = 0;
        if (o["orderId"].get_int64().get(order_id)) {
            order_id = 0;
        }
        snprintf(out[count].order_id, sizeof(out[count].order_id), "%lld", (long long)order_id);

        std::string_view sv;
        if (!o["symbol"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].symbol, std::string(sv));
        if (!o["side"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].side, std::string(sv));
        if (!o["status"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].status, std::string(sv));

        out[count].price = fast_json::dom_get_double_str(o, "price");
        out[count].size = fast_json::dom_get_double_str(o, "origQty");
        out[count].filled = fast_json::dom_get_double_str(o, "executedQty");
        out[count].ts_local_cycles = tsc_cycles();
        count++;
    }
    *n = count;
    return 0;
}

}  // namespace adapter
