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
namespace {
constexpr size_t kMaxHttpBodyLogBytes = 160;

std::string http_body_prefix(const std::string& body) {
    if (body.empty()) return {};
    size_t len = body.size();
    if (len > kMaxHttpBodyLogBytes) len = kMaxHttpBodyLogBytes;
    std::string prefix = body.substr(0, len);
    for (char& c : prefix) {
        if (c == '\n' || c == '\r' || c == '\t') c = ' ';
    }
    return prefix;
}

void log_http_failure(const char* event, int curl_ret, const HttpResponse& resp) {
    if (curl_ret != 0) {
        log_warn("binance", event, "curl_ret=%d", curl_ret);
        return;
    }
    if (resp.status != params::http::STATUS_OK) {
        std::string prefix = http_body_prefix(resp.body);
        if (!prefix.empty()) {
            log_warn("binance", event, "status=%ld body_prefix=%s", resp.status, prefix.c_str());
        } else {
            log_warn("binance", event, "status=%ld", resp.status);
        }
    }
}
}  // namespace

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

    std::string signed_query = build_signed_query(std::string_view(query, qlen));

    char url[params::buffers::URL_BUFFER_SIZE];
    snprintf(url, sizeof(url), "%s/api/v3/order?%s", state_.rest_url.c_str(), signed_query.c_str());
    if (order_payload_log::enabled()) {
        std::string redacted = order_payload_log::redact_query_params(signed_query,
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
    out->ts_local = tsc_cycles();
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

    // 3. Build signed query (percent-encoded + signature) without allocation
    std::string_view signed_query = build_signed_query_view(order->query_for_signing());
    if (signed_query.empty()) return -1;

    // 6. Build URL (still uses snprintf - could optimize later)
    char url[params::buffers::URL_BUFFER_SIZE];
    snprintf(url, sizeof(url), "%s/api/v3/order?%.*s",
             state_.rest_url.c_str(),
             static_cast<int>(signed_query.size()),
             signed_query.data());

    // 7. Optional: log payload (disabled in production)
    if (order_payload_log::enabled()) {
        std::string redacted = order_payload_log::redact_query_params(signed_query, {"signature"});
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
    rest_helpers::safe_strcpy(out->symbol, order->symbol);
    rest_helpers::safe_strcpy(out->side, order->side);

    std::string_view exec_qty_sv, cum_quote_sv;
    if (!doc["executedQty"].get_string().get(exec_qty_sv))
        fast_parse::parse_double(exec_qty_sv, out->size);
    if (!doc["cummulativeQuoteQty"].get_string().get(cum_quote_sv)) {
        double cum_quote = 0.0;
        fast_parse::parse_double(cum_quote_sv, cum_quote);
        out->price = (out->size > 0) ? cum_quote / out->size : 0.0;
    }
    out->ts_local = tsc_cycles();
    return 0;
}

bool BinanceAdapter::parse_ws_fill(const std::string& response, const std::string& bn_sym,
                                    const char* side, venue_fill_t* out) {
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(response);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    dom::element result;
    if (doc["result"].get(result)) return false;

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!result["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    rest_helpers::safe_strcpy(out->symbol, bn_sym);
    rest_helpers::safe_strcpy(out->side, side);

    std::string_view exec_qty_sv;
    if (!result["executedQty"].get_string().get(exec_qty_sv))
        fast_parse::parse_double(exec_qty_sv, out->size);
    std::string_view cum_quote_sv;
    if (!result["cummulativeQuoteQty"].get_string().get(cum_quote_sv) && out->size > 0) {
        double cum_quote = 0.0;
        fast_parse::parse_double(cum_quote_sv, cum_quote);
        out->price = cum_quote / out->size;
    }
    out->ts_local = tsc_cycles();
    return true;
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

    // Try FIX first (lowest latency)
#if USE_BINANCE_FIX
    if (use_fix_.load() && fix_executor_ && fix_executor_->is_connected()) {
        std::string fix_sym = bn_sym;
        for (char& c : fix_sym) c = std::toupper(c);

        int rc = fix_executor_->place_market_order(fix_sym, side, adj_qty, out);
        if (rc == 0) {
            out->venue_id = state_.venue_id;
            strncpy(out->symbol, bn_sym.c_str(), sizeof(out->symbol) - 1);
            out->symbol[sizeof(out->symbol) - 1] = '\0';
            strncpy(out->side, side, sizeof(out->side) - 1);
            out->side[sizeof(out->side) - 1] = '\0';
            out->ts_local = tsc_cycles();
            log_event("binance", "fix_order_ack", "qty=%.8f px=%.8f", out->size, out->price);
            return 0;
        }
        // FIX failed, fall through to WS API
        log_warn("binance", "fix_order_fail", "FIX order failed (rc=%d), trying WS API", rc);
    }
#endif

    // Try WS API second
    if (ws_api_enabled_.load() && ws_api_ && ws_api_->is_connected()) {
        std::string ws_sym = bn_sym;
        for (char& c : ws_sym) c = std::toupper(c);

        std::promise<std::pair<bool, std::string>> promise;
        auto future = promise.get_future();

        ws_api_->place_market_order(ws_sym, side_str, adj_qty,
            [&promise](bool success, const std::string& response) {
                promise.set_value({success, response});
            });

        // Timeout: Binance can take 3-10s under high load
        if (future.wait_for(std::chrono::seconds(params::timing::ORDER_FUTURE_WAIT_SEC)) == std::future_status::ready) {
            auto [success, response] = future.get();
            if (success && parse_ws_fill(response, bn_sym, side, out)) {
                ws_orders_sent_.fetch_add(1);
                log_event("binance", "ws_order_ack", "id=%s", out->order_id);
                return 0;
            }
        }
        state_.conn_stats.ws_orders_fallback.fetch_add(1, std::memory_order_relaxed);
    }

    // REST fallback - try prebuilt first for lower latency (~380ns faster)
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

    std::string signed_query = build_signed_query(std::string_view(query, qlen));

    char url[params::buffers::URL_BUFFER_SIZE];
    snprintf(url, sizeof(url), "%s/api/v3/order?%s", state_.rest_url.c_str(), signed_query.c_str());
    if (order_payload_log::enabled()) {
        std::string redacted = order_payload_log::redact_query_params(signed_query,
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
    out->ts_local = tsc_cycles();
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

    std::string signed_query = build_signed_query(std::string_view(query, qlen));

    char url[params::buffers::URL_BUFFER_SIZE];
    snprintf(url, sizeof(url), "%s/api/v3/order?%s", state_.rest_url.c_str(), signed_query.c_str());
    if (order_payload_log::enabled()) {
        std::string redacted = order_payload_log::redact_query_params(signed_query,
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
    out->ts_local = tsc_cycles();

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

    // Try FIX first (lowest latency)
#if USE_BINANCE_FIX
    if (use_fix_.load() && fix_executor_ && fix_executor_->is_connected()) {
        std::string fix_sym = bn_sym;
        for (char& c : fix_sym) c = std::toupper(c);

        int rc = fix_executor_->place_ioc_order(fix_sym, side, adj_qty, price, out);
        if (rc == 0) {
            out->venue_id = state_.venue_id;
            strncpy(out->symbol, bn_sym.c_str(), sizeof(out->symbol) - 1);
            out->symbol[sizeof(out->symbol) - 1] = '\0';
            strncpy(out->side, side, sizeof(out->side) - 1);
            out->side[sizeof(out->side) - 1] = '\0';
            out->ts_local = tsc_cycles();
            log_event("binance", "fix_ioc_ack", "qty=%.8f px=%.8f", out->size, out->price);
            return 0;
        }
        log_warn("binance", "fix_ioc_fail", "FIX IOC failed (rc=%d), trying REST", rc);
    }
#endif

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
    uint64_t ts = server_time_ms();
    char query_buf[params::buffers::TEMP_FORMAT_BUFFER];
    snprintf(query_buf, sizeof(query_buf), "recvWindow=%d&timestamp=%llu",
             params::venues::binance::RECV_WINDOW_MS, (unsigned long long)ts);
    std::string signed_query = build_signed_query(query_buf);

    std::string url = state_.rest_url + "/api/v3/account?" + signed_query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    int ret = http_get(url.c_str(), headers, resp);
    if (!http_helpers::check_http_result(ret, resp)) {
        log_http_failure("balances_failed", ret, resp);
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
                rest_helpers::safe_strcpy(out[count].currency, asset_sv);
            }
            out[count].free = free;
            out[count].locked = locked;
            out[count].total = free + locked;
            out[count].ts_local = tsc_cycles();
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
    std::string signed_query = build_signed_query(std::string_view(query, qlen));

    std::string url = state_.rest_url + "/api/v3/order?" + signed_query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_delete(url.c_str(), headers, resp), resp)) {
        return -1;
    }
    return 0;
}

int BinanceAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    uint64_t ts = server_time_ms();
    char query_buf[params::buffers::TEMP_FORMAT_BUFFER];
    snprintf(query_buf, sizeof(query_buf), "recvWindow=%d&timestamp=%llu",
             params::venues::binance::RECV_WINDOW_MS, (unsigned long long)ts);
    std::string signed_query = build_signed_query(query_buf);

    std::string url = state_.rest_url + "/api/v3/openOrders?" + signed_query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    int ret = http_get(url.c_str(), headers, resp);
    if (!http_helpers::check_http_result(ret, resp)) {
        log_http_failure("open_orders_failed", ret, resp);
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
        o["orderId"].get_int64().get(order_id);
        snprintf(out[count].order_id, sizeof(out[count].order_id), "%lld", (long long)order_id);

        std::string_view sv;
        if (!o["symbol"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].symbol, sv);
        if (!o["side"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].side, sv);
        if (!o["status"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].status, sv);

        out[count].price = fast_json::dom_get_double_str(o, "price");
        out[count].size = fast_json::dom_get_double_str(o, "origQty");
        out[count].filled = fast_json::dom_get_double_str(o, "executedQty");
        out[count].ts_local = tsc_cycles();
        count++;
    }
    *n = count;
    return 0;
}

// =============================================================================
// Async Order Implementation (True non-blocking via WS API)
// =============================================================================

// Context for tracking async order and invoking callback
// Uses fixed-size buffers to enable lock-free pooling (no std::string allocation)
struct AsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    char bn_sym[params::buffers::PAIR_STR_SIZE];        // Fixed buffer (Binance symbols max ~20 chars)
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE]; // "buy" or "sell"
    bool from_pool;    // Track if allocated from pool (for release)
};

// DRY: Use consolidated lock-free pool template (replaces ~35 lines of manual pool code)
static LockFreePool<AsyncOrderContext, params::adapters::ASYNC_ORDER_CONTEXT_POOL_SIZE> g_async_order_pool;

async_order_t* BinanceAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                        double size, on_async_order_cb cb, void* user) {
    // Pre-flight checks (synchronous validation)
#if USE_BINANCE_FIX
    bool have_fix = use_fix_.load() && fix_executor_ && fix_executor_->is_connected();
#else
    bool have_fix = false;
#endif
    bool have_ws = ws_api_enabled_.load() && ws_api_ && ws_api_->is_connected();

    if (!have_fix && !have_ws) {
        log_event("binance", "async_market", "No async API available, use sync path");
        return nullptr;
    }

    if (feed_stale(params::venues::binance::STALE_TIMEOUT_MS)) {
        emit_error("async order rejected: stale feed");
        return nullptr;
    }

    if (!check_drift(params::venues::binance::RECV_WINDOW_MS)) {
        emit_error("async order rejected: clock drift");
        return nullptr;
    }

    std::string bn_sym = symbol_to_venue(symbol);

    // Validate and adjust quantity
    double ref_price = get_book_reference_price(bn_sym, side);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, ref_price, &adj_qty)) {
        emit_error("async order rejected: validation failed");
        return nullptr;
    }

    // Create async order handle (from pool or heap)
    static std::atomic<uint64_t> s_order_id{1};
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = tsc_cycles();
    order->user_data = user;

#if USE_BINANCE_FIX
    // Try FIX first (lowest latency)
    if (have_fix) {
        std::string fix_sym = bn_sym;
        for (char& c : fix_sym) c = std::toupper(c);

        async_order_t* fix_order = fix_executor_->place_market_order_async(
            fix_sym, side, adj_qty, cb, user);

        if (fix_order) {
            fix_order->venue_id = state_.venue_id;
            log_event("binance", "fix_async_submit", "sym=%s side=%s qty=%.8f",
                      bn_sym.c_str(), side, adj_qty);
            return fix_order;
        }
        log_warn("binance", "fix_async_fail", "FIX async failed, trying WS API");
    }
#endif

    // Fall back to WS API
    if (!have_ws) {
        return nullptr;
    }

    // Create context for callback (pool-allocated to avoid hot path heap allocation)
    auto [ctx, from_pool] = g_async_order_pool.acquire();
    ctx->order = order;
    ctx->callback = cb;
    ctx->user = user;
    ctx->from_pool = from_pool;
    strncpy(ctx->bn_sym, bn_sym.c_str(), sizeof(ctx->bn_sym) - 1);
    ctx->bn_sym[sizeof(ctx->bn_sym) - 1] = '\0';
    strncpy(ctx->side, side, sizeof(ctx->side) - 1);
    ctx->side[sizeof(ctx->side) - 1] = '\0';

    // Submit to WS API (non-blocking)
    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";
    std::string ws_sym = bn_sym;
    for (char& c : ws_sym) c = std::toupper(c);

    ws_api_->place_market_order(ws_sym, side_str, adj_qty,
        [this, ctx](bool success, const std::string& response) {
            // This callback runs on IO thread
            ctx->order->complete_time_ns = tsc_cycles();

            if (success && parse_ws_fill(response, ctx->bn_sym, ctx->side, &ctx->order->fill)) {
                async_order_status_update(ctx->order, ASYNC_ORDER_FILLED);
                ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                log_event("binance", "async_fill", "id=%s price=%.8f size=%.8f",
                          ctx->order->fill.order_id, ctx->order->fill.price, ctx->order->fill.size);
            } else {
                ctx->order->error_msg = "WS API order failed or no fill";
                async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                log_event("binance", "async_reject", "response=%s", response.c_str());
            }

            // Invoke user callback if provided
            if (ctx->callback) {
                ctx->callback(ctx->order, ctx->user);
            }

            g_async_order_pool.release(ctx, ctx->from_pool);
        });

    log_event("binance", "async_submit", "id=%llu sym=%s side=%s qty=%.8f",
              (unsigned long long)order->id, bn_sym.c_str(), side, adj_qty);

    return order;
}

async_order_t* BinanceAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                     double size, double price,
                                                     on_async_order_cb cb, void* user) {
#if USE_BINANCE_FIX
    // Try FIX if available (supports async IOC)
    if (use_fix_.load() && fix_executor_ && fix_executor_->is_connected()) {
        std::string bn_sym = symbol_to_venue(symbol);
        std::string fix_sym = bn_sym;
        for (char& c : fix_sym) c = std::toupper(c);

        async_order_t* fix_order = fix_executor_->place_ioc_order_async(
            fix_sym, side, size, price, cb, user);

        if (fix_order) {
            fix_order->venue_id = state_.venue_id;
            log_event("binance", "fix_ioc_async_submit", "sym=%s side=%s qty=%.8f px=%.8f",
                      bn_sym.c_str(), side, size, price);
            return fix_order;
        }
    }
#endif

    // WS API doesn't support IOC async, fall back to sync
    log_event("binance", "ioc_async", "No async IOC available - use sync path");
    (void)cb; (void)user;
    return nullptr;
}

}  // namespace adapter
