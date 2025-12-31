// bybit_rest_orders.cpp - Bybit REST order execution
// Split from bybit_adapter.cpp for modularity

#include "bybit_adapter.h"
#include "http/http_client.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "config/params.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include <nlohmann/json.hpp>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {

// =============================================================================
// WS Fill Parsing
// =============================================================================

bool BybitAdapter::parse_ws_fill(const std::string& response, const std::string& bb_sym,
                                  const char* side, venue_fill_t* out) {
    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(response);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    // ByBit WS response: {"reqId":"...", "retCode": 0, "result":{"orderId":"...", ...}}
    int64_t ret_code = -1;
    (void)doc["retCode"].get_int64().get(ret_code);
    if (ret_code != 0) return false;

    simdjson::dom::element result;
    if (doc["result"].get(result)) return false;

    out->venue_id = state_.venue_id;

    std::string_view sv;
    if (!result["orderId"].get_string().get(sv)) {
        rest_helpers::safe_strcpy(out->order_id, std::string(sv));
    }
    rest_helpers::safe_strcpy(out->symbol, bb_sym);
    rest_helpers::safe_strcpy(out->side, side);

    if (!result["qty"].get_string().get(sv)) {
        fast_parse::parse_double(sv, out->size);
    }
    if (!result["avgPrice"].get_string().get(sv) && !sv.empty()) {
        fast_parse::parse_double(sv, out->price);
    }
    out->ts_local = tsc_cycles();
    return true;
}

// =============================================================================
// Prebuilt Market Order (Ultra-low latency path)
// =============================================================================
// Eliminates JSON building overhead by using pre-built templates (~200ns faster)

int BybitAdapter::place_market_prebuilt(BybitPrebuiltOrder* order, double qty, venue_fill_t* out) {
    uint64_t ts = server_time_ms();

    // Assemble JSON body using prebuilt template (~20ns)
    order->assemble(qty);
    std::string_view body = order->body_for_signing();
    std::string body_str(body);  // Need string for auth_headers

    // Build auth headers with timestamp and signature
    auto headers = auth_headers(ts, body_str);
    std::string url = state_.rest_url + "/v5/order/create";

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str.c_str(), resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    int64_t ret_code = 0;
    if (!doc["retCode"].get_int64().get(ret_code) && ret_code != 0) return -1;

    auto result = doc["result"];
    if (result.error()) return -1;

    out->venue_id = state_.venue_id;
    std::string_view oid;
    if (!result["orderId"].get_string().get(oid))
        fast_parse::copy_to_buffer(oid, out->order_id, sizeof(out->order_id));
    rest_helpers::safe_strcpy(out->symbol, std::string(order->symbol));
    rest_helpers::safe_strcpy(out->side, order->side);
    out->size = qty;
    out->ts_local = tsc_cycles();
    return 0;
}

// =============================================================================
// Market Order (REST fallback)
// =============================================================================

int BybitAdapter::place_market_rest(const std::string& bb_sym, const char* side, double qty, venue_fill_t* out) {
    uint64_t ts = server_time_ms();

    // Fast JSON body building using thread-local buffer (avoids nlohmann overhead)
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string_literal("category", "spot");
    jb.add_string("symbol", bb_sym);
    jb.add_string_literal("side", (strcmp(side, "buy") == 0) ? "Buy" : "Sell");
    jb.add_string_literal("orderType", "Market");
    jb.add_string("qty", fast_fmt::qty(qty));
    jb.add_string_literal("timeInForce", "IOC");
    std::string body_str(jb.finish());
    auto headers = auth_headers(ts, body_str);
    std::string url = state_.rest_url + "/v5/order/create";

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str.c_str(), resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    int64_t ret_code = 0;
    if (!doc["retCode"].get_int64().get(ret_code) && ret_code != 0) return -1;

    auto result = doc["result"];
    if (result.error()) return -1;

    out->venue_id = state_.venue_id;
    std::string_view oid;
    if (!result["orderId"].get_string().get(oid))
        fast_parse::copy_to_buffer(oid, out->order_id, sizeof(out->order_id));
    rest_helpers::safe_strcpy(out->symbol, bb_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->size = qty;
    out->ts_local = tsc_cycles();
    return 0;
}

// =============================================================================
// Market Order
// =============================================================================

int BybitAdapter::place_market_impl(const char* symbol, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("market") != 0) return -1;

    std::string bb_sym = symbol_to_venue(symbol);
    double ref_price = get_book_reference_price(bb_sym, side);
    double adj_qty = size;
    if (!validate_order(bb_sym, size, ref_price, &adj_qty)) {
        emit_error("order rejected: validation failed");
        return -1;
    }

    // Map side to ByBit format ("Buy"/"Sell")
    const char* bb_side = (strcmp(side, "buy") == 0) ? "Buy" : "Sell";

    // Try WebSocket API first for lower latency (CRTP-based)
    if (ws_out_enabled_.load() && ws_out_ && ws_out_->is_connected()) {
        std::promise<adapter::OrderResult> promise;
        auto future = promise.get_future();

        ws_out_->place_market_order(bb_sym.c_str(), bb_side, adj_qty,
            [&promise](const adapter::OrderResult& result) {
                promise.set_value(result);
            });

        // Wait up to 5 seconds for WS response
        if (future.wait_for(std::chrono::seconds(5)) == std::future_status::ready) {
            auto result = future.get();
            if (result.success) {
                ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                // Populate output from OrderResult
                strncpy(out->order_id, result.order_id, sizeof(out->order_id) - 1);
                out->order_id[sizeof(out->order_id) - 1] = '\0';
                strncpy(out->symbol, symbol, sizeof(out->symbol) - 1);
                out->symbol[sizeof(out->symbol) - 1] = '\0';
                strncpy(out->side, side, sizeof(out->side) - 1);
                out->side[sizeof(out->side) - 1] = '\0';
                // Note: qty/price/fee will be updated when fill notification arrives
                log_event("bybit", "ws_order_ack", "id=%s", out->order_id);
                return 0;
            }
        }
        // WS failed or timed out, fall back to REST
        state_.conn_stats.ws_orders_fallback.fetch_add(1, std::memory_order_relaxed);
        log_event("bybit", "ws_order_fallback", "falling back to REST");
    }

    // REST fallback - try prebuilt first for lower latency (~200ns faster)
    BybitPrebuiltOrder* prebuilt = get_prebuilt(bb_sym, bb_side);
    if (prebuilt) {
        return place_market_prebuilt(prebuilt, adj_qty, out);
    }
    // Standard REST path (for symbols without prebuilt templates)
    return place_market_rest(bb_sym, side, adj_qty, out);
}

// =============================================================================
// Limit Order
// =============================================================================

int BybitAdapter::place_limit_impl(const char* symbol, const char* side, double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(params::venues::bybit::STALE_TIMEOUT_MS) || !check_drift(params::venues::bybit::RECV_WINDOW_MS) || !rest_allow()) return -1;
    sleep_backoff();

    std::string bb_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bb_sym, size, price, &adj_qty)) return -1;

    uint64_t ts = server_time_ms();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string_literal("category", "spot");
    jb.add_string("symbol", bb_sym);
    jb.add_string_literal("side", (strcmp(side, "buy") == 0) ? "Buy" : "Sell");
    jb.add_string_literal("orderType", "Limit");
    jb.add_string("qty", fast_fmt::qty(adj_qty));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("timeInForce", "GTC");
    std::string body_str(jb.finish());

    auto headers = auth_headers(ts, body_str);
    std::string url = state_.rest_url + "/v5/order/create";

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str.c_str(), resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    int64_t ret_code = 0;
    if (!doc["retCode"].get_int64().get(ret_code) && ret_code != 0) return -1;

    auto result = doc["result"];
    out->venue_id = state_.venue_id;
    std::string_view oid;
    if (!result["orderId"].get_string().get(oid))
        fast_parse::copy_to_buffer(oid, out->order_id, sizeof(out->order_id));
    rest_helpers::safe_strcpy(out->symbol, bb_sym);
    rest_helpers::safe_strcpy(out->side, side);
    rest_helpers::safe_strcpy(out->type, "limit");
    out->price = price;
    out->size = adj_qty;
    out->ts_local = tsc_cycles();
    return 0;
}

// =============================================================================
// IOC Order
// =============================================================================

int BybitAdapter::place_ioc_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("ioc") != 0) return -1;

    std::string bb_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bb_sym, size, price, &adj_qty)) {
        emit_error("ioc rejected: validation failed");
        return -1;
    }

    uint64_t ts = server_time_ms();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string_literal("category", "spot");
    jb.add_string("symbol", bb_sym);
    jb.add_string_literal("side", (side[0] == 'b' || side[0] == 'B') ? "Buy" : "Sell");
    jb.add_string_literal("orderType", "Limit");
    jb.add_string("qty", fast_fmt::qty(adj_qty));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("timeInForce", "IOC");
    std::string body_str(jb.finish());
    auto headers = auth_headers(ts, body_str);
    std::string url = state_.rest_url + "/v5/order/create";

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str.c_str(), resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        log_event("bybit", "place_ioc_failed", "status=%ld", resp.status);
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    int64_t ret_code = 0;
    if (!doc["retCode"].get_int64().get(ret_code) && ret_code != 0) {
        log_event("bybit", "place_ioc_error", "retCode=%ld", ret_code);
        return -1;
    }

    auto result = doc["result"];
    if (result.error()) return -1;

    out->venue_id = state_.venue_id;
    std::string_view oid;
    if (!result["orderId"].get_string().get(oid))
        fast_parse::copy_to_buffer(oid, out->order_id, sizeof(out->order_id));
    rest_helpers::safe_strcpy(out->symbol, bb_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->price = price;
    out->size = adj_qty;  // Requested size; actual fill may be partial
    out->ts_local = tsc_cycles();

    log_event("bybit", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              bb_sym.c_str(), side, adj_qty, price);
    return 0;
}

// =============================================================================
// FOK Order
// =============================================================================

int BybitAdapter::place_fok_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("fok") != 0) return -1;

    std::string bb_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bb_sym, size, price, &adj_qty)) {
        emit_error("fok rejected: validation failed");
        return -1;
    }

    uint64_t ts = server_time_ms();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string_literal("category", "spot");
    jb.add_string("symbol", bb_sym);
    jb.add_string_literal("side", (side[0] == 'b' || side[0] == 'B') ? "Buy" : "Sell");
    jb.add_string_literal("orderType", "Limit");
    jb.add_string("qty", fast_fmt::qty(adj_qty));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("timeInForce", "FOK");
    std::string body_str(jb.finish());

    auto headers = auth_headers(ts, body_str);
    std::string url = state_.rest_url + "/v5/order/create";

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str.c_str(), resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        log_event("bybit", "place_fok_failed", "status=%ld", resp.status);
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    int64_t ret_code = 0;
    if (!doc["retCode"].get_int64().get(ret_code) && ret_code != 0) {
        // FOK rejected - order could not be completely filled
        log_event("bybit", "place_fok_rejected", "sym=%s retCode=%ld", bb_sym.c_str(), ret_code);
        return -1;
    }

    auto result = doc["result"];
    if (result.error()) return -1;

    out->venue_id = state_.venue_id;
    std::string_view oid;
    if (!result["orderId"].get_string().get(oid))
        fast_parse::copy_to_buffer(oid, out->order_id, sizeof(out->order_id));
    rest_helpers::safe_strcpy(out->symbol, bb_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->price = price;
    out->size = adj_qty;  // FOK fills completely or not at all
    out->ts_local = tsc_cycles();

    log_event("bybit", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              bb_sym.c_str(), side, adj_qty, price);
    return 0;
}

// =============================================================================
// Balance Operations
// =============================================================================

int BybitAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);

    uint64_t ts = timer::wall_ms();
    std::string params = "accountType=UNIFIED";
    auto headers = auth_headers(ts, params);
    std::string url = state_.rest_url + "/v5/account/wallet-balance?" + params;

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) return rest_helpers::clear_count_and_fail(n);

    int64_t ret_code = -1;
    (void)doc["retCode"].get_int64().get(ret_code);
    if (ret_code != 0) return rest_helpers::clear_count_and_fail(n);

    simdjson::dom::element result;
    if (doc["result"].get(result)) return rest_helpers::clear_count_and_fail(n);
    simdjson::dom::array list;
    if (result["list"].get_array().get(list)) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (simdjson::dom::element acc : list) {
        simdjson::dom::array coins;
        if (acc["coin"].get_array().get(coins)) continue;

        for (simdjson::dom::element coin : coins) {
            if (count >= max) break;

            std::string_view wallet_sv;
            if (coin["walletBalance"].get_string().get(wallet_sv)) continue;
            double free = 0.0;
            fast_parse::parse_double(wallet_sv, free);

            if (free > 0.0) {
                out[count].venue_id = state_.venue_id;
                std::string_view coin_sv;
                if (!coin["coin"].get_string().get(coin_sv)) {
                    rest_helpers::safe_strcpy(out[count].currency, std::string(coin_sv));
                }
                out[count].free = free;
                out[count].total = free;
                out[count].ts_local = tsc_cycles();
                count++;
            }
        }
    }
    *n = count;
    return 0;
}

// =============================================================================
// Cancel Order
// =============================================================================

int BybitAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return -1;
    uint64_t ts = timer::wall_ms();
    json body; body["category"] = "spot"; body["orderId"] = order_id;
    std::string body_str = body.dump();
    auto headers = auth_headers(ts, body_str);
    HttpResponse resp;
    if (http_post((state_.rest_url + "/v5/order/cancel").c_str(), headers, body_str.c_str(), resp) != 0)
        return -1;

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    int64_t ret_code = -1;
    (void)doc["retCode"].get_int64().get(ret_code);
    return ret_code == 0 ? 0 : -1;
}

// =============================================================================
// Open Orders
// =============================================================================

int BybitAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);
    uint64_t ts = timer::wall_ms();
    std::string params = "category=spot";
    auto headers = auth_headers(ts, params);
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get((state_.rest_url + "/v5/order/realtime?" + params).c_str(), headers, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) return rest_helpers::clear_count_and_fail(n);

    int64_t ret_code = -1;
    (void)doc["retCode"].get_int64().get(ret_code);
    if (ret_code != 0) return rest_helpers::clear_count_and_fail(n);

    simdjson::dom::element result;
    if (doc["result"].get(result)) return rest_helpers::clear_count_and_fail(n);
    simdjson::dom::array list;
    if (result["list"].get_array().get(list)) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (simdjson::dom::element o : list) {
        if (count >= max) break;
        out[count].venue_id = state_.venue_id;

        std::string_view sv;
        if (!o["orderId"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].order_id, std::string(sv));
        if (!o["symbol"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].symbol, std::string(sv));
        if (!o["side"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].side, sv == "Buy" ? "buy" : "sell");
        if (!o["price"].get_string().get(sv)) fast_parse::parse_double(sv, out[count].price);
        if (!o["qty"].get_string().get(sv)) fast_parse::parse_double(sv, out[count].size);
        if (!o["cumExecQty"].get_string().get(sv)) fast_parse::parse_double(sv, out[count].filled);
        out[count].ts_local = tsc_cycles();
        count++;
    }
    *n = count;
    return 0;
}

// =============================================================================
// Subscribe/Unsubscribe
// =============================================================================

int BybitAdapter::subscribe_impl(const char** symbols, size_t n, int ch) {
    if (!state_.running.load() || !state_.ws_client) return -1;
    std::vector<std::string> args;
    for (size_t i = 0; i < n; ++i) {
        std::string bb_sym = symbol_to_venue(symbols[i]);
        if (ch & CHANNEL_QUOTES) args.push_back("tickers." + bb_sym);
        if (ch & CHANNEL_TRADES) args.push_back("publicTrade." + bb_sym);
        if (ch & CHANNEL_DEPTH) args.push_back("orderbook.50." + bb_sym);  // 50 levels
    }
    if (args.empty()) return 0;
    const size_t kMaxArgsPerMsg = 50;
    bool ok = true;
    for (size_t i = 0; i < args.size(); i += kMaxArgsPerMsg) {
        size_t end = i + kMaxArgsPerMsg;
        if (end > args.size()) end = args.size();
        json msg;
        msg["op"] = "subscribe";
        msg["args"] = std::vector<std::string>(args.begin() + i, args.begin() + end);
        ok = state_.ws_client->send(msg.dump()) && ok;
    }
    return ok ? 0 : -1;
}

int BybitAdapter::unsubscribe_impl(const char** symbols, size_t n, int ch) {
    if (!state_.running.load() || !state_.ws_client) return -1;
    std::vector<std::string> args;
    for (size_t i = 0; i < n; ++i) {
        std::string bb_sym = symbol_to_venue(symbols[i]);
        if (ch & CHANNEL_QUOTES) args.push_back("tickers." + bb_sym);
        if (ch & CHANNEL_TRADES) args.push_back("publicTrade." + bb_sym);
        if (ch & CHANNEL_DEPTH) args.push_back("orderbook.50." + bb_sym);  // 50 levels
    }
    if (args.empty()) return 0;
    const size_t kMaxArgsPerMsg = 50;
    bool ok = true;
    for (size_t i = 0; i < args.size(); i += kMaxArgsPerMsg) {
        size_t end = i + kMaxArgsPerMsg;
        if (end > args.size()) end = args.size();
        json msg;
        msg["op"] = "unsubscribe";
        msg["args"] = std::vector<std::string>(args.begin() + i, args.begin() + end);
        ok = state_.ws_client->send(msg.dump()) && ok;
    }
    return ok ? 0 : -1;
}

int BybitAdapter::subscribe_all_impl(const char*, int) { return -1; }

} // namespace adapter
