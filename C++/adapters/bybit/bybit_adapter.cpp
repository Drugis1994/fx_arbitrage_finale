// bybit_adapter.cpp - Bybit V5 adapter implementation (~450 lines, down from 1537)

#include "bybit_adapter.h"
#include "../common/base_adapter_impl.h"
#include "../common/http_client.h"
#include "../common/http_helpers.h"
#include "../common/json_helpers.h"
#include "../common/rest_helpers.h"
#include "../common/fast_parser.h"
#include "../common/fast_format.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "./bybit_in_ws.h"
#include <nlohmann/json.hpp>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {

DEFINE_ADAPTER_TRAMPOLINES(BybitAdapter, bybit)

// Thread-local parsers: Use fast_json::get_parser() and fast_json::get_dom_parser() from fast_parser.h

void BybitAdapter::init_extra_state(const venue_config_t* /*cfg*/) {
    recv_window_ = 5000;
}

void BybitAdapter::configure_ws_client(WsClientAsync& client) {
    client.set_app_ping_payload(R"({"op":"ping"})");
}

std::string BybitAdapter::sign_request(uint64_t timestamp, const std::string& params) {
    // Use stack buffer instead of std::to_string() allocations
    char prehash_buf[512];
    auto prehash = fast_fmt::build_prehash(prehash_buf, sizeof(prehash_buf),
                                           timestamp, state_.api_key,
                                           recv_window_, params);
    return auth::hmac_sha256_hex(state_.api_secret, std::string(prehash));
}

std::vector<std::string> BybitAdapter::auth_headers(uint64_t timestamp, const std::string& params) {
    // Use thread-local header builder to minimize allocations
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("X-BAPI-API-KEY", state_.api_key.c_str());
    hb.add("X-BAPI-SIGN", sign_request(timestamp, params).c_str());
    hb.add_literal("X-BAPI-SIGN-TYPE: 2");
    hb.add("X-BAPI-TIMESTAMP", fast_fmt::u64(timestamp));
    hb.add("X-BAPI-RECV-WINDOW", fast_fmt::u64(recv_window_));
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

std::string BybitAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    std::vector<std::string> args;

    for (const auto& sym : symbols) {
        std::string bb_sym = symbol_to_venue(sym);
        if (channels & CHANNEL_QUOTES) args.push_back("tickers." + bb_sym);
        if (channels & CHANNEL_TRADES) args.push_back("publicTrade." + bb_sym);
        if (channels & CHANNEL_DEPTH) args.push_back("orderbook.50." + bb_sym);  // 50 levels instead of 1
    }
    if (args.empty()) return "";

    const size_t kMaxArgsPerMsg = 50;  // Bybit supports 50+ topics per subscribe message
    std::string result;
    for (size_t i = 0; i < args.size(); i += kMaxArgsPerMsg) {
        size_t end = i + kMaxArgsPerMsg;
        if (end > args.size()) end = args.size();
        json sub_msg;
        sub_msg["op"] = "subscribe";
        sub_msg["args"] = std::vector<std::string>(args.begin() + i, args.begin() + end);
        if (!result.empty()) result += '\n';
        result += sub_msg.dump();
    }
    return result;
}

void BybitAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;
    sleep_backoff();

    std::string url = state_.rest_url + "/v5/market/instruments-info?category=spot";
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp, 200,
                                          [this]{ backoff_on_429(); })) {
        return;
    }
    decay_backoff();

    auto j = json_helpers::try_parse_logged(resp.body, "bybit", "metadata");
    if (!j) return;
    if ((*j)["retCode"].get<int>() != 0) return;

    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) wanted.insert(symbol_to_venue(sym));

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (const auto& item : (*j)["result"]["list"]) {
        std::string sym = item["symbol"].get<std::string>();
        if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

        CommonState::InstrumentMeta m;
        if (item.contains("lotSizeFilter")) {
            auto& f = item["lotSizeFilter"];
            m.min_qty = std::stod(f["minOrderQty"].get<std::string>());
            m.max_qty = std::stod(f["maxOrderQty"].get<std::string>());
            m.lot_step = std::stod(f["basePrecision"].get<std::string>());
        }
        if (item.contains("priceFilter"))
            m.price_tick = std::stod(item["priceFilter"]["tickSize"].get<std::string>());
        state_.meta[sym] = m;
    }
    log_event("bybit", "metadata_loaded", "n=%zu", state_.meta.size());
}

void BybitAdapter::load_trading_fees() {
    if (state_.api_key.empty()) {
        log_warn("bybit", "no_api_keys", "cannot fetch real fees without API credentials");
        return;
    }
    if (!rest_allow()) return;
    sleep_backoff();

    uint64_t ts = timer::wall_ms();
    std::string params = "category=spot";
    std::string url = state_.rest_url + "/v5/account/fee-rate?" + params;
    auto headers = auth_headers(ts, params);

    HttpResponse resp;
    int ret = http_get(url.c_str(), headers, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        log_event("bybit", "fees_error", "HTTP %ld: %s", resp.status, resp.body.substr(0, 200).c_str());
        return;
    }
    decay_backoff();

    auto j = json_helpers::try_parse_logged(resp.body, "bybit", "fees");
    if (!j) return;

    int ret_code = (*j)["retCode"].get<int>();
    if (ret_code != 0) {
        std::string msg = j->contains("retMsg") ? (*j)["retMsg"].get<std::string>() : "unknown";
        log_event("bybit", "fees_error", "retCode=%d msg=%s", ret_code, msg.c_str());
        return;
    }
    if ((*j)["result"].contains("list") && !(*j)["result"]["list"].empty()) {
        auto& item = (*j)["result"]["list"][0];
        state_.taker_fee_bps = std::stod(item["takerFeeRate"].get<std::string>()) * BPS_SCALE;
        state_.maker_fee_bps = std::stod(item["makerFeeRate"].get<std::string>()) * BPS_SCALE;
    }
    if (state_.taker_fee_bps > 0.0) {
        log_event("bybit", "fees_loaded", "taker=%.2f maker=%.2f bps (from API)",
                  state_.taker_fee_bps, state_.maker_fee_bps);
    } else {
        log_warn("bybit", "zero_fees", "API returned 0 fees");
    }
}

int64_t BybitAdapter::fetch_server_time_ms() {
    std::string url = state_.rest_url + "/v5/market/time";
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp, 200)) return 0;

    auto result = json_helpers::try_parse(resp.body);
    if (!result) return 0;
    if ((*result)["retCode"].get<int>() == 0 && (*result)["result"].contains("timeSecond"))
        return std::stoull((*result)["result"]["timeSecond"].get<std::string>()) * 1000ULL;
    return 0;
}

void BybitAdapter::handle_ws_message(std::string_view msg) {
    BybitWsIn::handle_message(*this, msg);
}

// Parse WS API fill response
bool BybitAdapter::parse_ws_fill(const std::string& response, const std::string& bb_sym,
                                  const char* side, venue_fill_t* out) {
    auto j = json_helpers::try_parse(response);
    if (!j) return false;

    // ByBit WS response: {"reqId":"...", "retCode": 0, "result":{"orderId":"...", ...}}
    if (!j->contains("retCode") || (*j)["retCode"].get<int>() != 0) return false;
    if (!j->contains("result")) return false;

    auto& result = (*j)["result"];
    out->venue_id = state_.venue_id;
    if (result.contains("orderId")) {
        rest_helpers::safe_strcpy(out->order_id, result["orderId"].get<std::string>());
    }
    rest_helpers::safe_strcpy(out->symbol, bb_sym);
    rest_helpers::safe_strcpy(out->side, side);
    if (result.contains("qty")) {
        out->size = std::stod(result["qty"].get<std::string>());
    }
    if (result.contains("avgPrice") && !result["avgPrice"].get<std::string>().empty()) {
        out->price = std::stod(result["avgPrice"].get<std::string>());
    }
    out->ts_local = timer::mono_ns();
    return true;
}

// REST fallback for market orders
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
    out->ts_local = timer::mono_ns();
    return 0;
}

// REST Trading
int BybitAdapter::place_market_impl(const char* symbol, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000)) { emit_error("order rejected: stale feed"); return -1; }
    if (!check_drift(5000)) { emit_error("order rejected: clock drift"); return -1; }
    if (!rest_allow()) { emit_error("order rejected: rate limit"); return -1; }
    sleep_backoff();

    std::string bb_sym = symbol_to_venue(symbol);
    double adj_qty = size, ref_price = 0.0;
    {
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        auto it = state_.books.find(bb_sym);
        if (it != state_.books.end() && it->second && it->second->is_ready()) {
            const auto& book = it->second->front();
            if (strcmp(side, "buy") == 0 && !book.asks.empty())
                ref_price = book.asks.begin()->first;
            else if (!book.bids.empty())
                ref_price = book.bids.begin()->first;
        }
    }
    if (!validate_order(bb_sym, size, ref_price, &adj_qty)) {
        emit_error("order rejected: validation failed");
        return -1;
    }

    // Map side to ByBit format ("Buy"/"Sell")
    const char* bb_side = (strcmp(side, "buy") == 0) ? "Buy" : "Sell";

    // Try WebSocket API first for lower latency
    if (ws_out_enabled_.load() && ws_out_ && ws_out_->is_connected()) {
        std::promise<std::pair<bool, std::string>> promise;
        auto future = promise.get_future();

        ws_out_->place_market_order(bb_sym, bb_side, adj_qty,
            [&promise](bool success, const std::string& response) {
                promise.set_value({success, response});
            });

        // Wait up to 5 seconds for WS response
        if (future.wait_for(std::chrono::seconds(5)) == std::future_status::ready) {
            auto [success, response] = future.get();
            if (success && parse_ws_fill(response, bb_sym, side, out)) {
                ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                log_event("bybit", "ws_order_ack", "id=%s", out->order_id);
                return 0;
            }
        }
        // WS failed or timed out, fall back to REST
        ws_orders_fallback_.fetch_add(1, std::memory_order_relaxed);
        log_event("bybit", "ws_order_fallback", "falling back to REST");
    }

    // REST fallback
    return place_market_rest(bb_sym, side, adj_qty, out);
}

int BybitAdapter::place_limit_impl(const char* symbol, const char* side, double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000) || !check_drift(5000) || !rest_allow()) return -1;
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
    out->ts_local = timer::mono_ns();
    return 0;
}

int BybitAdapter::place_ioc_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000)) { emit_error("ioc rejected: stale feed"); return -1; }
    if (!check_drift(5000)) { emit_error("ioc rejected: clock drift"); return -1; }
    if (!rest_allow()) { emit_error("ioc rejected: rate limit"); return -1; }
    sleep_backoff();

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
    jb.add_string_literal("side", (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "Buy" : "Sell");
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
    out->ts_local = timer::mono_ns();

    log_event("bybit", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              bb_sym.c_str(), side, adj_qty, price);
    return 0;
}

int BybitAdapter::place_fok_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000)) { emit_error("fok rejected: stale feed"); return -1; }
    if (!check_drift(5000)) { emit_error("fok rejected: clock drift"); return -1; }
    if (!rest_allow()) { emit_error("fok rejected: rate limit"); return -1; }
    sleep_backoff();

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
    jb.add_string_literal("side", (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "Buy" : "Sell");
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
    out->ts_local = timer::mono_ns();

    log_event("bybit", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              bb_sym.c_str(), side, adj_qty, price);
    return 0;
}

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

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_count_and_fail(n);
    if ((*j)["retCode"].get<int>() != 0) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (auto& acc : (*j)["result"]["list"]) {
        if (!acc.contains("coin")) continue;
        for (auto& coin : acc["coin"]) {
            if (count >= max) break;
            double free = std::stod(coin["walletBalance"].get<std::string>());
            if (free > 0.0) {
                out[count].venue_id = state_.venue_id;
                rest_helpers::safe_strcpy(out[count].currency, coin["coin"].get<std::string>());
                out[count].free = free;
                out[count].total = free;
                out[count].ts_local = timer::mono_ns();
                count++;
            }
        }
    }
    *n = count;
    return 0;
}

// get_balance_impl: Uses default from BaseAdapter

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
    try { return json::parse(resp.body)["retCode"].get<int>() == 0 ? 0 : -1; }
    catch (...) { return -1; }
}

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

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_count_and_fail(n);
    if ((*j)["retCode"].get<int>() != 0) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (auto& o : (*j)["result"]["list"]) {
        if (count >= max) break;
        out[count].venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out[count].order_id, o["orderId"].get<std::string>());
        rest_helpers::safe_strcpy(out[count].symbol, o["symbol"].get<std::string>());
        rest_helpers::safe_strcpy(out[count].side, o["side"].get<std::string>() == "Buy" ? "buy" : "sell");
        out[count].price = std::stod(o["price"].get<std::string>());
        out[count].size = std::stod(o["qty"].get<std::string>());
        out[count].filled = std::stod(o["cumExecQty"].get<std::string>());
        out[count].ts_local = timer::mono_ns();
        count++;
    }
    *n = count;
    return 0;
}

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

// =============================================================================
// Async Order Implementation (True non-blocking via WS API)
// =============================================================================

struct BybitAsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    std::string bb_sym;
    std::string side;
};

async_order_t* BybitAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                      double size, on_async_order_cb cb, void* user) {
    if (!ws_out_enabled_.load() || !ws_out_ || !ws_out_->is_connected()) {
        log_event("bybit", "async_market", "WS API not available");
        return nullptr;
    }

    if (feed_stale(5000)) {
        emit_error("async order rejected: stale feed");
        return nullptr;
    }

    std::string bb_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bb_sym, size, 0.0, &adj_qty)) {
        emit_error("async order rejected: validation failed");
        return nullptr;
    }

    static std::atomic<uint64_t> s_order_id{1};
    // Use object pool (falls back to heap if exhausted)
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

    auto* ctx = new BybitAsyncOrderContext{order, cb, user, bb_sym, side};

    const char* bb_side = (strcmp(side, "buy") == 0) ? "Buy" : "Sell";
    ws_out_->place_market_order(bb_sym, bb_side, adj_qty,
        [this, ctx](bool success, const std::string& response) {
            const int64_t ts_local = timer::mono_ns();
            ctx->order->complete_time_ns = ts_local;

            char client_id[32];
            snprintf(client_id, sizeof(client_id), "%llu", (unsigned long long)ctx->order->id);

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_ns_local = ts_local;
            ev.client_order_id = client_id;
            ev.symbol = ctx->bb_sym;
            ev.side = (ctx->side.size() > 0 && (ctx->side[0] == 'b' || ctx->side[0] == 'B')) ? 1 :
                      (ctx->side.size() > 0 && (ctx->side[0] == 's' || ctx->side[0] == 'S')) ? -1 : 0;

            bool have_fill = false;
            if (success && parse_ws_fill(response, ctx->bb_sym, ctx->side.c_str(), &ctx->order->fill)) {
                if (ctx->order->fill.order_id[0]) {
                    ev.venue_order_id = ctx->order->fill.order_id;
                }
                have_fill = (ctx->order->fill.size > 0.0 && ctx->order->fill.price > 0.0);
                if (have_fill) {
                    async_order_status_update(ctx->order, ASYNC_ORDER_FILLED);
                    ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                    ev.type = OrderEventType::FILLED;
                    ev.filled_qty = ctx->order->fill.size;
                    ev.avg_price = ctx->order->fill.price;
                    ev.last_fill_qty = ctx->order->fill.size;
                    ev.last_fill_price = ctx->order->fill.price;
                    ev.cumulative_quote = ctx->order->fill.size * ctx->order->fill.price;
                } else {
                    ev.type = OrderEventType::ACKED;
                }
            } else {
                ctx->order->error_msg = "Bybit WS order failed";
                async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                ev.type = OrderEventType::REJECTED;
                ev.error_code = -1;
            }

            queue_order_event(ev);

            if (ctx->callback && async_order_status_load(ctx->order) != ASYNC_ORDER_PENDING) {
                ctx->callback(ctx->order, ctx->user);
            }
            delete ctx;
        });

    return order;
}

async_order_t* BybitAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                   double size, double price,
                                                   on_async_order_cb cb, void* user) {
    log_event("bybit", "ioc_async", "NOT IMPLEMENTED");
    (void)symbol; (void)side; (void)size; (void)price; (void)cb; (void)user;
    return nullptr;
}

void BybitAdapter::init_ws_order_api() {
    if (!state_.api_key.empty() && !state_.api_secret.empty() && state_.ioc) {
        log_info("bybit", "ws_out_init", "initializing WebSocket Order API");
        ws_out_ = std::make_unique<BybitWsOut>(
            state_.api_key,
            state_.api_secret
        );
        ws_out_->start();
        ws_out_enabled_.store(true, std::memory_order_relaxed);
    }
}

void BybitAdapter::on_disconnect() {
    if (ws_out_) {
        ws_out_->stop();
        ws_out_.reset();
    }
    ws_out_enabled_.store(false, std::memory_order_relaxed);
}

} // namespace adapter

venue_stream_t* bybit_stream_create(const venue_config_t* cfg) {
    using namespace adapter;
    auto* stream = create_adapter_stream<BybitAdapter>(cfg, "bybit");
    WIRE_ADAPTER_INTERFACE(stream, BybitAdapter, bybit);

    // Initialize WebSocket Order API if credentials are present
    auto* adapter = static_cast<BybitAdapter*>(stream->state);
    adapter->init_ws_order_api();

    return stream;
}
