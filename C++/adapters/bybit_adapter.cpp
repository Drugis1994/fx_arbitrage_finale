// bybit_adapter.cpp - Bybit V5 adapter implementation (~450 lines, down from 1537)

#include "bybit_adapter.h"
#include "common/base_adapter_impl.h"
#include "common/http_client.h"
#include "common/fast_parser.h"
#include "../core/logger.h"
#include "../core/timer.h"
#include "../core/units.h"
#include <nlohmann/json.hpp>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {

DEFINE_ADAPTER_TRAMPOLINES(BybitAdapter, bybit)

static ondemand::parser& get_parser() {
    thread_local ondemand::parser parser;
    return parser;
}

static dom::parser& get_dom_parser() {
    thread_local dom::parser parser;
    return parser;
}

void BybitAdapter::init_extra_state(const venue_config_t* /*cfg*/) {
    recv_window_ = 5000;
}

void BybitAdapter::configure_ws_client(WsClientAsync& client) {
    client.set_app_ping_payload(R"({"op":"ping"})");
}

std::string BybitAdapter::sign_request(uint64_t timestamp, const std::string& params) {
    std::string prehash = std::to_string(timestamp) + state_.api_key +
                          std::to_string(recv_window_) + params;
    return auth::hmac_sha256_hex(state_.api_secret, prehash);
}

std::vector<std::string> BybitAdapter::auth_headers(uint64_t timestamp, const std::string& params) {
    return {
        "X-BAPI-API-KEY: " + state_.api_key,
        "X-BAPI-SIGN: " + sign_request(timestamp, params),
        "X-BAPI-SIGN-TYPE: 2",
        "X-BAPI-TIMESTAMP: " + std::to_string(timestamp),
        "X-BAPI-RECV-WINDOW: " + std::to_string(recv_window_),
        "Content-Type: application/json"
    };
}

std::string BybitAdapter::build_ws_url(const std::vector<std::string>& /*symbols*/, int /*channels*/) {
    return state_.ws_url;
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

    const size_t kMaxArgsPerMsg = 10;  // Bybit limits topics per subscribe message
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
    if (http_get(url.c_str(), {}, resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return;
    }
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j["retCode"].get<int>() != 0) return;

        std::unordered_set<std::string> wanted;
        for (const auto& sym : symbols) wanted.insert(symbol_to_venue(sym));

        std::lock_guard<std::mutex> lock(state_.meta_mtx);
        for (const auto& item : j["result"]["list"]) {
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
    } catch (const std::exception& e) {
        log_event("bybit", "metadata_error", "%s", e.what());
    }
}

void BybitAdapter::load_trading_fees() {
    if (state_.api_key.empty()) {
        fprintf(stderr, "⚠️  BYBIT: No API keys - cannot fetch real fees!\n");
        return;
    }
    if (!rest_allow()) return;
    sleep_backoff();

    uint64_t ts = timer::wall_ms();
    std::string params = "category=spot";
    std::string url = state_.rest_url + "/v5/account/fee-rate?" + params;
    auto headers = auth_headers(ts, params);

    HttpResponse resp;
    if (http_get(url.c_str(), headers, resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        log_event("bybit", "fees_error", "HTTP %d: %s", resp.status, resp.body.substr(0, 200).c_str());
        return;
    }
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        int ret_code = j["retCode"].get<int>();
        if (ret_code != 0) {
            std::string msg = j.contains("retMsg") ? j["retMsg"].get<std::string>() : "unknown";
            log_event("bybit", "fees_error", "retCode=%d msg=%s", ret_code, msg.c_str());
            return;
        }
        if (j["result"].contains("list") && !j["result"]["list"].empty()) {
            auto& item = j["result"]["list"][0];
            state_.taker_fee_bps = std::stod(item["takerFeeRate"].get<std::string>()) * BPS_SCALE;
            state_.maker_fee_bps = std::stod(item["makerFeeRate"].get<std::string>()) * BPS_SCALE;
        }
        if (state_.taker_fee_bps > 0.0) {
            log_event("bybit", "fees_loaded", "taker=%.2f maker=%.2f bps (from API)",
                      state_.taker_fee_bps, state_.maker_fee_bps);
        } else {
            fprintf(stderr, "⚠️  BYBIT: API returned 0 fees!\n");
        }
    } catch (const std::exception& e) {
        log_event("bybit", "fees_error", "parse: %s", e.what());
    }
}

int64_t BybitAdapter::fetch_server_time_ms() {
    std::string url = state_.rest_url + "/v5/market/time";
    HttpResponse resp;
    if (http_get(url.c_str(), {}, resp) != 0 || resp.status != 200) return 0;

    try {
        auto j = json::parse(resp.body);
        if (j["retCode"].get<int>() == 0 && j["result"].contains("timeSecond"))
            return std::stoull(j["result"]["timeSecond"].get<std::string>()) * 1000ULL;
    } catch (...) {}
    return 0;
}

void BybitAdapter::handle_ws_message(std::string_view msg) {
    record_activity();

    if (state_.cb_message) {
        std::string msg_copy(msg);
        state_.cb_message(state_.venue_id, msg_copy.c_str(), state_.cb_message_user);
    }

    auto& parser = get_parser();
    padded_string padded(msg.data(), msg.size());
    auto doc_result = parser.iterate(padded);
    if (doc_result.error()) return;
    auto doc = std::move(doc_result).value_unsafe();

    // Control messages
    auto op_result = doc["op"];
    if (!op_result.error()) {
        auto op_str = op_result.get_string();
        if (!op_str.error() && op_str.value_unsafe() == "pong") return;
    }

    auto topic_result = doc["topic"];
    if (topic_result.error()) return;
    std::string_view topic = topic_result.get_string().value_unsafe();

    size_t last_dot = topic.rfind('.');
    if (last_dot == std::string_view::npos) return;
    std::string_view sym_sv = topic.substr(last_dot + 1);

    const auto* entry = state_.sym_cache.lookup(sym_sv);
    int32_t inst_id = entry ? entry->instrument_id : -1;

    bool is_snapshot = false;
    auto type_result = doc["type"];
    if (!type_result.error()) {
        auto type_str = type_result.get_string();
        if (!type_str.error()) is_snapshot = (type_str.value_unsafe() == "snapshot");
    }

    auto data_result = doc["data"];
    if (data_result.error()) return;

    // Orderbook
    if (topic.rfind("orderbook.", 0) == 0) {
        auto data = data_result.get_object();
        if (data.error()) return;
        auto data_obj = data.value_unsafe();

        std::string sym(sym_sv);
        venue_quote_t quote{};
        bool emit_quote = false;

        {
            std::lock_guard<std::mutex> lock(state_.books_mtx);
            auto& book = state_.books[sym];
            if (is_snapshot) { book.bids.clear(); book.asks.clear(); }

            auto b_arr = data_obj["b"].get_array();
            if (!b_arr.error()) {
                for (auto lvl : b_arr.value_unsafe()) {
                    auto arr = lvl.get_array().value_unsafe();
                    auto it = arr.begin();
                    double px = 0.0, qty = 0.0;
                    fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), px); ++it;
                    fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), qty);
                    if (is_snapshot) { if (qty > 0.0) book.bids[px] = qty; }
                    else { if (qty == 0.0) book.bids.erase(px); else book.bids[px] = qty; }
                }
            }

            auto a_arr = data_obj["a"].get_array();
            if (!a_arr.error()) {
                for (auto lvl : a_arr.value_unsafe()) {
                    auto arr = lvl.get_array().value_unsafe();
                    auto it = arr.begin();
                    double px = 0.0, qty = 0.0;
                    fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), px); ++it;
                    fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), qty);
                    if (is_snapshot) { if (qty > 0.0) book.asks[px] = qty; }
                    else { if (qty == 0.0) book.asks.erase(px); else book.asks[px] = qty; }
                }
            }

            if (is_snapshot) book.ready = true;

            if (state_.cb_quote && book.ready && !book.bids.empty() && !book.asks.empty()) {
                quote.venue_id = state_.venue_id;
                quote.instrument_id = inst_id;
                if (entry) {
                    std::memcpy(quote.symbol, entry->venue_sym, entry->venue_sym_len + 1);
                    std::memcpy(quote.canonical, entry->canonical, entry->canonical_len + 1);
                } else {
                    strncpy(quote.symbol, sym.c_str(), sizeof(quote.symbol) - 1);
                    strncpy(quote.canonical, symbol_from_venue(sym).c_str(), sizeof(quote.canonical) - 1);
                }
                quote.bid = book.bids.begin()->first;
                quote.bid_size = book.bids.begin()->second;
                quote.ask = book.asks.begin()->first;
                quote.ask_size = book.asks.begin()->second;
                quote.ts_local = timer::mono_ns();
                fill_quote_indices(quote, entry);
                emit_quote = true;
            }
        }

        if (emit_quote) state_.cb_quote(&quote, state_.cb_quote_user);
    }
    // Tickers
    else if (topic.rfind("tickers.", 0) == 0 && state_.cb_quote) {
        auto data = data_result.get_object();
        if (data.error()) return;
        auto data_obj = data.value_unsafe();

        venue_quote_t quote{};
        quote.venue_id = state_.venue_id;
        quote.instrument_id = inst_id;
        if (entry) {
            std::memcpy(quote.symbol, entry->venue_sym, entry->venue_sym_len + 1);
            std::memcpy(quote.canonical, entry->canonical, entry->canonical_len + 1);
        } else {
            fast_parse::copy_to_buffer(sym_sv, quote.symbol, sizeof(quote.symbol));
            strncpy(quote.canonical, symbol_from_venue(std::string(sym_sv)).c_str(), sizeof(quote.canonical) - 1);
        }
        fill_quote_indices(quote, entry);
        fast_parse::parse_double(data_obj["bid1Price"].get_string().value_unsafe(), quote.bid);
        fast_parse::parse_double(data_obj["bid1Size"].get_string().value_unsafe(), quote.bid_size);
        fast_parse::parse_double(data_obj["ask1Price"].get_string().value_unsafe(), quote.ask);
        fast_parse::parse_double(data_obj["ask1Size"].get_string().value_unsafe(), quote.ask_size);
        quote.ts_local = timer::mono_ns();
        state_.cb_quote(&quote, state_.cb_quote_user);
    }
    // Trades
    else if (topic.rfind("publicTrade.", 0) == 0 && state_.cb_trade) {
        auto data_arr = data_result.get_array();
        if (data_arr.error()) return;

        for (auto trade_elem : data_arr.value_unsafe()) {
            auto td = trade_elem.get_object().value_unsafe();
            venue_trade_t trade{};
            trade.venue_id = state_.venue_id;
            trade.instrument_id = inst_id;
            if (entry) {
                std::memcpy(trade.symbol, entry->venue_sym, entry->venue_sym_len + 1);
                std::memcpy(trade.canonical, entry->canonical, entry->canonical_len + 1);
            } else {
                fast_parse::copy_to_buffer(sym_sv, trade.symbol, sizeof(trade.symbol));
                strncpy(trade.canonical, symbol_from_venue(std::string(sym_sv)).c_str(), sizeof(trade.canonical) - 1);
            }
            fast_parse::parse_double(td["p"].get_string().value_unsafe(), trade.price);
            fast_parse::parse_double(td["v"].get_string().value_unsafe(), trade.size);
            trade.is_buy = (td["S"].get_string().value_unsafe() == "Buy") ? 1 : 0;
            trade.ts_local = timer::mono_ns();
            state_.cb_trade(&trade, state_.cb_trade_user);
        }
    }
}

// Parse WS API fill response
bool BybitAdapter::parse_ws_fill(const std::string& response, const std::string& bb_sym,
                                  const char* side, venue_fill_t* out) {
    try {
        auto j = json::parse(response);
        // ByBit WS response: {"reqId":"...", "retCode": 0, "result":{"orderId":"...", ...}}
        if (!j.contains("retCode") || j["retCode"].get<int>() != 0) return false;
        if (!j.contains("result")) return false;

        auto& result = j["result"];
        out->venue_id = state_.venue_id;
        if (result.contains("orderId")) {
            strncpy(out->order_id, result["orderId"].get<std::string>().c_str(), sizeof(out->order_id) - 1);
        }
        strncpy(out->symbol, bb_sym.c_str(), sizeof(out->symbol) - 1);
        strncpy(out->side, side, sizeof(out->side) - 1);
        if (result.contains("qty")) {
            out->size = std::stod(result["qty"].get<std::string>());
        }
        if (result.contains("avgPrice") && !result["avgPrice"].get<std::string>().empty()) {
            out->price = std::stod(result["avgPrice"].get<std::string>());
        }
        out->ts_local = timer::mono_ns();
        return true;
    } catch (...) {
        return false;
    }
}

// REST fallback for market orders
int BybitAdapter::place_market_rest(const std::string& bb_sym, const char* side, double qty, venue_fill_t* out) {
    uint64_t ts = server_time_ms();
    json body;
    body["category"] = "spot";
    body["symbol"] = bb_sym;
    body["side"] = (strcmp(side, "buy") == 0) ? "Buy" : "Sell";
    body["orderType"] = "Market";
    body["qty"] = std::to_string(qty);
    body["timeInForce"] = "IOC";

    std::string body_str = body.dump();
    auto headers = auth_headers(ts, body_str);
    std::string url = state_.rest_url + "/v5/order/create";

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str.c_str(), resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = get_dom_parser();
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
    strncpy(out->symbol, bb_sym.c_str(), sizeof(out->symbol) - 1);
    strncpy(out->side, side, sizeof(out->side) - 1);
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
        if (it != state_.books.end() && it->second.ready) {
            if (strcmp(side, "buy") == 0 && !it->second.asks.empty())
                ref_price = it->second.asks.begin()->first;
            else if (!it->second.bids.empty())
                ref_price = it->second.bids.begin()->first;
        }
    }
    if (!validate_order(bb_sym, size, ref_price, &adj_qty)) {
        emit_error("order rejected: validation failed");
        return -1;
    }

    // Map side to ByBit format ("Buy"/"Sell")
    const char* bb_side = (strcmp(side, "buy") == 0) ? "Buy" : "Sell";

    // Try WebSocket API first for lower latency
    if (ws_api_enabled_.load() && ws_api_ && ws_api_->is_connected()) {
        std::promise<std::pair<bool, std::string>> promise;
        auto future = promise.get_future();

        ws_api_->place_market_order(bb_sym, bb_side, adj_qty,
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
    json body;
    body["category"] = "spot";
    body["symbol"] = bb_sym;
    body["side"] = (strcmp(side, "buy") == 0) ? "Buy" : "Sell";
    body["orderType"] = "Limit";
    body["qty"] = std::to_string(adj_qty);
    body["price"] = std::to_string(price);
    body["timeInForce"] = "GTC";

    std::string body_str = body.dump();
    auto headers = auth_headers(ts, body_str);
    std::string url = state_.rest_url + "/v5/order/create";

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str.c_str(), resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = get_dom_parser();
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
    strncpy(out->symbol, bb_sym.c_str(), sizeof(out->symbol) - 1);
    strncpy(out->side, side, sizeof(out->side) - 1);
    strncpy(out->type, "limit", sizeof(out->type) - 1);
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
    json body;
    body["category"] = "spot";
    body["symbol"] = bb_sym;
    body["side"] = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "Buy" : "Sell";
    body["orderType"] = "Limit";
    body["qty"] = std::to_string(adj_qty);
    body["price"] = std::to_string(price);
    body["timeInForce"] = "IOC";

    std::string body_str = body.dump();
    auto headers = auth_headers(ts, body_str);
    std::string url = state_.rest_url + "/v5/order/create";

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str.c_str(), resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        log_event("bybit", "place_ioc_failed", "status=%ld", resp.status);
        return -1;
    }
    decay_backoff();

    auto& parser = get_dom_parser();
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
    strncpy(out->symbol, bb_sym.c_str(), sizeof(out->symbol) - 1);
    strncpy(out->side, side, sizeof(out->side) - 1);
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
    json body;
    body["category"] = "spot";
    body["symbol"] = bb_sym;
    body["side"] = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "Buy" : "Sell";
    body["orderType"] = "Limit";
    body["qty"] = std::to_string(adj_qty);
    body["price"] = std::to_string(price);
    body["timeInForce"] = "FOK";

    std::string body_str = body.dump();
    auto headers = auth_headers(ts, body_str);
    std::string url = state_.rest_url + "/v5/order/create";

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str.c_str(), resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        log_event("bybit", "place_fok_failed", "status=%ld", resp.status);
        return -1;
    }
    decay_backoff();

    auto& parser = get_dom_parser();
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
    strncpy(out->symbol, bb_sym.c_str(), sizeof(out->symbol) - 1);
    strncpy(out->side, side, sizeof(out->side) - 1);
    out->price = price;
    out->size = adj_qty;  // FOK fills completely or not at all
    out->ts_local = timer::mono_ns();

    log_event("bybit", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              bb_sym.c_str(), side, adj_qty, price);
    return 0;
}

int BybitAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return -1;

    uint64_t ts = timer::wall_ms();
    std::string params = "accountType=UNIFIED";
    auto headers = auth_headers(ts, params);
    std::string url = state_.rest_url + "/v5/account/wallet-balance?" + params;

    HttpResponse resp;
    if (http_get(url.c_str(), headers, resp) != 0 || resp.status != 200) return -1;

    try {
        auto j = json::parse(resp.body);
        if (j["retCode"].get<int>() != 0) return -1;

        size_t count = 0;
        for (auto& acc : j["result"]["list"]) {
            if (!acc.contains("coin")) continue;
            for (auto& coin : acc["coin"]) {
                if (count >= max) break;
                double free = std::stod(coin["walletBalance"].get<std::string>());
                if (free > 0.0) {
                    out[count].venue_id = state_.venue_id;
                    strncpy(out[count].currency, coin["coin"].get<std::string>().c_str(),
                            sizeof(out[count].currency) - 1);
                    out[count].free = free;
                    out[count].total = free;
                    out[count].ts_local = timer::mono_ns();
                    count++;
                }
            }
        }
        *n = count;
        return 0;
    } catch (...) { return -1; }
}

int BybitAdapter::get_balance_impl(const char* ccy, double* free, double* locked) {
    venue_balance_t balances[100];
    size_t n = 0;
    if (get_balances_impl(balances, 100, &n) != 0) return -1;
    for (size_t i = 0; i < n; ++i) {
        if (strcmp(balances[i].currency, ccy) == 0) {
            *free = balances[i].free;
            *locked = balances[i].locked;
            return 0;
        }
    }
    *free = *locked = 0.0;
    return 0;
}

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
    if (state_.api_key.empty()) return -1;
    uint64_t ts = timer::wall_ms();
    std::string params = "category=spot";
    auto headers = auth_headers(ts, params);
    HttpResponse resp;
    if (http_get((state_.rest_url + "/v5/order/realtime?" + params).c_str(), headers, resp) != 0)
        return -1;
    try {
        auto j = json::parse(resp.body);
        if (j["retCode"].get<int>() != 0) return -1;
        size_t count = 0;
        for (auto& o : j["result"]["list"]) {
            if (count >= max) break;
            out[count].venue_id = state_.venue_id;
            strncpy(out[count].order_id, o["orderId"].get<std::string>().c_str(), sizeof(out[count].order_id) - 1);
            strncpy(out[count].symbol, o["symbol"].get<std::string>().c_str(), sizeof(out[count].symbol) - 1);
            strncpy(out[count].side, o["side"].get<std::string>() == "Buy" ? "buy" : "sell", sizeof(out[count].side) - 1);
            out[count].price = std::stod(o["price"].get<std::string>());
            out[count].size = std::stod(o["qty"].get<std::string>());
            out[count].filled = std::stod(o["cumExecQty"].get<std::string>());
            out[count].ts_local = timer::mono_ns();
            count++;
        }
        *n = count;
        return 0;
    } catch (...) { return -1; }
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
    const size_t kMaxArgsPerMsg = 10;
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
    const size_t kMaxArgsPerMsg = 10;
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
    if (!ws_api_enabled_.load() || !ws_api_ || !ws_api_->is_connected()) {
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
    async_order_t* order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    order->status = ASYNC_ORDER_PENDING;
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

    auto* ctx = new BybitAsyncOrderContext{order, cb, user, bb_sym, side};

    const char* bb_side = (strcmp(side, "buy") == 0) ? "Buy" : "Sell";
    ws_api_->place_market_order(bb_sym, bb_side, adj_qty,
        [this, ctx](bool success, const std::string& response) {
            ctx->order->complete_time_ns = timer::mono_ns();

            if (success && parse_ws_fill(response, ctx->bb_sym, ctx->side.c_str(), &ctx->order->fill)) {
                ctx->order->status = ASYNC_ORDER_FILLED;
                ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
            } else {
                ctx->order->status = ASYNC_ORDER_REJECTED;
                ctx->order->error_msg = "Bybit WS order failed";
            }

            if (ctx->callback) {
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
        fprintf(stderr, "ByBit: Initializing WebSocket Order API...\n");
        ws_api_ = std::make_unique<BybitWsApi>(
            *state_.ioc,
            state_.api_key,
            state_.api_secret
        );
        ws_api_->connect();
        ws_api_enabled_.store(true, std::memory_order_relaxed);
    }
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
