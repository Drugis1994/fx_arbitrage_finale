// okx_adapter.cpp - OKX V5 adapter implementation (~350 lines, down from 1560)

#include "okx_adapter.h"
#include "../common/base_adapter_impl.h"
#include "../common/http_client.h"
#include "../common/fast_parser.h"
#include "../common/fast_format.h"
#include "../common/auth/hmac_sha512.h"
#include "../common/json_helpers.h"
#include "../common/http_helpers.h"
#include "../common/rest_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "./okx_in_ws.h"
#include <nlohmann/json.hpp>
#include <openssl/hmac.h>
#include <chrono>
#include <iomanip>
#include <sstream>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {

DEFINE_ADAPTER_TRAMPOLINES(OkxAdapter, okx)

// Thread-local DOM parser: Use fast_json::get_dom_parser() from fast_parser.h
// base64_encode: Use auth::base64_encode from common/auth/hmac_sha512.h

static std::string hmac_sha256_b64(const std::string& key, const std::string& data) {
    unsigned char md[EVP_MAX_MD_SIZE];
    unsigned int md_len = 0;
    HMAC(EVP_sha256(), key.data(), (int)key.size(),
         (const unsigned char*)data.data(), data.size(), md, &md_len);
    return auth::base64_encode(md, md_len);
}

void OkxAdapter::configure_ws_client(WsClientAsync& client) {
    client.set_app_ping_payload("ping");
    // OKX limit: 3 requests/sec per IP for WS ops
    client.set_sub_delay_ms(400);
}

static bool parse_okx_error(const std::string& body, std::string& code, std::string& msg) {
    auto j = json_helpers::try_parse(body);
    if (!j) return false;
    if (j->contains("code"))
        code = (*j)["code"].get<std::string>();
    if (j->contains("msg"))
        msg = (*j)["msg"].get<std::string>();
    return !code.empty() || !msg.empty();
}

std::string OkxAdapter::iso_timestamp(int64_t ms) {
    int64_t ts_ms = ms;
    if (ts_ms <= 0) {
        ts_ms = static_cast<int64_t>(server_time_ms());
    }
    time_t sec = static_cast<time_t>(ts_ms / 1000);
    int milli = static_cast<int>(ts_ms % 1000);
    struct tm tm;
    gmtime_r(&sec, &tm);
    char buf[32];
    strftime(buf, sizeof(buf), "%Y-%m-%dT%H:%M:%S", &tm);
    snprintf(buf + strlen(buf), sizeof(buf) - strlen(buf), ".%03dZ", milli);
    return buf;
}

std::string OkxAdapter::sign_request(const std::string& timestamp, const std::string& method,
                                      const std::string& path, const std::string& body) {
    std::string prehash = timestamp + method + path + body;
    return hmac_sha256_b64(state_.api_secret, prehash);
}

std::vector<std::string> OkxAdapter::auth_headers(const std::string& method,
                                                   const std::string& path, const std::string& body) {
    std::string ts = iso_timestamp();
    std::string sign = sign_request(ts, method, path, body);

    // Use thread-local header builder to minimize allocations
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("OK-ACCESS-KEY", state_.api_key.c_str());
    hb.add("OK-ACCESS-SIGN", sign.c_str());
    hb.add("OK-ACCESS-TIMESTAMP", ts.c_str());
    hb.add("OK-ACCESS-PASSPHRASE", state_.api_passphrase.c_str());
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

std::string OkxAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    std::vector<json> args;

    for (const auto& sym : symbols) {
        std::string okx_sym = symbol_to_venue(sym);
        // bbo-tbt provides 10ms tick-by-tick BBO updates (vs 100ms for tickers)
        if (channels & CHANNEL_QUOTES) args.push_back({{"channel", "bbo-tbt"}, {"instId", okx_sym}});
        if (channels & CHANNEL_TRADES) args.push_back({{"channel", "trades"}, {"instId", okx_sym}});
        if (channels & CHANNEL_DEPTH) args.push_back({{"channel", "books"}, {"instId", okx_sym}});  // 400 levels instead of 5
    }
    if (args.empty()) return "";

    // OKX limits channels per subscribe message; batch for safety.
    const size_t kMaxArgsPerMsg = 100;
    std::string result;
    for (size_t i = 0; i < args.size(); i += kMaxArgsPerMsg) {
        size_t end = i + kMaxArgsPerMsg;
        if (end > args.size()) end = args.size();
        json msg;
        msg["op"] = "subscribe";
        msg["args"] = std::vector<json>(args.begin() + i, args.begin() + end);
        if (!result.empty()) result += '\n';
        result += msg.dump();
    }
    return result;
}

void OkxAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;
    sleep_backoff();

    std::string url = state_.rest_url + "/api/v5/public/instruments?instType=SPOT";
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp, 200)) return;
    decay_backoff();

    auto j = json_helpers::try_parse(resp.body);
    if (!j || (*j)["code"].get<std::string>() != "0") return;

    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) wanted.insert(symbol_to_venue(sym));

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (const auto& item : (*j)["data"]) {
        std::string sym = item["instId"].get<std::string>();
        if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

        CommonState::InstrumentMeta m;
        if (item.contains("minSz")) m.min_qty = std::stod(item["minSz"].get<std::string>());
        if (item.contains("maxLmtSz")) m.max_qty = std::stod(item["maxLmtSz"].get<std::string>());
        if (item.contains("lotSz")) m.lot_step = std::stod(item["lotSz"].get<std::string>());
        if (item.contains("tickSz")) m.price_tick = std::stod(item["tickSz"].get<std::string>());
        state_.meta[sym] = m;
    }
    log_event("okx", "metadata_loaded", "n=%zu", state_.meta.size());
}

void OkxAdapter::load_trading_fees() {
    if (state_.api_key.empty() || state_.api_secret.empty() || state_.api_passphrase.empty()) {
        log_warn("okx", "no_api_keys", "cannot fetch real fees without API credentials");
        return;
    }
    if (!rest_allow()) return;
    sleep_backoff();

    std::string path = "/api/v5/account/trade-fee?instType=SPOT";
    auto headers = auth_headers("GET", path);
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    int ret = http_get(url.c_str(), headers, resp);
    if (!http_helpers::check_http_result(ret, resp, 200)) {
        if (resp.status == 401 || resp.status == 403) {
            std::string code, msg;
            if (parse_okx_error(resp.body, code, msg)) {
                log_event("okx", "auth_error", "HTTP %ld code=%s msg=%s",
                          resp.status, code.c_str(), msg.c_str());
            } else {
                log_event("okx", "auth_error", "HTTP %ld: check API key/secret/passphrase + permissions",
                          resp.status);
            }
        } else {
            std::string code, msg;
            if (parse_okx_error(resp.body, code, msg)) {
                log_event("okx", "fees_error", "HTTP %ld code=%s msg=%s",
                          resp.status, code.c_str(), msg.c_str());
            } else {
                log_event("okx", "fees_error", "HTTP %ld: %s",
                          resp.status, resp.body.substr(0, 200).c_str());
            }
        }
        return;
    }
    decay_backoff();

    auto j = json_helpers::try_parse_logged(resp.body, "okx", "fees");
    if (!j) return;

    std::string code = (*j)["code"].get<std::string>();
    if (code != "0") {
        std::string msg = j->contains("msg") ? (*j)["msg"].get<std::string>() : "unknown";
        log_event("okx", "fees_error", "code=%s msg=%s", code.c_str(), msg.c_str());
        return;
    }
    if (!(*j)["data"].empty()) {
        auto& item = (*j)["data"][0];
        state_.taker_fee_bps = std::abs(std::stod(item["taker"].get<std::string>())) * BPS_SCALE;
        state_.maker_fee_bps = std::abs(std::stod(item["maker"].get<std::string>())) * BPS_SCALE;
    }
    if (state_.taker_fee_bps > 0.0) {
        log_event("okx", "fees_loaded", "taker=%.2f maker=%.2f bps (from API)",
                  state_.taker_fee_bps, state_.maker_fee_bps);
    } else {
        log_warn("okx", "zero_fees", "API returned 0 fees");
    }
}

int64_t OkxAdapter::fetch_server_time_ms() {
    std::string url = state_.rest_url + "/api/v5/public/time";
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp, 200)) return 0;
    auto j = json_helpers::try_parse(resp.body);
    if (j && (*j)["code"].get<std::string>() == "0" && !(*j)["data"].empty())
        return std::stoull((*j)["data"][0]["ts"].get<std::string>());
    return 0;
}

void OkxAdapter::handle_ws_message(std::string_view msg) {
    OkxWsIn::handle_message(*this, msg);
}

int OkxAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);
    std::string path = "/api/v5/account/balance";
    auto headers = auth_headers("GET", path);
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get((state_.rest_url + path).c_str(), headers, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j || (*j)["code"].get<std::string>() != "0") return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (auto& acc : (*j)["data"]) {
        for (auto& d : acc["details"]) {
            if (count >= max) break;
            double free = std::stod(d["availBal"].get<std::string>());
            double frozen = std::stod(d["frozenBal"].get<std::string>());
            if (free > 0.0 || frozen > 0.0) {
                out[count].venue_id = state_.venue_id;
                rest_helpers::safe_strcpy(out[count].currency, d["ccy"].get<std::string>());
                out[count].free = free;
                out[count].locked = frozen;
                out[count].total = free + frozen;
                out[count].ts_local = timer::mono_ns();
                count++;
            }
        }
    }
    *n = count;
    return 0;
}

// get_balance_impl: Uses default from BaseAdapter (note: removed redundant mutex lock)

// Parse WS API fill response
bool OkxAdapter::parse_ws_fill(const std::string& response, const std::string& okx_sym,
                                const char* side, venue_fill_t* out) {
    auto j = json_helpers::try_parse(response);
    // OKX WS response: {"id":"...", "op":"order", "code":"0", "data":[{"ordId":"...", ...}]}
    if (!j || !j->contains("code") || (*j)["code"].get<std::string>() != "0") return false;
    if (!j->contains("data") || (*j)["data"].empty()) return false;

    auto& data = (*j)["data"][0];
    out->venue_id = state_.venue_id;
    if (data.contains("ordId")) {
        rest_helpers::safe_strcpy(out->order_id, data["ordId"].get<std::string>());
    }
    rest_helpers::safe_strcpy(out->symbol, okx_sym);
    rest_helpers::safe_strcpy(out->side, side);
    if (data.contains("sz")) {
        out->size = std::stod(data["sz"].get<std::string>());
    }
    if (data.contains("avgPx") && !data["avgPx"].get<std::string>().empty()) {
        out->price = std::stod(data["avgPx"].get<std::string>());
    }
    out->ts_local = timer::mono_ns();
    return true;
}

// REST fallback for market orders
int OkxAdapter::place_market_rest(const std::string& okx_sym, const char* side, double qty, venue_fill_t* out) {
    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("instId", okx_sym);
    jb.add_string_literal("tdMode", "cash");
    jb.add_string_literal("side", side);
    jb.add_string_literal("ordType", "market");
    jb.add_string("sz", fast_fmt::qty(qty));
    std::string body_str(jb.finish());
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200)
        return -1;
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") return -1;
        out->venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out->order_id, j["data"][0]["ordId"].get<std::string>());
        rest_helpers::safe_strcpy(out->symbol, okx_sym);
        rest_helpers::safe_strcpy(out->side, side);
        out->size = qty;
        out->ts_local = timer::mono_ns();
        return 0;
    } catch (...) { return -1; }
}

int OkxAdapter::place_market_impl(const char* symbol, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000) || !check_drift(5000) || !rest_allow()) return -1;
    sleep_backoff();

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, 0.0, &adj_qty)) return -1;

    // Try WebSocket API first for lower latency
    if (ws_out_enabled_.load() && ws_out_ && ws_out_->is_connected()) {
        std::promise<std::pair<bool, std::string>> promise;
        auto future = promise.get_future();

        ws_out_->place_market_order(okx_sym, side, adj_qty,
            [&promise](bool success, const std::string& response) {
                promise.set_value({success, response});
            });

        // Wait up to 5 seconds for WS response
        if (future.wait_for(std::chrono::seconds(5)) == std::future_status::ready) {
            auto [success, response] = future.get();
            if (success && parse_ws_fill(response, okx_sym, side, out)) {
                ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                log_event("okx", "ws_order_ack", "id=%s", out->order_id);
                return 0;
            }
        }
        // WS failed or timed out, fall back to REST
        ws_orders_fallback_.fetch_add(1, std::memory_order_relaxed);
        log_event("okx", "ws_order_fallback", "falling back to REST");
    }

    // REST fallback
    return place_market_rest(okx_sym, side, adj_qty, out);
}

int OkxAdapter::place_limit_impl(const char* symbol, const char* side, double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000) || !check_drift(5000) || !rest_allow()) return -1;
    sleep_backoff();

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, price, &adj_qty)) return -1;

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("instId", okx_sym);
    jb.add_string_literal("tdMode", "cash");
    jb.add_string_literal("side", side);
    jb.add_string_literal("ordType", "limit");
    jb.add_string("sz", fast_fmt::qty(adj_qty));
    jb.add_string("px", fast_fmt::price(price));
    std::string body_str(jb.finish());

    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200)
        return -1;
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") return -1;
        out->venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out->order_id, j["data"][0]["ordId"].get<std::string>());
        rest_helpers::safe_strcpy(out->symbol, okx_sym);
        rest_helpers::safe_strcpy(out->side, side);
        rest_helpers::safe_strcpy(out->type, "limit");
        out->price = price;
        out->size = adj_qty;
        out->ts_local = timer::mono_ns();
        return 0;
    } catch (...) { return -1; }
}

int OkxAdapter::place_ioc_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000) || !check_drift(5000) || !rest_allow()) return -1;
    sleep_backoff();

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, price, &adj_qty)) return -1;

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("instId", okx_sym);
    jb.add_string_literal("tdMode", "cash");
    jb.add_string_literal("side", side);
    jb.add_string_literal("ordType", "ioc");
    jb.add_string("sz", fast_fmt::qty(adj_qty));
    jb.add_string("px", fast_fmt::price(price));
    std::string body_str(jb.finish());
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200) {
        log_event("okx", "place_ioc_failed", "status=%ld", resp.status);
        return -1;
    }
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") {
            std::string msg = j.contains("msg") ? j["msg"].get<std::string>() : "unknown";
            log_event("okx", "place_ioc_error", "code=%s msg=%s",
                      j["code"].get<std::string>().c_str(), msg.c_str());
            return -1;
        }
        out->venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out->order_id, j["data"][0]["ordId"].get<std::string>());
        rest_helpers::safe_strcpy(out->symbol, okx_sym);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = adj_qty;  // Requested size; actual fill may be partial
        out->ts_local = timer::mono_ns();
        log_event("okx", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
                  okx_sym.c_str(), side, adj_qty, price);
        return 0;
    } catch (...) { return -1; }
}

int OkxAdapter::place_fok_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000) || !check_drift(5000) || !rest_allow()) return -1;
    sleep_backoff();

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, price, &adj_qty)) return -1;

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("instId", okx_sym);
    jb.add_string_literal("tdMode", "cash");
    jb.add_string_literal("side", side);
    jb.add_string_literal("ordType", "fok");
    jb.add_string("sz", fast_fmt::qty(adj_qty));
    jb.add_string("px", fast_fmt::price(price));
    std::string body_str(jb.finish());
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200) {
        log_event("okx", "place_fok_failed", "status=%ld", resp.status);
        return -1;
    }
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") {
            // FOK rejected - order could not be completely filled
            std::string msg = j.contains("msg") ? j["msg"].get<std::string>() : "unknown";
            log_event("okx", "place_fok_rejected", "sym=%s code=%s msg=%s",
                      okx_sym.c_str(), j["code"].get<std::string>().c_str(), msg.c_str());
            return -1;
        }
        out->venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out->order_id, j["data"][0]["ordId"].get<std::string>());
        rest_helpers::safe_strcpy(out->symbol, okx_sym);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = adj_qty;  // FOK fills completely or not at all
        out->ts_local = timer::mono_ns();
        log_event("okx", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
                  okx_sym.c_str(), side, adj_qty, price);
        return 0;
    } catch (...) { return -1; }
}

int OkxAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return -1;
    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string_literal("ordId", order_id);
    std::string body_str(jb.finish());
    std::string path = "/api/v5/trade/cancel-order";
    auto headers = auth_headers("POST", path, body_str);
    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0) return -1;
    try { return json::parse(resp.body)["code"].get<std::string>() == "0" ? 0 : -1; }
    catch (...) { return -1; }
}

int OkxAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);
    std::string path = "/api/v5/trade/orders-pending?instType=SPOT";
    auto headers = auth_headers("GET", path);
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get((state_.rest_url + path).c_str(), headers, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j || (*j)["code"].get<std::string>() != "0") return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (auto& o : (*j)["data"]) {
        if (count >= max) break;
        out[count].venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out[count].order_id, o["ordId"].get<std::string>());
        rest_helpers::safe_strcpy(out[count].symbol, o["instId"].get<std::string>());
        rest_helpers::safe_strcpy(out[count].side, o["side"].get<std::string>());
        out[count].price = std::stod(o["px"].get<std::string>());
        out[count].size = std::stod(o["sz"].get<std::string>());
        out[count].filled = std::stod(o["accFillSz"].get<std::string>());
        out[count].ts_local = timer::mono_ns();
        count++;
    }
    *n = count;
    return 0;
}

// =============================================================================
// Async Order Implementation (True non-blocking via WS API)
// =============================================================================

struct OkxAsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    std::string okx_sym;
    std::string side;
};

async_order_t* OkxAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                    double size, on_async_order_cb cb, void* user) {
    if (!ws_out_enabled_.load() || !ws_out_ || !ws_out_->is_connected()) {
        log_event("okx", "async_market", "WS API not available");
        return nullptr;
    }

    if (feed_stale(5000)) {
        emit_error("async order rejected: stale feed");
        return nullptr;
    }

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, 0.0, &adj_qty)) {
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

    auto* ctx = new OkxAsyncOrderContext{order, cb, user, okx_sym, side};

    ws_out_->place_market_order(okx_sym, side, adj_qty,
        [this, ctx](bool success, const std::string& response) {
            const int64_t ts_local = timer::mono_ns();
            ctx->order->complete_time_ns = ts_local;

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_ns_local = ts_local;
            ev.symbol = ctx->okx_sym;
            ev.side = (ctx->side.size() > 0 && (ctx->side[0] == 'b' || ctx->side[0] == 'B')) ? 1 :
                      (ctx->side.size() > 0 && (ctx->side[0] == 's' || ctx->side[0] == 'S')) ? -1 : 0;

            bool have_fill = false;
            if (success && parse_ws_fill(response, ctx->okx_sym, ctx->side.c_str(), &ctx->order->fill)) {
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
                ctx->order->error_msg = "OKX WS order failed";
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

async_order_t* OkxAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                 double size, double price,
                                                 on_async_order_cb cb, void* user) {
    log_event("okx", "ioc_async", "NOT IMPLEMENTED");
    (void)symbol; (void)side; (void)size; (void)price; (void)cb; (void)user;
    return nullptr;
}

void OkxAdapter::init_ws_order_api() {
    if (!state_.api_key.empty() && !state_.api_secret.empty() &&
        !state_.api_passphrase.empty() && state_.ioc) {
        log_info("okx", "ws_out_init", "initializing WS OUT (order) channel");
        ws_out_ = std::make_unique<OkxWsOut>(
            state_.api_key,
            state_.api_secret,
            state_.api_passphrase
        );
        ws_out_->start();
        ws_out_enabled_.store(true, std::memory_order_relaxed);
    }
}

void OkxAdapter::on_disconnect() {
    if (ws_out_) {
        ws_out_->stop();
        ws_out_.reset();
    }
    ws_out_enabled_.store(false, std::memory_order_relaxed);
}

} // namespace adapter

venue_stream_t* okx_stream_create(const venue_config_t* cfg) {
    using namespace adapter;
    auto* stream = create_adapter_stream<OkxAdapter>(cfg, "okx");
    WIRE_ADAPTER_INTERFACE(stream, OkxAdapter, okx);

    // Initialize WebSocket Order API if credentials are present
    auto* adapter = static_cast<OkxAdapter*>(stream->state);
    adapter->init_ws_order_api();

    return stream;
}
