// okx_adapter.cpp - OKX V5 adapter implementation (~350 lines, down from 1560)

#include "okx_adapter.h"
#include "../common/base_adapter_impl.h"
#include "../common/http_client.h"
#include "../common/fast_parser.h"
#include "../common/fast_format.h"
#include "../common/auth/hmac_sha256.h"
#include "../common/auth/hmac_sha512.h"
#include "../common/http_helpers.h"
#include "../common/rest_helpers.h"
#include "../common/lock_free_pool.h"
#include "../common/simdjson_helpers.h"
#include "../common/ws_constants.h"
#include "../common/venue_registry.h"
#include "../common/fee_loader.h"
#include "../common/time_sync.h"
#include "utils/logger.h"
#include "utils/order_payload_log.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "./okx_in_ws.h"
#include <nlohmann/json.hpp>
#include <openssl/hmac.h>
#include <chrono>
#include <iomanip>
#include <sstream>

using namespace simdjson;
using json = nlohmann::json;

namespace adapter {

DEFINE_ADAPTER_TRAMPOLINES(OkxAdapter, okx)

// Use common auth function
using auth::hmac_sha256_b64;
using auth::hmac_sha256_b64_fast;

void OkxAdapter::configure_ws_client(WsClientAsync& client) {
    client.set_app_ping_payload("ping");
    // OKX limit: 3 requests/sec per IP for WS ops
    client.set_sub_delay_ms(400);
    client.set_max_message_bytes(ws::DEFAULT_MAX_MESSAGE_BYTES);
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
    // Fast HMAC base64: ~130ns (thread-local context reuse)
    return std::string(hmac_sha256_b64_fast(state_.api_secret, prehash));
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

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) || code_sv != "0") return;

    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) wanted.insert(symbol_to_venue(sym));

    dom::array data_arr;
    if (doc["data"].get_array().get(data_arr)) return;

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (dom::element item : data_arr) {
        std::string_view sym_sv;
        if (item["instId"].get_string().get(sym_sv)) continue;
        std::string sym(sym_sv);

        if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

        CommonState::InstrumentMeta m;
        m.min_qty = fast_json::dom_get_double_str(item, "minSz");
        m.max_qty = fast_json::dom_get_double_str(item, "maxLmtSz");
        m.lot_step = fast_json::dom_get_double_str(item, "lotSz");
        m.price_tick = fast_json::dom_get_double_str(item, "tickSz");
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
    std::string url = state_.rest_url + path;
    auto headers = auth_headers("GET", path);

    auto result = load_fees_generic(*this, static_cast<int>(VenueId::OKX),
                                    url, headers, fee_parsers::okx_parser);
    decay_backoff();

    if (result.success) {
        state_.maker_fee_bps = result.maker_fee_bps;
        state_.taker_fee_bps = result.taker_fee_bps;
    }
}

int64_t OkxAdapter::fetch_server_time_ms() {
    return fetch_server_time_generic(state_.rest_url, VenueId::OKX);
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

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return rest_helpers::clear_count_and_fail(n);

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) || code_sv != "0") {
        return rest_helpers::clear_count_and_fail(n);
    }

    dom::array data_arr;
    if (doc["data"].get_array().get(data_arr)) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (dom::element acc : data_arr) {
        dom::array details;
        if (acc["details"].get_array().get(details)) continue;

        for (dom::element d : details) {
            if (count >= max) break;

            std::string_view avail_sv, frozen_sv;
            if (d["availBal"].get_string().get(avail_sv)) continue;
            if (d["frozenBal"].get_string().get(frozen_sv)) continue;

            double free = 0.0, frozen = 0.0;
            fast_parse::parse_double(avail_sv, free);
            fast_parse::parse_double(frozen_sv, frozen);

            if (free > 0.0 || frozen > 0.0) {
                out[count].venue_id = state_.venue_id;
                std::string_view ccy_sv;
                if (!d["ccy"].get_string().get(ccy_sv)) {
                    rest_helpers::safe_strcpy(out[count].currency, std::string(ccy_sv));
                }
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
    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(response);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    // OKX WS response: {"id":"...", "op":"order", "code":"0", "data":[{"ordId":"...", ...}]}
    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) || code_sv != "0") return false;

    dom::array data_arr;
    if (doc["data"].get_array().get(data_arr) || data_arr.size() == 0) return false;

    dom::element data = data_arr.at(0);
    out->venue_id = state_.venue_id;

    std::string_view sv;
    if (!data["ordId"].get_string().get(sv)) {
        rest_helpers::safe_strcpy(out->order_id, std::string(sv));
    }
    rest_helpers::safe_strcpy(out->symbol, okx_sym);
    rest_helpers::safe_strcpy(out->side, side);

    auto parse_field = [&sv](simdjson::dom::element& obj, const char* key, double* out_val) {
        if (!obj[key].get_string().get(sv)) {
            fast_parse::parse_double(sv, *out_val);
            return true;
        }
        return false;
    };

    // Prefer cumulative/filled sizes if present; fall back to request size.
    double size = 0.0;
    if (!parse_field(data, "accFillSz", &size)) {
        parse_field(data, "fillSz", &size);
    }
    if (size <= 0.0) {
        parse_field(data, "sz", &size);
    }

    double price = 0.0;
    if (!parse_field(data, "avgPx", &price) || price <= 0.0) {
        parse_field(data, "fillPx", &price);
    }

    if (size > 0.0) out->size = size;
    if (price > 0.0) out->price = price;
    out->ts_local = timer::mono_ns();
    return true;
}

bool OkxAdapter::fetch_order_fill_rest(const std::string& okx_sym, const std::string& order_id,
                                       venue_fill_t* out, std::string* state_out) {
    if (!out) return false;
    if (state_.api_key.empty() || state_.api_secret.empty() || state_.api_passphrase.empty()) {
        return false;
    }

    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!rest_allow()) {
        return false;
    }

    std::string path = "/api/v5/trade/order?ordId=" + order_id + "&instId=" + okx_sym;
    auto headers = auth_headers("GET", path);

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get((state_.rest_url + path).c_str(), headers, resp), resp, 200)) {
        return false;
    }

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) || code_sv != "0") return false;

    dom::array data_arr;
    if (doc["data"].get_array().get(data_arr) || data_arr.size() == 0) return false;

    dom::element data = data_arr.at(0);
    if (state_out) {
        std::string_view st_sv;
        if (!data["state"].get_string().get(st_sv)) {
            *state_out = std::string(st_sv);
        }
    }

    std::string_view sv;
    rest_helpers::safe_strcpy(out->order_id, order_id);
    rest_helpers::safe_strcpy(out->symbol, okx_sym);

    double acc_fill = 0.0;
    if (!data["accFillSz"].get_string().get(sv)) {
        fast_parse::parse_double(sv, acc_fill);
    } else if (!data["fillSz"].get_string().get(sv)) {
        fast_parse::parse_double(sv, acc_fill);
    }

    double avg_px = 0.0;
    if (!data["avgPx"].get_string().get(sv) && !sv.empty()) {
        fast_parse::parse_double(sv, avg_px);
    } else if (!data["fillPx"].get_string().get(sv) && !sv.empty()) {
        fast_parse::parse_double(sv, avg_px);
    }

    if (acc_fill > 0.0) out->size = acc_fill;
    if (avg_px > 0.0) out->price = avg_px;
    out->venue_id = state_.venue_id;
    out->ts_local = timer::mono_ns();
    return true;
}

bool OkxAdapter::fetch_order_fill_with_retry(const std::string& okx_sym, const std::string& order_id,
                                             venue_fill_t* out) {
    if (!out || order_id.empty()) return false;

    constexpr int kMaxAttempts = 3;
    for (int attempt = 0; attempt < kMaxAttempts; ++attempt) {
        std::string state;
        if (!fetch_order_fill_rest(okx_sym, order_id, out, &state)) {
            std::this_thread::sleep_for(std::chrono::milliseconds(50));
            continue;
        }
        if (out->size > 0.0 && out->price > 0.0) {
            return true;
        }
        if (state != "live" && state != "partially_filled") {
            return false;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(50));
    }
    return (out->size > 0.0 && out->price > 0.0);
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
    if (order_payload_log::enabled()) {
        order_payload_log::log("okx", "rest", body_str, "market");
    }

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200)
        return -1;
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) || code_sv != "0") return -1;

    dom::array data_arr;
    if (doc["data"].get_array().get(data_arr) || data_arr.size() == 0) return -1;

    std::string_view ord_id_sv;
    if (data_arr.at(0)["ordId"].get_string().get(ord_id_sv)) return -1;

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, std::string(ord_id_sv));
    rest_helpers::safe_strcpy(out->symbol, okx_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->size = qty;
    out->ts_local = timer::mono_ns();
    return 0;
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
        std::promise<adapter::OrderResult> promise;
        auto future = promise.get_future();

        ws_out_->place_market_order(okx_sym.c_str(), side, adj_qty,
            [&promise](const adapter::OrderResult& result) {
                promise.set_value(result);
            });

        // Wait up to 5 seconds for WS response
        if (future.wait_for(std::chrono::seconds(5)) == std::future_status::ready) {
            auto result = future.get();
            if (result.success) {
                // Copy order ID from result
                strncpy(out->order_id, result.order_id, sizeof(out->order_id) - 1);
                out->order_id[sizeof(out->order_id) - 1] = '\0';
                out->size = result.filled_qty;
                out->price = result.avg_price;
                out->venue_id = state_.venue_id;

                if (!(out->size > 0.0 && out->price > 0.0) && out->order_id[0]) {
                    if (fetch_order_fill_with_retry(okx_sym, out->order_id, out)) {
                        ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                        log_event("okx", "ws_order_fill", "id=%s", out->order_id);
                        return 0;
                    }
                }
                if (out->size > 0.0 && out->price > 0.0) {
                    ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                    log_event("okx", "ws_order_ack", "id=%s", out->order_id);
                    return 0;
                }
                log_event("okx", "ws_order_no_fill", "id=%s", out->order_id);
                return -1;
            }
        }
        // WS failed or timed out, fall back to REST
        state_.ws_orders_fallback.fetch_add(1, std::memory_order_relaxed);
        log_event("okx", "ws_order_fallback", "falling back to REST");
    }

    // REST fallback
    if (place_market_rest(okx_sym, side, adj_qty, out) == 0) {
        if (!(out->size > 0.0 && out->price > 0.0) && out->order_id[0]) {
            if (fetch_order_fill_with_retry(okx_sym, out->order_id, out)) {
                return 0;
            }
            log_event("okx", "rest_order_no_fill", "id=%s", out->order_id);
            return -1;
        }
        return (out->size > 0.0 && out->price > 0.0) ? 0 : -1;
    }
    return -1;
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
    if (order_payload_log::enabled()) {
        order_payload_log::log("okx", "rest", body_str, "limit");
    }

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200)
        return -1;
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) || code_sv != "0") return -1;

    dom::array data_arr;
    if (doc["data"].get_array().get(data_arr) || data_arr.size() == 0) return -1;

    std::string_view ord_id_sv;
    if (data_arr.at(0)["ordId"].get_string().get(ord_id_sv)) return -1;

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, std::string(ord_id_sv));
    rest_helpers::safe_strcpy(out->symbol, okx_sym);
    rest_helpers::safe_strcpy(out->side, side);
    rest_helpers::safe_strcpy(out->type, "limit");
    out->price = price;
    out->size = adj_qty;
    out->ts_local = timer::mono_ns();
    return 0;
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
    if (order_payload_log::enabled()) {
        order_payload_log::log("okx", "rest", body_str, "ioc");
    }

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200) {
        log_event("okx", "place_ioc_failed", "status=%ld", resp.status);
        return -1;
    }
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) || code_sv != "0") {
        std::string_view msg_sv;
        std::string msg = "unknown";
        if (!doc["msg"].get_string().get(msg_sv)) msg = std::string(msg_sv);
        log_event("okx", "place_ioc_error", "code=%.*s msg=%s",
                  (int)code_sv.size(), code_sv.data(), msg.c_str());
        return -1;
    }

    dom::array data_arr;
    if (doc["data"].get_array().get(data_arr) || data_arr.size() == 0) return -1;

    std::string_view ord_id_sv;
    if (data_arr.at(0)["ordId"].get_string().get(ord_id_sv)) return -1;

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, std::string(ord_id_sv));
    rest_helpers::safe_strcpy(out->symbol, okx_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->price = price;
    out->size = adj_qty;  // Requested size; actual fill may be partial
    out->ts_local = timer::mono_ns();
    log_event("okx", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              okx_sym.c_str(), side, adj_qty, price);
    return 0;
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
    if (order_payload_log::enabled()) {
        order_payload_log::log("okx", "rest", body_str, "fok");
    }

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200) {
        log_event("okx", "place_fok_failed", "status=%ld", resp.status);
        return -1;
    }
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) || code_sv != "0") {
        // FOK rejected - order could not be completely filled
        std::string_view msg_sv;
        std::string msg = "unknown";
        if (!doc["msg"].get_string().get(msg_sv)) msg = std::string(msg_sv);
        log_event("okx", "place_fok_rejected", "sym=%s code=%.*s msg=%s",
                  okx_sym.c_str(), (int)code_sv.size(), code_sv.data(), msg.c_str());
        return -1;
    }

    dom::array data_arr;
    if (doc["data"].get_array().get(data_arr) || data_arr.size() == 0) return -1;

    std::string_view ord_id_sv;
    if (data_arr.at(0)["ordId"].get_string().get(ord_id_sv)) return -1;

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, std::string(ord_id_sv));
    rest_helpers::safe_strcpy(out->symbol, okx_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->price = price;
    out->size = adj_qty;  // FOK fills completely or not at all
    out->ts_local = timer::mono_ns();
    log_event("okx", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              okx_sym.c_str(), side, adj_qty, price);
    return 0;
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

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv)) return -1;
    return code_sv == "0" ? 0 : -1;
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

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return rest_helpers::clear_count_and_fail(n);

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) || code_sv != "0") {
        return rest_helpers::clear_count_and_fail(n);
    }

    dom::array data_arr;
    if (doc["data"].get_array().get(data_arr)) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (dom::element o : data_arr) {
        if (count >= max) break;
        out[count].venue_id = state_.venue_id;

        std::string_view sv;
        if (!o["ordId"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].order_id, std::string(sv));
        if (!o["instId"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].symbol, std::string(sv));
        if (!o["side"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].side, std::string(sv));
        if (!o["px"].get_string().get(sv)) fast_parse::parse_double(sv, out[count].price);
        if (!o["sz"].get_string().get(sv)) fast_parse::parse_double(sv, out[count].size);
        if (!o["accFillSz"].get_string().get(sv)) fast_parse::parse_double(sv, out[count].filled);
        out[count].ts_local = timer::mono_ns();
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
struct OkxAsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    char okx_sym[32];   // Fixed buffer (symbols max ~20 chars)
    char side[8];       // "buy" or "sell"
    bool from_pool;     // Track if allocated from pool (for release)
};

// DRY: Use consolidated lock-free pool template (replaces ~35 lines of manual pool code)
static LockFreePool<OkxAsyncOrderContext, 32> g_okx_async_pool;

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

    // Create context (pool-allocated to avoid hot path heap allocation)
    auto [ctx, from_pool] = g_okx_async_pool.acquire();
    ctx->from_pool = from_pool;
    ctx->order = order;
    ctx->callback = cb;
    ctx->user = user;
    strncpy(ctx->okx_sym, okx_sym.c_str(), sizeof(ctx->okx_sym) - 1);
    ctx->okx_sym[sizeof(ctx->okx_sym) - 1] = '\0';
    strncpy(ctx->side, side, sizeof(ctx->side) - 1);
    ctx->side[sizeof(ctx->side) - 1] = '\0';

    ws_out_->place_market_order(okx_sym.c_str(), side, adj_qty,
        [this, ctx](const adapter::OrderResult& result) {
            const int64_t ts_local = timer::mono_ns();
            ctx->order->complete_time_ns = ts_local;

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_ns_local = ts_local;
            ev.symbol = ctx->okx_sym;
            ev.side = (ctx->side[0] == 'b' || ctx->side[0] == 'B') ? 1 :
                      (ctx->side[0] == 's' || ctx->side[0] == 'S') ? -1 : 0;

            bool have_fill = false;
            if (result.success) {
                // Copy order info from OrderResult
                strncpy(ctx->order->fill.order_id, result.order_id, sizeof(ctx->order->fill.order_id) - 1);
                ctx->order->fill.order_id[sizeof(ctx->order->fill.order_id) - 1] = '\0';
                ctx->order->fill.size = result.filled_qty;
                ctx->order->fill.price = result.avg_price;
                ctx->order->fill.venue_id = state_.venue_id;

                if (ctx->order->fill.order_id[0]) {
                    ev.venue_order_id = ctx->order->fill.order_id;
                }
                if (!(ctx->order->fill.size > 0.0 && ctx->order->fill.price > 0.0) &&
                    ctx->order->fill.order_id[0]) {
                    venue_fill_t tmp = ctx->order->fill;
                    if (fetch_order_fill_with_retry(ctx->okx_sym, ctx->order->fill.order_id, &tmp)) {
                        ctx->order->fill = tmp;
                    }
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
                    ctx->order->error_msg = "OKX WS order acknowledged but no fill";
                    async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                    ev.type = OrderEventType::REJECTED;
                    ev.error_code = -2;
                }
            } else {
                ctx->order->error_msg = result.error_msg[0] ? result.error_msg : "OKX WS order failed";
                async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                ev.type = OrderEventType::REJECTED;
                ev.error_code = -1;
            }

            queue_order_event(ev);

            if (ctx->callback && async_order_status_load(ctx->order) != ASYNC_ORDER_PENDING) {
                ctx->callback(ctx->order, ctx->user);
            }
            g_okx_async_pool.release(ctx, ctx->from_pool);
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
        !state_.api_passphrase.empty()) {
        log_info("okx", "ws_out_init", "initializing WebSocket Order API (CRTP)");
        ws::OkxOutputConfig cfg;
        cfg.api_key = state_.api_key;
        cfg.api_secret = state_.api_secret;
        cfg.passphrase = state_.api_passphrase;
        ws_out_ = std::make_unique<ws::OkxWsOutput>();
        ws_out_->set_okx_config(cfg);
        ws_out_->on_connect([this](int, bool connected) {
            ws_out_enabled_.store(connected, std::memory_order_relaxed);
        });
        ws_out_->start();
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
