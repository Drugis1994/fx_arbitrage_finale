// okx_rest_orders.cpp - OKX REST order execution
// Split from okx_adapter.cpp for modularity

#include "okx_adapter.h"
#include "http/http_client.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "config/params.h"
#include "utils/logger.h"
#include "utils/order_payload_log.h"
#include "utils/timer.h"

using namespace simdjson;

namespace adapter {

// =============================================================================
// Balance Operations
// =============================================================================

int OkxAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);
    std::string path = "/api/v5/account/balance";
    auto headers = auth_headers("GET", path);
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get((state_.rest_url + path).c_str(), headers, resp), resp)) {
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
                out[count].ts_local = tsc_cycles();
                count++;
            }
        }
    }
    *n = count;
    return 0;
}

// =============================================================================
// WS Fill Parsing
// =============================================================================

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
    out->ts_local = tsc_cycles();
    return true;
}

// =============================================================================
// Order Fill Fetching (REST)
// =============================================================================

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
    if (!http_helpers::check_http_result(http_get((state_.rest_url + path).c_str(), headers, resp), resp)) {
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
    out->ts_local = tsc_cycles();
    return true;
}

bool OkxAdapter::fetch_order_fill_with_retry(const std::string& okx_sym, const std::string& order_id,
                                             venue_fill_t* out) {
    if (!out || order_id.empty()) return false;

    constexpr int kMaxAttempts = params::risk::MAX_RETRY_ATTEMPTS;
    for (int attempt = 0; attempt < kMaxAttempts; ++attempt) {
        std::string state;
        if (!fetch_order_fill_rest(okx_sym, order_id, out, &state)) {
            std::this_thread::sleep_for(std::chrono::milliseconds(params::timing::OKX_RETRY_DELAY_MS));
            continue;
        }
        if (out->size > 0.0 && out->price > 0.0) {
            return true;
        }
        if (state != "live" && state != "partially_filled") {
            return false;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(params::timing::OKX_RETRY_DELAY_MS));
    }
    return (out->size > 0.0 && out->price > 0.0);
}

// =============================================================================
// Prebuilt Market Order (Ultra-low latency path)
// =============================================================================
// Eliminates JSON building overhead by using pre-built templates (~200ns faster)

int OkxAdapter::place_market_prebuilt(OkxPrebuiltOrder* order, double qty, venue_fill_t* out) {
    // Assemble JSON body using prebuilt template (~20ns)
    const uint64_t exp_time_ms = timer::wall_ms() + static_cast<uint64_t>(order_expire_ms());
    order->assemble(qty, exp_time_ms);
    std::string_view body = order->body_for_signing();
    std::string body_str(body);  // Need string for auth_headers

    // Build auth headers with signature
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);

    if (order_payload_log::enabled()) {
        order_payload_log::log("okx", "prebuilt", body_str, "market");
    }

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != params::http::STATUS_OK)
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
    rest_helpers::safe_strcpy(out->symbol, std::string(order->symbol));
    rest_helpers::safe_strcpy(out->side, order->side);
    out->size = qty;
    out->ts_local = tsc_cycles();
    return 0;
}

// =============================================================================
// Market Order (REST fallback)
// =============================================================================

int OkxAdapter::place_market_rest(const std::string& okx_sym, const char* side, double qty, venue_fill_t* out) {
    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("instId", okx_sym);
    jb.add_string_literal("tdMode", "cash");
    jb.add_string_literal("side", side);
    jb.add_string_literal("ordType", "market");
    jb.add_string("sz", fast_fmt::qty(qty));
    jb.add_string("expTime", fast_fmt::u64(timer::wall_ms() + static_cast<uint64_t>(order_expire_ms())));
    std::string body_str(jb.finish());
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);
    if (order_payload_log::enabled()) {
        order_payload_log::log("okx", "rest", body_str, "market");
    }

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != params::http::STATUS_OK)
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
    out->ts_local = tsc_cycles();
    return 0;
}

// =============================================================================
// Market Order
// =============================================================================

int OkxAdapter::place_market_impl(const char* symbol, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(params::venues::okx::STALE_TIMEOUT_MS) || !check_drift(params::venues::okx::STALE_TIMEOUT_MS) || !rest_allow()) return -1;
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

        // Wait for WS response
        if (future.wait_for(std::chrono::seconds(params::timing::ORDER_FUTURE_WAIT_SEC)) == std::future_status::ready) {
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
        state_.conn_stats.ws_orders_fallback.fetch_add(1, std::memory_order_relaxed);
        log_event("okx", "ws_order_fallback", "falling back to REST");
    }

    // REST fallback - try prebuilt first for lower latency (~200ns faster)
    OkxPrebuiltOrder* prebuilt = get_prebuilt(okx_sym, side);
    if (prebuilt) {
        if (place_market_prebuilt(prebuilt, adj_qty, out) == 0) {
            if (!(out->size > 0.0 && out->price > 0.0) && out->order_id[0]) {
                if (fetch_order_fill_with_retry(okx_sym, out->order_id, out)) {
                    return 0;
                }
                log_event("okx", "prebuilt_order_no_fill", "id=%s", out->order_id);
                return -1;
            }
            return (out->size > 0.0 && out->price > 0.0) ? 0 : -1;
        }
        // Prebuilt failed, fall through to standard REST
    }

    // Standard REST path (for symbols without prebuilt templates)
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

// =============================================================================
// Limit Order
// =============================================================================

int OkxAdapter::place_limit_impl(const char* symbol, const char* side, double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(params::venues::okx::STALE_TIMEOUT_MS) || !check_drift(params::venues::okx::STALE_TIMEOUT_MS) || !rest_allow()) return -1;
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
    jb.add_string("expTime", fast_fmt::u64(timer::wall_ms() + static_cast<uint64_t>(order_expire_ms())));
    std::string body_str(jb.finish());

    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);
    if (order_payload_log::enabled()) {
        order_payload_log::log("okx", "rest", body_str, "limit");
    }

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != params::http::STATUS_OK)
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
    out->ts_local = tsc_cycles();
    return 0;
}

// =============================================================================
// IOC Order
// =============================================================================

int OkxAdapter::place_ioc_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(params::venues::okx::STALE_TIMEOUT_MS) || !check_drift(params::venues::okx::STALE_TIMEOUT_MS) || !rest_allow()) return -1;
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
    jb.add_string("expTime", fast_fmt::u64(timer::wall_ms() + static_cast<uint64_t>(order_expire_ms())));
    std::string body_str(jb.finish());
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);
    if (order_payload_log::enabled()) {
        order_payload_log::log("okx", "rest", body_str, "ioc");
    }

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != params::http::STATUS_OK) {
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
    out->ts_local = tsc_cycles();
    log_event("okx", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              okx_sym.c_str(), side, adj_qty, price);
    return 0;
}

// =============================================================================
// FOK Order
// =============================================================================

int OkxAdapter::place_fok_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(params::venues::okx::STALE_TIMEOUT_MS) || !check_drift(params::venues::okx::STALE_TIMEOUT_MS) || !rest_allow()) return -1;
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
    jb.add_string("expTime", fast_fmt::u64(timer::wall_ms() + static_cast<uint64_t>(order_expire_ms())));
    std::string body_str(jb.finish());
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);
    if (order_payload_log::enabled()) {
        order_payload_log::log("okx", "rest", body_str, "fok");
    }

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != params::http::STATUS_OK) {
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
    out->ts_local = tsc_cycles();
    log_event("okx", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              okx_sym.c_str(), side, adj_qty, price);
    return 0;
}

// =============================================================================
// Cancel Order
// =============================================================================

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

// =============================================================================
// Open Orders
// =============================================================================

int OkxAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);
    std::string path = "/api/v5/trade/orders-pending?instType=SPOT";
    auto headers = auth_headers("GET", path);
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get((state_.rest_url + path).c_str(), headers, resp), resp)) {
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
        out[count].ts_local = tsc_cycles();
        count++;
    }
    *n = count;
    return 0;
}

} // namespace adapter
