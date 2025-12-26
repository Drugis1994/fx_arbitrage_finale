/**
 * coinbase_rest_orders.cpp - Coinbase REST Order Execution Implementation
 *
 * All order placement for Coinbase must go through REST API.
 * This module provides both sync and async order interfaces.
 */

#include "coinbase_rest_orders.h"
#include "coinbase_adapter.h"
#include "../common/http_client.h"
#include "../common/http_helpers.h"
#include "../common/json_helpers.h"
#include "../common/rest_helpers.h"
#include "../order_event_bus/order_event_types.h"
#include "utils/logger.h"
#include "utils/timer.h"

#include <nlohmann/json.hpp>
#include <random>
#include <cstdio>

using json = nlohmann::json;

namespace adapter {

// Coinbase CDP requires HTTP/1.1 (HTTP/2 causes ALPN negotiation issues)
static const HttpOptions kCoinbaseHttpOpts = {
    .connect_timeout_ms = 5000,   // 5s connect (Coinbase can be slow)
    .request_timeout_ms = 10000,  // 10s total
    .verify_tls = true,
    .verbose = false,
    .force_http11 = true          // Critical: Coinbase CDP needs HTTP/1.1
};

static std::string generate_nonce() {
    static constexpr char hex_chars[] = "0123456789abcdef";
    std::random_device rd;
    std::mt19937 gen(rd());
    std::uniform_int_distribution<> dis(0, 15);
    char buf[33];
    for (int i = 0; i < 32; ++i) {
        buf[i] = hex_chars[dis(gen)];
    }
    buf[32] = '\0';
    return std::string(buf, 32);
}

static std::string fmt_double(double v) {
    char buf[32];
    int len = snprintf(buf, sizeof(buf), "%.8f", v);
    return std::string(buf, len);
}

static std::string fmt_int64(int64_t v) {
    char buf[24];
    int len = snprintf(buf, sizeof(buf), "%lld", (long long)v);
    return std::string(buf, len);
}

static bool parse_json_double_field(const json& obj, const char* key, double* out) {
    if (!obj.contains(key)) return false;
    const auto& val = obj.at(key);
    try {
        if (val.is_string()) {
            *out = std::stod(val.get<std::string>());
            return true;
        }
        if (val.is_number_float() || val.is_number_integer()) {
            *out = val.get<double>();
            return true;
        }
    } catch (...) {
        return false;
    }
    return false;
}

// =============================================================================
// Worker Lifecycle
// =============================================================================

void CoinbaseRestOrders::start_worker(CoinbaseAdapter& adapter) {
    bool expected = false;
    if (!adapter.rest_order_running_.compare_exchange_strong(expected, true, std::memory_order_acq_rel)) {
        return;
    }
    adapter.rest_order_thread_ = std::thread([&adapter]() { rest_order_worker(adapter); });
}

void CoinbaseRestOrders::stop_worker(CoinbaseAdapter& adapter) {
    if (!adapter.rest_order_running_.exchange(false, std::memory_order_acq_rel)) {
        return;
    }
    adapter.rest_order_cv_.notify_all();
    if (adapter.rest_order_thread_.joinable()) {
        adapter.rest_order_thread_.join();
    }
    std::deque<CoinbaseRestOrderTask> dropped;
    {
        std::lock_guard<std::mutex> lock(adapter.rest_order_mtx_);
        dropped.swap(adapter.rest_order_queue_);
    }
    for (auto& task : dropped) {
        CoinbasePendingAsyncOrder pending;
        bool found = false;
        {
            std::lock_guard<std::mutex> lock(adapter.pending_orders_mtx_);
            auto it = adapter.pending_orders_.find(task.client_order_id);
            if (it != adapter.pending_orders_.end()) {
                pending = std::move(it->second);
                adapter.pending_orders_.erase(it);
                found = true;
            }
        }
        if (!found || !pending.order) continue;
        pending.order->complete_time_ns = timer::mono_ns();
        pending.order->error_msg = "Order queue stopped";
        async_order_status_update(pending.order, ASYNC_ORDER_REJECTED);
        if (pending.callback) {
            pending.callback(pending.order, pending.user);
        }
    }
}

// =============================================================================
// REST Order Worker Thread
// =============================================================================

void CoinbaseRestOrders::rest_order_worker(CoinbaseAdapter& adapter) {
    for (;;) {
        CoinbaseRestOrderTask task;
        {
            std::unique_lock<std::mutex> lock(adapter.rest_order_mtx_);
            adapter.rest_order_cv_.wait(lock, [&adapter]() {
                return !adapter.rest_order_running_.load(std::memory_order_relaxed) ||
                       !adapter.rest_order_queue_.empty();
            });
            if (!adapter.rest_order_running_.load(std::memory_order_relaxed)) {
                break;
            }
            task = std::move(adapter.rest_order_queue_.front());
            adapter.rest_order_queue_.pop_front();
        }

        CoinbaseRestOrderResponse resp = submit_cdp_order(adapter, task.type, task.symbol,
                                                          task.side.c_str(), task.size,
                                                          task.price, task.client_order_id);

        CoinbasePendingAsyncOrder pending;
        bool pending_found = false;
        {
            std::lock_guard<std::mutex> lock(adapter.pending_orders_mtx_);
            auto it = adapter.pending_orders_.find(task.client_order_id);
            if (it != adapter.pending_orders_.end()) {
                if (!resp.order_id.empty()) {
                    it->second.venue_order_id = resp.order_id;
                }
                pending = it->second;
                pending_found = true;
                if (!resp.ok || resp.have_fill ||
                    !adapter.user_ws_connected_.load(std::memory_order_relaxed)) {
                    adapter.pending_orders_.erase(it);
                }
            }
        }

        if (!pending_found || !pending.order) {
            log_event("coinbase", "async_order_drop", "missing pending handle");
            continue;
        }

        if (!resp.ok) {
            pending.order->complete_time_ns = timer::mono_ns();
            pending.order->error_msg = "REST order failed";
            async_order_status_update(pending.order, ASYNC_ORDER_REJECTED);
            log_event("coinbase", "async_reject", "client_id=%s err=%s",
                      task.client_order_id.c_str(), resp.error_msg.c_str());
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }

        if (resp.have_fill) {
            pending.order->complete_time_ns = timer::mono_ns();
            pending.order->fill.venue_id = adapter.state_.venue_id;
            if (!resp.order_id.empty()) {
                rest_helpers::safe_strcpy(pending.order->fill.order_id, resp.order_id);
            }
            rest_helpers::safe_strcpy(pending.order->fill.symbol, pending.symbol);
            rest_helpers::safe_strcpy(pending.order->fill.side, pending.side);
            pending.order->fill.size = resp.filled_size > 0.0 ? resp.filled_size : pending.qty;
            pending.order->fill.price = resp.avg_price > 0.0 ? resp.avg_price : pending.ref_price;
            pending.order->fill.ts_local = timer::mono_ns();
            async_order_status_update(pending.order, ASYNC_ORDER_FILLED);
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }

        if (!adapter.user_ws_connected_.load(std::memory_order_relaxed)) {
            pending.order->complete_time_ns = timer::mono_ns();
            pending.order->error_msg = "No user WS for fill confirmation";
            async_order_status_update(pending.order, ASYNC_ORDER_REJECTED);
            log_event("coinbase", "async_reject", "client_id=%s no user ws",
                      task.client_order_id.c_str());
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }
        // Await user WS events for final fill/cancel/reject.
    }
}

// =============================================================================
// CDP Order Submission
// =============================================================================

CoinbaseRestOrderResponse CoinbaseRestOrders::submit_cdp_order(
    CoinbaseAdapter& adapter,
    CoinbaseRestOrderType type,
    const std::string& product_id,
    const char* side, double size, double price,
    const std::string& client_order_id)
{
    CoinbaseRestOrderResponse result;

    std::lock_guard<std::mutex> rest_lock(adapter.rest_mutex_);
    if (!adapter.use_cdp_ || !adapter.ec_key_ || !adapter.rest_allow()) {
        result.error_msg = "REST not available";
        return result;
    }

    std::string path = "/api/v3/brokerage/orders";

    json order_config;
    if (type == CoinbaseRestOrderType::Market) {
        order_config["market_market_ioc"]["base_size"] = fmt_double(size);
    } else {
        order_config["limit_limit_ioc"]["base_size"] = fmt_double(size);
        order_config["limit_limit_ioc"]["limit_price"] = fmt_double(price);
    }

    json body;
    body["client_order_id"] = client_order_id;
    body["product_id"] = product_id;
    body["side"] = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    body["order_configuration"] = order_config;

    std::string body_str = body.dump();
    std::string jwt = adapter.create_jwt("POST", path);
    if (jwt.empty()) {
        result.error_msg = "JWT creation failed";
        return result;
    }

    std::string url = adapter.state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, body_str, resp,
                                                    kCoinbaseHttpOpts), resp, 200)) {
        result.error_msg = "HTTP order failed";
        return result;
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) {
        result.error_msg = "order response parse failed";
        return result;
    }

    if (j->contains("error_response")) {
        auto& err = (*j)["error_response"];
        if (err.contains("message")) {
            result.error_msg = err["message"].get<std::string>();
        } else {
            result.error_msg = "order error_response";
        }
        return result;
    }

    const json* payload = nullptr;
    if (j->contains("success_response")) {
        payload = &(*j)["success_response"];
    } else if (j->contains("order")) {
        payload = &(*j)["order"];
    } else {
        payload = &(*j);
    }

    if (payload->contains("order_id")) {
        const auto& oid = (*payload)["order_id"];
        if (oid.is_string()) {
            result.order_id = oid.get<std::string>();
        } else if (oid.is_number_integer()) {
            result.order_id = fmt_int64(oid.get<int64_t>());
        }
    } else if (payload->contains("orderId")) {
        const auto& oid = (*payload)["orderId"];
        if (oid.is_string()) {
            result.order_id = oid.get<std::string>();
        } else if (oid.is_number_integer()) {
            result.order_id = fmt_int64(oid.get<int64_t>());
        }
    }

    double filled_size = 0.0;
    double avg_price = 0.0;
    double filled_value = 0.0;
    bool have_filled_size = parse_json_double_field(*payload, "filled_size", &filled_size) ||
                            parse_json_double_field(*payload, "total_filled_size", &filled_size) ||
                            parse_json_double_field(*payload, "cumulative_quantity", &filled_size);
    bool have_avg_price = parse_json_double_field(*payload, "average_filled_price", &avg_price) ||
                          parse_json_double_field(*payload, "avg_price", &avg_price) ||
                          parse_json_double_field(*payload, "average_price", &avg_price);
    bool have_filled_value = parse_json_double_field(*payload, "filled_value", &filled_value) ||
                             parse_json_double_field(*payload, "filled_notional", &filled_value);

    if (have_filled_size) {
        result.filled_size = filled_size;
    }
    if (have_avg_price) {
        result.avg_price = avg_price;
    }
    if (result.filled_size > 0.0 && result.avg_price <= 0.0 && have_filled_value) {
        result.avg_price = filled_value / result.filled_size;
    }
    result.have_fill = (result.filled_size > 0.0 && result.avg_price > 0.0);
    result.ok = true;
    return result;
}

// =============================================================================
// Synchronous REST Order Methods
// =============================================================================

int CoinbaseRestOrders::get_balances(CoinbaseAdapter& adapter, venue_balance_t* out,
                                      size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(adapter.rest_mutex_);
    if (!adapter.use_cdp_ || !adapter.ec_key_ || !adapter.rest_allow()) {
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string path = "/api/v3/brokerage/accounts";
    std::string jwt = adapter.create_jwt("GET", path);
    if (jwt.empty()) return rest_helpers::clear_count_and_fail(n);

    std::string url = adapter.state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp,
                                                   kCoinbaseHttpOpts), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j || !j->contains("accounts")) {
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    for (const auto& acc : (*j)["accounts"]) {
        if (count >= max) break;
        if (!acc.contains("currency") || !acc.contains("available_balance")) continue;

        out[count].venue_id = adapter.state_.venue_id;
        rest_helpers::safe_strcpy(out[count].currency, acc["currency"].get<std::string>());

        if (acc["available_balance"].contains("value")) {
            out[count].free = std::stod(acc["available_balance"]["value"].get<std::string>());
        }
        if (acc.contains("hold") && acc["hold"].contains("value")) {
            out[count].locked = std::stod(acc["hold"]["value"].get<std::string>());
        }
        out[count].total = out[count].free + out[count].locked;
        out[count].ts_local = timer::mono_ns();

        if (out[count].total > 0.0) {
            count++;
        }
    }
    *n = count;
    return 0;
}

int CoinbaseRestOrders::place_market(CoinbaseAdapter& adapter, const char* sym,
                                      const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(adapter.rest_mutex_);
    if (!adapter.use_cdp_ || !adapter.ec_key_ || !adapter.rest_allow()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = adapter.symbol_to_venue(sym);

    json order_config;
    order_config["market_market_ioc"]["base_size"] = fmt_double(size);

    json body;
    body["client_order_id"] = generate_nonce();
    body["product_id"] = product_id;
    body["side"] = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    body["order_configuration"] = order_config;

    std::string body_str = body.dump();
    std::string jwt = adapter.create_jwt("POST", path);
    if (jwt.empty()) return rest_helpers::clear_and_fail(out);

    std::string url = adapter.state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, body_str, resp,
                                                    kCoinbaseHttpOpts), resp, 200)) {
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_and_fail(out);

    if (out) {
        out->venue_id = adapter.state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id,
                                       (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->size = size;
        out->ts_local = timer::mono_ns();
    }
    return 0;
}

int CoinbaseRestOrders::place_limit(CoinbaseAdapter& adapter, const char* sym,
                                     const char* side, double size, double price,
                                     venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(adapter.rest_mutex_);
    if (!adapter.use_cdp_ || !adapter.ec_key_ || !adapter.rest_allow()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = adapter.symbol_to_venue(sym);

    json order_config;
    order_config["limit_limit_gtc"]["base_size"] = fmt_double(size);
    order_config["limit_limit_gtc"]["limit_price"] = fmt_double(price);
    order_config["limit_limit_gtc"]["post_only"] = false;

    json body;
    body["client_order_id"] = generate_nonce();
    body["product_id"] = product_id;
    body["side"] = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    body["order_configuration"] = order_config;

    std::string body_str = body.dump();
    std::string jwt = adapter.create_jwt("POST", path);
    if (jwt.empty()) return rest_helpers::clear_and_fail(out);

    std::string url = adapter.state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, body_str, resp,
                                                    kCoinbaseHttpOpts), resp, 200)) {
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_and_fail(out);

    if (out) {
        out->venue_id = adapter.state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id,
                                       (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        rest_helpers::safe_strcpy(out->type, "limit");
        rest_helpers::safe_strcpy(out->status, "new");
        out->price = price;
        out->size = size;
        out->ts_local = timer::mono_ns();
    }
    return 0;
}

int CoinbaseRestOrders::place_ioc(CoinbaseAdapter& adapter, const char* sym,
                                   const char* side, double size, double price,
                                   venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(adapter.rest_mutex_);
    if (!adapter.use_cdp_ || !adapter.ec_key_ || !adapter.rest_allow()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = adapter.symbol_to_venue(sym);

    json order_config;
    order_config["limit_limit_ioc"]["base_size"] = fmt_double(size);
    order_config["limit_limit_ioc"]["limit_price"] = fmt_double(price);

    json body;
    body["client_order_id"] = generate_nonce();
    body["product_id"] = product_id;
    body["side"] = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    body["order_configuration"] = order_config;

    std::string body_str = body.dump();
    std::string jwt = adapter.create_jwt("POST", path);
    if (jwt.empty()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string url = adapter.state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts);
    if (!http_helpers::check_http_result(ret, resp, 200)) {
        log_event("coinbase", "place_ioc_failed", "status=%ld", resp.status);
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) {
        log_event("coinbase", "place_ioc_parse_error", "invalid json");
        return rest_helpers::clear_and_fail(out);
    }

    if (out) {
        out->venue_id = adapter.state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id,
                                       (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;
        out->ts_local = timer::mono_ns();
    }
    log_event("coinbase", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              product_id.c_str(), side, size, price);
    return 0;
}

int CoinbaseRestOrders::place_fok(CoinbaseAdapter& adapter, const char* sym,
                                   const char* side, double size, double price,
                                   venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(adapter.rest_mutex_);
    if (!adapter.use_cdp_ || !adapter.ec_key_ || !adapter.rest_allow()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = adapter.symbol_to_venue(sym);

    json order_config;
    order_config["limit_limit_fok"]["base_size"] = fmt_double(size);
    order_config["limit_limit_fok"]["limit_price"] = fmt_double(price);

    json body;
    body["client_order_id"] = generate_nonce();
    body["product_id"] = product_id;
    body["side"] = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    body["order_configuration"] = order_config;

    std::string body_str = body.dump();
    std::string jwt = adapter.create_jwt("POST", path);
    if (jwt.empty()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string url = adapter.state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts);
    if (!http_helpers::check_http_result(ret, resp, 200)) {
        log_event("coinbase", "place_fok_failed", "status=%ld", resp.status);
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) {
        log_event("coinbase", "place_fok_parse_error", "invalid json");
        return rest_helpers::clear_and_fail(out);
    }

    // Check if FOK was rejected (order cancelled because it couldn't fill completely)
    if (j->contains("error_response")) {
        std::string err_msg;
        if ((*j)["error_response"].contains("message")) {
            err_msg = (*j)["error_response"]["message"].get<std::string>();
        }
        log_event("coinbase", "place_fok_rejected", "sym=%s reason=%s",
                  product_id.c_str(), err_msg.c_str());
        return rest_helpers::clear_and_fail(out);
    }

    if (out) {
        out->venue_id = adapter.state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id,
                                       (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;
        out->ts_local = timer::mono_ns();
    }
    log_event("coinbase", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              product_id.c_str(), side, size, price);
    return 0;
}

int CoinbaseRestOrders::cancel_order(CoinbaseAdapter& adapter, const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(adapter.rest_mutex_);
    if (!adapter.use_cdp_ || !adapter.ec_key_ || !adapter.rest_allow()) return -1;

    std::string path = "/api/v3/brokerage/orders/batch_cancel";

    json body;
    body["order_ids"] = json::array({order_id});
    std::string body_str = body.dump();

    std::string jwt = adapter.create_jwt("POST", path);
    if (jwt.empty()) return -1;

    std::string url = adapter.state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts) != 0 ||
        resp.status != 200) {
        return -1;
    }
    return 0;
}

int CoinbaseRestOrders::get_open_orders(CoinbaseAdapter& adapter, venue_order_t* out,
                                         size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(adapter.rest_mutex_);
    if (!adapter.use_cdp_ || !adapter.ec_key_ || !adapter.rest_allow()) {
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string path = "/api/v3/brokerage/orders/historical/batch?order_status=PENDING";
    std::string jwt = adapter.create_jwt("GET", path);
    if (jwt.empty()) return rest_helpers::clear_count_and_fail(n);

    std::string url = adapter.state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp,
                                                   kCoinbaseHttpOpts), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    if (j->contains("orders")) {
        for (const auto& o : (*j)["orders"]) {
            if (count >= max) break;
            out[count].venue_id = adapter.state_.venue_id;
            if (o.contains("order_id")) {
                rest_helpers::safe_strcpy(out[count].order_id, o["order_id"].get<std::string>());
            }
            if (o.contains("product_id")) {
                rest_helpers::safe_strcpy(out[count].symbol, o["product_id"].get<std::string>());
            }
            if (o.contains("side")) {
                rest_helpers::safe_strcpy(out[count].side, o["side"].get<std::string>());
            }
            out[count].ts_local = timer::mono_ns();
            count++;
        }
    }
    *n = count;
    return 0;
}

// =============================================================================
// Asynchronous REST Order Methods
// =============================================================================

async_order_t* CoinbaseRestOrders::place_market_async(CoinbaseAdapter& adapter,
                                                       const char* symbol, const char* side,
                                                       double size, on_async_order_cb cb,
                                                       void* user) {
    if (!adapter.use_cdp_ || !adapter.ec_key_) {
        log_event("coinbase", "async_market", "CDP credentials missing");
        return nullptr;
    }

    start_worker(adapter);

    std::string product_id = adapter.symbol_to_venue(symbol);
    double ref_price = 0.0;
    {
        std::lock_guard<std::mutex> lock(adapter.state_.books_mtx);
        auto it = adapter.state_.books.find(product_id);
        if (it != adapter.state_.books.end() && it->second && it->second->is_ready()) {
            const auto& book = it->second->front();
            if (strcmp(side, "buy") == 0 && !book.asks.empty()) {
                ref_price = book.asks.begin()->first;
            } else if (!book.bids.empty()) {
                ref_price = book.bids.begin()->first;
            }
        }
    }

    static std::atomic<uint64_t> s_order_id{1};
    // Use object pool (falls back to heap if exhausted)
    async_order_t* order = adapter.order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = adapter.state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

    std::string client_order_id = generate_nonce();
    CoinbasePendingAsyncOrder pending;
    pending.order = order;
    pending.callback = cb;
    pending.user = user;
    pending.client_order_id = client_order_id;
    pending.symbol = product_id;
    pending.side = side;
    pending.ref_price = ref_price;
    pending.qty = size;
    pending.deadline_ns = order->submit_time_ns + adapter.pending_order_timeout_ns_;

    {
        std::lock_guard<std::mutex> lock(adapter.pending_orders_mtx_);
        adapter.pending_orders_[client_order_id] = pending;
    }

    CoinbaseRestOrderTask task;
    task.type = CoinbaseRestOrderType::Market;
    task.symbol = product_id;
    task.side = side;
    task.size = size;
    task.client_order_id = client_order_id;
    task.order = order;
    task.callback = cb;
    task.user = user;
    task.ref_price = ref_price;

    {
        std::lock_guard<std::mutex> lock(adapter.rest_order_mtx_);
        adapter.rest_order_queue_.push_back(std::move(task));
    }
    adapter.rest_order_cv_.notify_one();

    log_event("coinbase", "async_submit", "id=%llu sym=%s side=%s qty=%.8f",
              (unsigned long long)order->id, product_id.c_str(), side, size);
    return order;
}

async_order_t* CoinbaseRestOrders::place_ioc_async(CoinbaseAdapter& adapter,
                                                    const char* symbol, const char* side,
                                                    double size, double price,
                                                    on_async_order_cb cb, void* user) {
    if (!adapter.use_cdp_ || !adapter.ec_key_) {
        log_event("coinbase", "ioc_async", "CDP credentials missing");
        return nullptr;
    }

    start_worker(adapter);

    std::string product_id = adapter.symbol_to_venue(symbol);

    static std::atomic<uint64_t> s_order_id{1};
    // Use object pool (falls back to heap if exhausted)
    async_order_t* order = adapter.order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = adapter.state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

    std::string client_order_id = generate_nonce();
    CoinbasePendingAsyncOrder pending;
    pending.order = order;
    pending.callback = cb;
    pending.user = user;
    pending.client_order_id = client_order_id;
    pending.symbol = product_id;
    pending.side = side;
    pending.ref_price = price;
    pending.qty = size;
    pending.deadline_ns = order->submit_time_ns + adapter.pending_order_timeout_ns_;

    {
        std::lock_guard<std::mutex> lock(adapter.pending_orders_mtx_);
        adapter.pending_orders_[client_order_id] = pending;
    }

    CoinbaseRestOrderTask task;
    task.type = CoinbaseRestOrderType::IOC;
    task.symbol = product_id;
    task.side = side;
    task.size = size;
    task.price = price;
    task.client_order_id = client_order_id;
    task.order = order;
    task.callback = cb;
    task.user = user;
    task.ref_price = price;

    {
        std::lock_guard<std::mutex> lock(adapter.rest_order_mtx_);
        adapter.rest_order_queue_.push_back(std::move(task));
    }
    adapter.rest_order_cv_.notify_one();

    log_event("coinbase", "ioc_async_submit", "id=%llu sym=%s side=%s qty=%.8f price=%.8f",
              (unsigned long long)order->id, product_id.c_str(), side, size, price);
    return order;
}

int CoinbaseRestOrders::poll_async_order(CoinbaseAdapter& adapter, async_order_t* order) {
    if (!order) return ASYNC_ORDER_ERROR;
    int status = async_order_status_load(order);
    if (status != ASYNC_ORDER_PENDING) return status;

    uint64_t now = timer::mono_ns();
    if (now - order->submit_time_ns <= adapter.pending_order_timeout_ns_) {
        return async_order_status_load(order);
    }

    CoinbasePendingAsyncOrder pending;
    bool found = false;
    {
        std::lock_guard<std::mutex> lock(adapter.pending_orders_mtx_);
        for (auto it = adapter.pending_orders_.begin(); it != adapter.pending_orders_.end(); ++it) {
            if (it->second.order == order) {
                pending = std::move(it->second);
                adapter.pending_orders_.erase(it);
                found = true;
                break;
            }
        }
    }

    order->complete_time_ns = now;
    order->error_msg = "Async order timeout";
    async_order_status_update(order, ASYNC_ORDER_TIMEOUT);
    if (found && pending.callback) {
        pending.callback(order, pending.user);
    }
    return async_order_status_load(order);
}

void CoinbaseRestOrders::free_async_order(CoinbaseAdapter& adapter, async_order_t* order) {
    if (!order) return;
    {
        std::lock_guard<std::mutex> lock(adapter.pending_orders_mtx_);
        for (auto it = adapter.pending_orders_.begin(); it != adapter.pending_orders_.end(); ++it) {
            if (it->second.order == order) {
                adapter.pending_orders_.erase(it);
                break;
            }
        }
    }
    adapter.order_pool_.release(order);  // Returns to pool or deletes if heap-allocated
}

void CoinbaseRestOrders::update_pending_async_order(CoinbaseAdapter& adapter,
                                                     const order_bus::OrderEvent& ev, double leaves_qty) {
    // order_bus::OrderEvent uses char arrays, check if empty with strlen
    if (ev.client_order_id[0] == '\0' && ev.venue_order_id[0] == '\0') return;

    CoinbasePendingAsyncOrder pending;
    bool finalize = false;
    async_order_status_t final_status = ASYNC_ORDER_PENDING;

    {
        std::lock_guard<std::mutex> lock(adapter.pending_orders_mtx_);
        auto it = adapter.pending_orders_.find(ev.client_order_id);
        if (it == adapter.pending_orders_.end() && ev.venue_order_id[0] != '\0') {
            for (auto iter = adapter.pending_orders_.begin();
                 iter != adapter.pending_orders_.end(); ++iter) {
                if (iter->second.venue_order_id == ev.venue_order_id) {
                    it = iter;
                    break;
                }
            }
        }
        if (it == adapter.pending_orders_.end()) return;

        if (ev.venue_order_id[0] != '\0' && it->second.venue_order_id.empty()) {
            it->second.venue_order_id = ev.venue_order_id;
        }

        if (ev.type == order_bus::EventType::ACKED) {
            return;
        }

        if (ev.type == order_bus::EventType::PARTIAL) {
            if (it->second.order) {
                it->second.order->fill.venue_id = adapter.state_.venue_id;
                rest_helpers::safe_strcpy(it->second.order->fill.symbol, it->second.symbol);
                rest_helpers::safe_strcpy(it->second.order->fill.side, it->second.side);
                if (ev.venue_order_id[0] != '\0') {
                    rest_helpers::safe_strcpy(it->second.order->fill.order_id, ev.venue_order_id);
                }
                it->second.order->fill.size = ev.filled_qty;
                it->second.order->fill.price = ev.avg_price > 0.0 ? ev.avg_price
                                                                   : it->second.ref_price;
                it->second.order->fill.ts_local = timer::mono_ns();
            }
            return;
        }

        if (ev.type == order_bus::EventType::FILLED) {
            finalize = true;
            final_status = ASYNC_ORDER_FILLED;
        } else if (ev.type == order_bus::EventType::CANCELED || ev.type == order_bus::EventType::REJECTED) {
            finalize = true;
            final_status = ASYNC_ORDER_REJECTED;
        } else {
            return;
        }

        pending = std::move(it->second);
        adapter.pending_orders_.erase(it);
    }

    if (!finalize || !pending.order) return;

    pending.order->complete_time_ns = timer::mono_ns();
    async_order_status_update(pending.order, final_status);

    if (final_status == ASYNC_ORDER_FILLED) {
        pending.order->fill.venue_id = adapter.state_.venue_id;
        if (ev.venue_order_id[0] != '\0') {
            rest_helpers::safe_strcpy(pending.order->fill.order_id, ev.venue_order_id);
        } else if (!pending.venue_order_id.empty()) {
            rest_helpers::safe_strcpy(pending.order->fill.order_id, pending.venue_order_id);
        }
        rest_helpers::safe_strcpy(pending.order->fill.symbol, pending.symbol);
        rest_helpers::safe_strcpy(pending.order->fill.side, pending.side);
        pending.order->fill.size = ev.filled_qty > 0.0 ? ev.filled_qty : pending.qty;
        pending.order->fill.price = ev.avg_price > 0.0 ? ev.avg_price : pending.ref_price;
        pending.order->fill.ts_local = timer::mono_ns();
    } else {
        pending.order->error_msg = "Order rejected/canceled";
    }

    if (pending.callback) {
        pending.callback(pending.order, pending.user);
    }
    (void)leaves_qty;
}

} // namespace adapter
