// coinbase_adapter_trading.cpp - Coinbase REST trading operations
// Split from coinbase_adapter.cpp for modularity

#include "coinbase_adapter.h"
#include "http/us_http_client.h"
#include "http/http_helpers.h"
#include "parsing/json_helpers.h"
#include "http/rest_helpers.h"
#include "coinbase_nonce.h"
#include "coinbase_http_utils.h"
#include "parsing/fast_format.h"
#include "parsing/fast_parser.h"
#include "order_event_bus.h"
#include "utils/logger.h"
#include "tsc_timer.h"
#include "core/config/params.h"
#include <nlohmann/json.hpp>
#include <cstdio>

using json = nlohmann::json;

namespace adapter {

namespace {
inline void log_http_failure(const char* event, int ret, const HttpResponse& resp) {
    std::string preview = resp.body.substr(0, params::buffers::HTTP_BODY_PREVIEW_CHARS);
    log_warn("coinbase", event, "ret=%d status=%ld body=%s", ret, resp.status, preview.c_str());
}

inline void log_orders_http_failure(const char* op, int ret, const HttpResponse& resp) {
    std::string preview = resp.body.substr(0, params::buffers::HTTP_BODY_PREVIEW_CHARS);
    log_warn("coinbase", "orders_http_error", "op=%s ret=%d status=%ld body=%s",
              op, ret, resp.status, preview.c_str());
}

inline void log_parse_error(const char* event, const char* err, const std::string& body) {
    std::string preview = body.substr(0, params::buffers::HTTP_BODY_PREVIEW_CHARS);
    log_warn("coinbase", event, "%s body=%s", err, preview.c_str());
}

inline void log_parse_missing(const char* event, const char* missing, const std::string& body) {
    std::string preview = body.substr(0, params::buffers::HTTP_BODY_PREVIEW_CHARS);
    log_warn("coinbase", event, "missing=%s body=%s", missing, preview.c_str());
}
} // namespace

// =============================================================================
// REST Trading
// =============================================================================

int CoinbaseAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow("accounts")) {
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string path = coinbase::kPathAccounts;
    std::string jwt = create_jwt("GET", path);
    if (jwt.empty()) {
        log_warn("coinbase", "balances_jwt_failed", "path=%s", path.c_str());
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string url = state_.rest_url + path;
    const auto& headers = coinbase::auth_headers(jwt);

    HttpResponse resp;
    int ret = us_http_get(url.c_str(), headers, resp, coinbase::http_opts());
    if (!http_helpers::check_http_result(ret, resp)) {
        log_http_failure("accounts_http_error", ret, resp);
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) {
        log_parse_error("accounts_parse_error", j.error.c_str(), resp.body);
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!j->contains("accounts")) {
        log_parse_missing("accounts_parse_missing", "accounts", resp.body);
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    for (const auto& acc : (*j)["accounts"]) {
        if (count >= max) break;
        if (!acc.contains("currency") || !acc.contains("available_balance")) continue;

        out[count].venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out[count].currency, acc["currency"].get<std::string>());

        if (acc["available_balance"].contains("value")) {
            const auto& v = acc["available_balance"]["value"];
            if (v.is_string()) {
                fast_parse::parse_double(v.get_ref<const std::string&>(), out[count].free);
            } else if (v.is_number()) {
                out[count].free = v.get<double>();
            }
        }
        if (acc.contains("hold") && acc["hold"].contains("value")) {
            const auto& v = acc["hold"]["value"];
            if (v.is_string()) {
                fast_parse::parse_double(v.get_ref<const std::string&>(), out[count].locked);
            } else if (v.is_number()) {
                out[count].locked = v.get<double>();
            }
        }
        out[count].total = out[count].free + out[count].locked;
        out[count].ts_local = tsc_cycles();

        if (out[count].total > 0.0) {
            count++;
        }
    }
    *n = count;
    return 0;
}

int CoinbaseAdapter::place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow("orders_market")) return rest_helpers::clear_and_fail(out);

    std::string path = coinbase::kPathOrders;
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = coinbase::generate_nonce();
    const char* side_str = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    auto size_sv = fast_fmt::qty(size);

    // Fast nested JSON body building
    char body_buf[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    snprintf(body_buf, sizeof(body_buf),
        R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"market_market_ioc":{"base_size":"%.*s"}}})",
        client_oid.c_str(), product_id.c_str(), side_str,
        (int)size_sv.size(), size_sv.data());
    std::string body_str(body_buf);
    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) return rest_helpers::clear_and_fail(out);

    std::string url = state_.rest_url + path;
    const auto& headers = coinbase::auth_headers(jwt);

    HttpResponse resp;
    int ret = us_http_post(url.c_str(), headers, body_str, resp, coinbase::http_opts());
    if (!http_helpers::check_http_result(ret, resp)) {
        log_orders_http_failure("place_market", ret, resp);
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_and_fail(out);

    if (out) {
        out->venue_id = state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id, (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->size = size;
        out->ts_local = tsc_cycles();
    }
    return 0;
}

int CoinbaseAdapter::place_limit_impl(const char* sym, const char* side, double size,
                                       double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow("orders_limit")) return rest_helpers::clear_and_fail(out);

    std::string path = coinbase::kPathOrders;
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = coinbase::generate_nonce();
    const char* side_str = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    auto size_sv = fast_fmt::qty(size);
    auto price_sv = fast_fmt::price(price);

    // Fast nested JSON body building
    char body_buf[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    snprintf(body_buf, sizeof(body_buf),
        R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"limit_limit_gtc":{"base_size":"%.*s","limit_price":"%.*s","post_only":false}}})",
        client_oid.c_str(), product_id.c_str(), side_str,
        (int)size_sv.size(), size_sv.data(),
        (int)price_sv.size(), price_sv.data());
    std::string body_str(body_buf);
    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) return rest_helpers::clear_and_fail(out);

    std::string url = state_.rest_url + path;
    const auto& headers = coinbase::auth_headers(jwt);

    HttpResponse resp;
    int ret = us_http_post(url.c_str(), headers, body_str, resp, coinbase::http_opts());
    if (!http_helpers::check_http_result(ret, resp)) {
        log_orders_http_failure("place_limit", ret, resp);
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_and_fail(out);

    if (out) {
        out->venue_id = state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id, (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        rest_helpers::safe_strcpy(out->type, "limit");
        rest_helpers::safe_strcpy(out->status, "new");
        out->price = price;
        out->size = size;
        out->ts_local = tsc_cycles();
    }
    return 0;
}

int CoinbaseAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow("orders_cancel")) return -1;

    std::string path = coinbase::kPathOrdersBatchCancel;

    char body_buf[params::buffers::TEMP_FORMAT_BUFFER_LARGE];
    int body_len = snprintf(body_buf, sizeof(body_buf),
                            R"({"order_ids":["%s"]})", order_id);
    if (body_len <= 0) return -1;
    std::string body_str(body_buf, static_cast<size_t>(body_len));

    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) return -1;

    std::string url = state_.rest_url + path;
    const auto& headers = coinbase::auth_headers(jwt);

    HttpResponse resp;
    int ret = us_http_post(url.c_str(), headers, body_str, resp, coinbase::http_opts());
    if (ret != 0 || resp.status != params::http::STATUS_OK) {
        log_orders_http_failure("cancel_order", ret, resp);
        return -1;
    }
    return 0;
}

int CoinbaseAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow("orders_open")) {
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string path = coinbase::kPathOrdersHistoricalBatch;
    std::string jwt = create_jwt("GET", path);
    if (jwt.empty()) {
        log_warn("coinbase", "orders_jwt_failed", "path=%s", path.c_str());
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string url = state_.rest_url + path;
    const auto& headers = coinbase::auth_headers(jwt);

    HttpResponse resp;
    int ret = us_http_get(url.c_str(), headers, resp, coinbase::http_opts());
    if (!http_helpers::check_http_result(ret, resp)) {
        log_orders_http_failure("get_open_orders", ret, resp);
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) {
        log_parse_error("orders_parse_error", j.error.c_str(), resp.body);
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!j->contains("orders")) {
        log_parse_missing("orders_parse_missing", "orders", resp.body);
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    for (const auto& o : (*j)["orders"]) {
        if (count >= max) break;
        if (o.contains("status")) {
            const std::string status = o["status"].get<std::string>();
            if (!(status == "PENDING" || status == "OPEN" || status == "QUEUED" || status == "CANCEL_QUEUED")) {
                continue;
            }
        }
        out[count].venue_id = state_.venue_id;
        if (o.contains("order_id")) {
            rest_helpers::safe_strcpy(out[count].order_id, o["order_id"].get<std::string>());
        }
        if (o.contains("product_id")) {
            rest_helpers::safe_strcpy(out[count].symbol, o["product_id"].get<std::string>());
        }
        if (o.contains("side")) {
            rest_helpers::safe_strcpy(out[count].side, o["side"].get<std::string>());
        }
        out[count].ts_local = tsc_cycles();
        count++;
    }
    *n = count;
    return 0;
}

// =============================================================================
// IOC / FOK Orders
// =============================================================================

int CoinbaseAdapter::place_ioc_impl(const char* sym, const char* side, double size,
                                     double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow("orders_ioc")) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string path = coinbase::kPathOrders;
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = coinbase::generate_nonce();
    const char* side_str = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    auto size_sv = fast_fmt::qty(size);
    auto price_sv = fast_fmt::price(price);

    // Fast nested JSON body building (IOC)
    char body_buf[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    snprintf(body_buf, sizeof(body_buf),
        R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"limit_limit_ioc":{"base_size":"%.*s","limit_price":"%.*s"}}})",
        client_oid.c_str(), product_id.c_str(), side_str,
        (int)size_sv.size(), size_sv.data(),
        (int)price_sv.size(), price_sv.data());
    std::string body_str(body_buf);
    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string url = state_.rest_url + path;
    const auto& headers = coinbase::auth_headers(jwt);

    HttpResponse resp;
    int ret = us_http_post(url.c_str(), headers, body_str, resp, coinbase::http_opts());
    if (!http_helpers::check_http_result(ret, resp)) {
        std::string preview = resp.body.substr(0, params::buffers::HTTP_BODY_PREVIEW_CHARS);
        log_event("coinbase", "place_ioc_failed", "ret=%d status=%ld body=%s", ret, resp.status, preview.c_str());
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) {
        log_event("coinbase", "place_ioc_parse_error", "invalid json");
        return rest_helpers::clear_and_fail(out);
    }

    if (out) {
        out->venue_id = state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id, (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;  // Requested size; actual fill may be partial
        out->ts_local = tsc_cycles();
    }
    log_event("coinbase", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              product_id.c_str(), side, size, price);
    return 0;
}

int CoinbaseAdapter::place_fok_impl(const char* sym, const char* side, double size,
                                     double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow("orders_fok")) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string path = coinbase::kPathOrders;
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = coinbase::generate_nonce();
    const char* side_str = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    auto size_sv = fast_fmt::qty(size);
    auto price_sv = fast_fmt::price(price);

    // Fast nested JSON body building (FOK)
    char body_buf[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    snprintf(body_buf, sizeof(body_buf),
        R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"limit_limit_fok":{"base_size":"%.*s","limit_price":"%.*s"}}})",
        client_oid.c_str(), product_id.c_str(), side_str,
        (int)size_sv.size(), size_sv.data(),
        (int)price_sv.size(), price_sv.data());
    std::string body_str(body_buf);
    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string url = state_.rest_url + path;
    const auto& headers = coinbase::auth_headers(jwt);

    HttpResponse resp;
    int ret = us_http_post(url.c_str(), headers, body_str, resp, coinbase::http_opts());
    if (!http_helpers::check_http_result(ret, resp)) {
        std::string preview = resp.body.substr(0, params::buffers::HTTP_BODY_PREVIEW_CHARS);
        log_event("coinbase", "place_fok_failed", "ret=%d status=%ld body=%s", ret, resp.status, preview.c_str());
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
        return rest_helpers::clear_and_fail(out);  // FOK rejected - could not fill completely
    }

    if (out) {
        out->venue_id = state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id, (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;  // FOK fills completely or not at all
        out->ts_local = tsc_cycles();
    }
    log_event("coinbase", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              product_id.c_str(), side, size, price);
    return 0;
}

// =============================================================================
// Async Orders via REST Queue (non-blocking)
// =============================================================================

async_order_t* CoinbaseAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                        double size, on_async_order_cb cb, void* user) {
    if (!ec_key_) {
        log_event("coinbase", "async_market", "CDP credentials missing");
        return nullptr;
    }

    start_rest_order_worker();

    std::string product_id = symbol_to_venue(symbol);
    double ref_price = 0.0;
    {
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        auto it = state_.books.find(product_id);
        if (it != state_.books.end() && it->second && it->second->is_ready()) {
            const auto& book = it->second->front();
            if (strcmp(side, "buy") == 0 && !book.asks_empty()) {
                ref_price = book.best_ask();
            } else if (!book.bids_empty()) {
                ref_price = book.best_bid();
            }
        }
    }

    RequestId req_id = next_request_id();
    // Use object pool (falls back to heap if exhausted)
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = req_id.seq;
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = tsc_cycles();
    order->user_data = user;

    std::string client_order_id(req_id.view());
    PendingAsyncOrder pending;
    pending.order = order;
    pending.callback = cb;
    pending.user = user;
    rest_helpers::safe_strcpy(pending.client_order_id, client_order_id);
    rest_helpers::safe_strcpy(pending.symbol, product_id);
    rest_helpers::safe_strcpy(pending.side, side);
    pending.ref_price = ref_price;
    pending.qty = size;
    pending.deadline_ns = order->submit_time_ns + pending_order_timeout_ns_;

    {
        std::lock_guard<std::mutex> lock(pending_orders_mtx_);
        if (!add_pending(req_id.seq, std::move(pending))) {
            order->complete_time_ns = tsc_cycles();
            order->error_msg = "Pending ring full";
            async_order_status_update(order, ASYNC_ORDER_ERROR);
            if (cb) cb(order, user);
            return order;
        }
    }

    RestOrderTask task;
    task.type = RestOrderType::Market;
    task.symbol = product_id;
    task.side = side;
    task.size = size;
    task.client_order_id = client_order_id;
    task.order = order;
    task.callback = cb;
    task.user = user;
    task.ref_price = ref_price;

    {
        std::lock_guard<std::mutex> lock(rest_order_mtx_);
        rest_order_queue_.push_back(std::move(task));
    }
    rest_order_cv_.notify_one();

    log_event("coinbase", "async_submit", "id=%llu sym=%s side=%s qty=%.8f",
              (unsigned long long)order->id, product_id.c_str(), side, size);
    return order;
}

async_order_t* CoinbaseAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                     double size, double price,
                                                     on_async_order_cb cb, void* user) {
    if (!ec_key_) {
        log_event("coinbase", "ioc_async", "CDP credentials missing");
        return nullptr;
    }

    start_rest_order_worker();

    std::string product_id = symbol_to_venue(symbol);

    RequestId req_id = next_request_id();
    // Use object pool (falls back to heap if exhausted)
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = req_id.seq;
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = tsc_cycles();
    order->user_data = user;

    std::string client_order_id(req_id.view());
    PendingAsyncOrder pending;
    pending.order = order;
    pending.callback = cb;
    pending.user = user;
    rest_helpers::safe_strcpy(pending.client_order_id, client_order_id);
    rest_helpers::safe_strcpy(pending.symbol, product_id);
    rest_helpers::safe_strcpy(pending.side, side);
    pending.ref_price = price;
    pending.qty = size;
    pending.deadline_ns = order->submit_time_ns + pending_order_timeout_ns_;

    {
        std::lock_guard<std::mutex> lock(pending_orders_mtx_);
        if (!add_pending(req_id.seq, std::move(pending))) {
            order->complete_time_ns = tsc_cycles();
            order->error_msg = "Pending ring full";
            async_order_status_update(order, ASYNC_ORDER_ERROR);
            if (cb) cb(order, user);
            return order;
        }
    }

    RestOrderTask task;
    task.type = RestOrderType::IOC;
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
        std::lock_guard<std::mutex> lock(rest_order_mtx_);
        rest_order_queue_.push_back(std::move(task));
    }
    rest_order_cv_.notify_one();

    log_event("coinbase", "ioc_async_submit", "id=%llu sym=%s side=%s qty=%.8f price=%.8f",
              (unsigned long long)order->id, product_id.c_str(), side, size, price);
    return order;
}

int CoinbaseAdapter::poll_async_order_impl(async_order_t* order) {
    if (!order) return ASYNC_ORDER_ERROR;
    int status = async_order_status_load(order);
    if (status != ASYNC_ORDER_PENDING) return status;

    uint64_t now = tsc_cycles();
    if (tsc_to_ns_fast(now - order->submit_time_ns) <= pending_order_timeout_ns_) {
        return async_order_status_load(order);
    }

    PendingAsyncOrder pending;
    bool found = false;
    {
        std::lock_guard<std::mutex> lock(pending_orders_mtx_);
        found = remove_pending(order->id, pending);
    }

    order->complete_time_ns = now;
    order->error_msg = "Async order timeout";
    async_order_status_update(order, ASYNC_ORDER_TIMEOUT);
    if (found && pending.callback) {
        pending.callback(order, pending.user);
    }
    return async_order_status_load(order);
}

void CoinbaseAdapter::free_async_order_impl(async_order_t* order) {
    if (!order) return;
    {
        std::lock_guard<std::mutex> lock(pending_orders_mtx_);
        PendingAsyncOrder pending;
        remove_pending(order->id, pending);
    }
    order_pool_.release(order);  // Returns to pool or deletes if heap-allocated
}

void CoinbaseAdapter::update_pending_async_order(const OrderEvent& ev, double leaves_qty) {
    if (ev.client_order_id.empty() && ev.venue_order_id.empty()) return;

    PendingAsyncOrder pending;
    bool finalize = false;
    async_order_status_t final_status = ASYNC_ORDER_PENDING;

    {
        std::lock_guard<std::mutex> lock(pending_orders_mtx_);
        uint64_t seq = 0;
        PendingSlot* slot = nullptr;
        if (!ev.client_order_id.empty()) {
            if (fast_parse::parse_uint64(ev.client_order_id, seq)) {
                slot = find_pending_slot(seq);
            }
        }
        if (!slot && !ev.venue_order_id.empty()) {
            if (venue_index_find(ev.venue_order_id, seq)) {
                slot = find_pending_slot(seq);
            }
        }
        if (!slot) return;

        PendingAsyncOrder& cur = slot->order;
        if (!ev.venue_order_id.empty() && cur.venue_order_id[0] == '\0') {
            rest_helpers::safe_strcpy(cur.venue_order_id, ev.venue_order_id);
            venue_index_insert(cur.venue_order_id, slot->seq);
        }

        if (ev.type == OrderEventType::ACKED) {
            return;
        }

        if (ev.type == OrderEventType::PARTIAL) {
            if (cur.order) {
                cur.order->fill.venue_id = state_.venue_id;
                rest_helpers::safe_strcpy(cur.order->fill.symbol, cur.symbol);
                rest_helpers::safe_strcpy(cur.order->fill.side, cur.side);
                if (!ev.venue_order_id.empty()) {
                    rest_helpers::safe_strcpy(cur.order->fill.order_id, ev.venue_order_id);
                }
                cur.order->fill.size = ev.filled_qty;
                cur.order->fill.price = ev.avg_price > 0.0 ? ev.avg_price : cur.ref_price;
                cur.order->fill.ts_local = tsc_cycles();
            }
            return;
        }

        if (ev.type == OrderEventType::FILLED) {
            finalize = true;
            final_status = ASYNC_ORDER_FILLED;
        } else if (ev.type == OrderEventType::CANCELED || ev.type == OrderEventType::REJECTED) {
            finalize = true;
            final_status = ASYNC_ORDER_REJECTED;
        } else {
            return;
        }

        seq = slot->seq;
        remove_pending(seq, pending);
    }

    if (!finalize || !pending.order) return;

    pending.order->complete_time_ns = tsc_cycles();
    async_order_status_update(pending.order, final_status);

    if (final_status == ASYNC_ORDER_FILLED) {
        pending.order->fill.venue_id = state_.venue_id;
        if (!ev.venue_order_id.empty()) {
            rest_helpers::safe_strcpy(pending.order->fill.order_id, ev.venue_order_id);
        } else if (pending.venue_order_id[0] != '\0') {
            rest_helpers::safe_strcpy(pending.order->fill.order_id, pending.venue_order_id);
        }
        rest_helpers::safe_strcpy(pending.order->fill.symbol, pending.symbol);
        rest_helpers::safe_strcpy(pending.order->fill.side, pending.side);
        pending.order->fill.size = ev.filled_qty > 0.0 ? ev.filled_qty : pending.qty;
        pending.order->fill.price = ev.avg_price > 0.0 ? ev.avg_price : pending.ref_price;
        pending.order->fill.ts_local = tsc_cycles();
    } else {
        pending.order->error_msg = "Order rejected/canceled";
    }

    if (pending.callback) {
        pending.callback(pending.order, pending.user);
    }
    (void)leaves_qty;
}

} // namespace adapter
