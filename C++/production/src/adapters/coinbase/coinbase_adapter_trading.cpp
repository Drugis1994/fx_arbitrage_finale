// coinbase_adapter_trading.cpp - Coinbase REST trading operations
// Split from coinbase_adapter.cpp for modularity

#include "coinbase_adapter.h"
#include "http/http_client.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "parsing/fast_format.h"
#include "parsing/fast_parser.h"
#include "order_event_bus.h"
#include "utils/logger.h"
#include "tsc_timer.h"
#include "utils/ticks.h"
#include "core/config/params.h"
#include <random>

namespace adapter {

// Coinbase CDP requires HTTP/1.1 (HTTP/2 causes ALPN negotiation issues)
static const HttpOptions kCoinbaseHttpOpts = {
    .connect_timeout_ms = params::venues::coinbase::CONNECT_TIMEOUT_MS,
    .request_timeout_ms = params::venues::coinbase::REQUEST_TIMEOUT_MS,
    .verify_tls = true,
    .verbose = false,
    .force_http11 = true          // Critical: Coinbase CDP needs HTTP/1.1
};

static std::string generate_nonce() {
    static constexpr char kHexChars[] = "0123456789abcdef";
    std::random_device rd;
    std::mt19937 gen(rd());
    constexpr size_t kHexCharsLen = sizeof(kHexChars) - 1;
    std::uniform_int_distribution<size_t> dis(0, kHexCharsLen - 1);
    constexpr size_t kNonceLen = params::buffers::UUID_HEX_LENGTH;
    char buf[params::buffers::UUID_BUFFER_SIZE];
    for (size_t i = 0; i < kNonceLen; ++i) {
        buf[i] = kHexChars[dis(gen)];
    }
    buf[kNonceLen] = '\0';
    return std::string(buf, kNonceLen);
}

static bool parse_error_response(simdjson::dom::element& doc, std::string& out) {
    simdjson::dom::element err;
    if (!doc["error_response"].get(err)) {
        std::string_view msg_sv;
        if (!err["message"].get_string().get(msg_sv)) {
            out.assign(msg_sv.data(), msg_sv.size());
        } else {
            out = "order error_response";
        }
        return true;
    }
    return false;
}

static bool extract_order_id(simdjson::dom::element& doc, std::string& out) {
    simdjson::dom::element payload = doc;
    simdjson::dom::element temp;
    if (!doc["success_response"].get(temp)) {
        payload = temp;
    } else if (!doc["order"].get(temp)) {
        payload = temp;
    }

    auto oid = payload["order_id"];
    if (oid.error()) {
        oid = payload["orderId"];
    }
    if (!oid.error()) {
        std::string_view sv;
        if (!oid.get_string().get(sv)) {
            out.assign(sv.data(), sv.size());
            return true;
        }
        int64_t id = 0;
        if (!oid.get_int64().get(id)) {
            out.assign(fast_fmt::i64(id));
            return true;
        }
    }
    return false;
}

// =============================================================================
// REST Trading
// =============================================================================

int CoinbaseAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) {
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string path = "/api/v3/brokerage/accounts";
    std::string jwt = create_jwt("GET", path);
    if (jwt.empty()) return rest_helpers::clear_count_and_fail(n);

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp, kCoinbaseHttpOpts), resp)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    simdjson::dom::array accounts;
    if (doc["accounts"].get_array().get(accounts)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto parse_value = [](simdjson::dom::element& parent, const char* key) {
        double amount = 0.0;
        simdjson::dom::element node;
        if (parent[key].get(node)) return amount;
        auto val = node["value"];
        if (!val.error()) {
            if (!val.get_double().get(amount)) return amount;
            std::string_view sv;
            if (!val.get_string().get(sv)) {
                fast_parse::parse_double(sv, amount);
            }
        }
        return amount;
    };

    size_t count = 0;
    for (simdjson::dom::element acc : accounts) {
        if (count >= max) break;
        std::string_view ccy_sv;
        if (acc["currency"].get_string().get(ccy_sv)) continue;

        out[count].venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out[count].currency, ccy_sv);
        out[count].free = parse_value(acc, "available_balance");
        out[count].locked = parse_value(acc, "hold");
        out[count].total = out[count].free + out[count].locked;
        out[count].ts_local_cycles = tsc_cycles();

        if (out[count].total > 0.0) {
            count++;
        }
    }
    *n = count;
    return 0;
}

int CoinbaseAdapter::place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = generate_nonce();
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
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts), resp)) {
        return rest_helpers::clear_and_fail(out);
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string err_msg;
    if (parse_error_response(doc, err_msg)) {
        return rest_helpers::clear_and_fail(out);
    }

    if (out) {
        out->venue_id = state_.venue_id;
        std::string order_id;
        if (extract_order_id(doc, order_id)) {
            rest_helpers::safe_strcpy(out->order_id, order_id);
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->size = size;
        out->ts_local_cycles = tsc_cycles();
    }
    return 0;
}

int CoinbaseAdapter::place_limit_impl(const char* sym, const char* side, double size,
                                       double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = generate_nonce();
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
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts), resp)) {
        return rest_helpers::clear_and_fail(out);
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string err_msg;
    if (parse_error_response(doc, err_msg)) {
        return rest_helpers::clear_and_fail(out);
    }

    if (out) {
        out->venue_id = state_.venue_id;
        std::string order_id;
        if (extract_order_id(doc, order_id)) {
            rest_helpers::safe_strcpy(out->order_id, order_id);
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        rest_helpers::safe_strcpy(out->type, "limit");
        rest_helpers::safe_strcpy(out->status, "new");
        out->price = price;
        out->size = size;
        out->ts_local_cycles = tsc_cycles();
    }
    return 0;
}

int CoinbaseAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) return -1;

    std::string path = "/api/v3/brokerage/orders/batch_cancel";

    char body_buf[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
    int body_len = snprintf(body_buf, sizeof(body_buf), R"({"order_ids":["%s"]})", order_id);
    std::string body_str;
    if (body_len > 0) {
        body_str.assign(body_buf, static_cast<size_t>(body_len));
    } else {
        body_str = "{}";
    }

    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) return -1;

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts) != 0 || resp.status != params::http::STATUS_OK) {
        return -1;
    }
    return 0;
}

int CoinbaseAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) {
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string path = "/api/v3/brokerage/orders/historical/batch?order_status=PENDING";
    std::string jwt = create_jwt("GET", path);
    if (jwt.empty()) return rest_helpers::clear_count_and_fail(n);

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp, kCoinbaseHttpOpts), resp)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    simdjson::dom::array orders;
    if (!doc["orders"].get_array().get(orders)) {
        for (simdjson::dom::element o : orders) {
            if (count >= max) break;
            out[count].venue_id = state_.venue_id;
            std::string_view sv;
            if (!o["order_id"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].order_id, sv);
            if (!o["product_id"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].symbol, sv);
            if (!o["side"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].side, sv);
            out[count].ts_local_cycles = tsc_cycles();
            count++;
        }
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
    if (!ec_key_ || !rest_allow()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = generate_nonce();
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
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts);
    if (!http_helpers::check_http_result(ret, resp)) {
        log_event("coinbase", "place_ioc_failed", "status=%ld", resp.status);
        return rest_helpers::clear_and_fail(out);
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("coinbase", "place_ioc_parse_error", "invalid json");
        return rest_helpers::clear_and_fail(out);
    }

    std::string err_msg;
    if (parse_error_response(doc, err_msg)) {
        log_event("coinbase", "place_ioc_rejected", "sym=%s reason=%s",
                  product_id.c_str(), err_msg.c_str());
        return rest_helpers::clear_and_fail(out);
    }

    if (out) {
        out->venue_id = state_.venue_id;
        std::string order_id;
        if (extract_order_id(doc, order_id)) {
            rest_helpers::safe_strcpy(out->order_id, order_id);
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;  // Requested size; actual fill may be partial
        out->ts_local_cycles = tsc_cycles();
    }
    log_event("coinbase", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              product_id.c_str(), side, size, price);
    return 0;
}

int CoinbaseAdapter::place_fok_impl(const char* sym, const char* side, double size,
                                     double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = generate_nonce();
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
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts);
    if (!http_helpers::check_http_result(ret, resp)) {
        log_event("coinbase", "place_fok_failed", "status=%ld", resp.status);
        return rest_helpers::clear_and_fail(out);
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("coinbase", "place_fok_parse_error", "invalid json");
        return rest_helpers::clear_and_fail(out);
    }

    // Check if FOK was rejected (order cancelled because it couldn't fill completely)
    std::string err_msg;
    if (parse_error_response(doc, err_msg)) {
        log_event("coinbase", "place_fok_rejected", "sym=%s reason=%s",
                  product_id.c_str(), err_msg.c_str());
        return rest_helpers::clear_and_fail(out);  // FOK rejected - could not fill completely
    }

    if (out) {
        out->venue_id = state_.venue_id;
        std::string order_id;
        if (extract_order_id(doc, order_id)) {
            rest_helpers::safe_strcpy(out->order_id, order_id);
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;  // FOK fills completely or not at all
        out->ts_local_cycles = tsc_cycles();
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
    (void)symbol;
    (void)side;
    (void)size;
    (void)cb;
    (void)user;
    log_event("coinbase", "async_market_disabled", "OrderSocketExecutor only");
    return nullptr;
}

async_order_t* CoinbaseAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                     double size, double price,
                                                     on_async_order_cb cb, void* user) {
    (void)symbol;
    (void)side;
    (void)size;
    (void)price;
    (void)cb;
    (void)user;
    log_event("coinbase", "async_ioc_disabled", "OrderSocketExecutor only");
    return nullptr;
}

int CoinbaseAdapter::poll_async_order_impl(async_order_t* order) {
    if (!order) return ASYNC_ORDER_ERROR;
    return async_order_status_load(order);
}

void CoinbaseAdapter::free_async_order_impl(async_order_t* order) {
    if (!order) return;
    order_pool_.release(order);
}

void CoinbaseAdapter::update_pending_async_order(const OrderEvent& ev, double leaves_qty) {
    (void)ev;
    (void)leaves_qty;
}

} // namespace adapter
