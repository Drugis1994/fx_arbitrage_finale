// kucoin_rest_orders.cpp - KuCoin REST order operations
// Split from kucoin_adapter.cpp for modularity

#include "kucoin_adapter.h"
#include "http/http_client.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "parsing/fast_format.h"
#include "parsing/fast_parser.h"
#include "utils/logger.h"
#include "tsc_timer.h"
#include "core/config/params.h"
#include <random>

namespace adapter {

// =============================================================================
// Helper Functions
// =============================================================================

static std::string generate_uuid() {
    std::random_device rd;
    std::mt19937_64 gen(rd());
    std::uniform_int_distribution<uint64_t> dis;
    char buf[params::buffers::KUCOIN_NONCE_BUFFER_SIZE];
    uint64_t a = dis(gen), b = dis(gen);
    snprintf(buf, sizeof(buf), "%08x-%04x-%04x-%04x-%012llx",
             (uint32_t)(a >> 32), (uint16_t)((a >> 16) & 0xFFFF),
             (uint16_t)(a & 0xFFFF) | 0x4000,
             (uint16_t)((b >> 48) & 0x3FFF) | 0x8000,
             (unsigned long long)(b & 0xFFFFFFFFFFFFULL));
    return buf;
}

// =============================================================================
// Get Balances
// =============================================================================

int KucoinAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);

    // Use HF (High-Frequency) account for lower latency
    // See: https://www.kucoin.com/docs/rest/account/account/get-account-list-spot-margin-trade-hf
    std::string path = "/api/v1/accounts?type=trade_hf";
    std::string url = state_.rest_url + path;
    auto headers = auth_headers("GET", path, "");

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp), resp)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) ||
        code_sv != params::venues::kucoin::SUCCESS_CODE) {
        return rest_helpers::clear_count_and_fail(n);
    }

    simdjson::dom::array data_arr;
    if (doc["data"].get_array().get(data_arr)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    for (simdjson::dom::element acc : data_arr) {
        if (count >= max) break;
        std::string_view acc_type_sv;
        if (acc["type"].get_string().get(acc_type_sv)) continue;
        // Accept both "trade" (legacy) and "trade_hf" (high-frequency) accounts
        if (acc_type_sv != "trade" && acc_type_sv != "trade_hf") continue;

        double avail = fast_json::dom_get_double_str(acc, "available");
        double holds = fast_json::dom_get_double_str(acc, "holds");
        if (avail > 0.0 || holds > 0.0) {
            out[count].venue_id = state_.venue_id;
            std::string_view ccy_sv;
            if (!acc["currency"].get_string().get(ccy_sv)) {
                rest_helpers::safe_strcpy(out[count].currency, std::string(ccy_sv));
            }
            out[count].free = avail;
            out[count].locked = holds;
            out[count].total = avail + holds;
            out[count].ts_local_cycles = tsc_cycles();
            count++;
        }
    }
    *n = count;
    return 0;
}

// =============================================================================
// Place Market Order
// =============================================================================

int KucoinAdapter::place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty() || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string kc_sym = symbol_to_venue(sym);
    // HF (High-Frequency) endpoint for lower latency
    // See: https://www.kucoin.com/docs/rest/spot-trading/spot-hf-trade-pro-account/place-hf-order
    std::string path = "/api/v1/hf/orders";
    std::string client_oid = generate_uuid();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("clientOid", client_oid);
    jb.add_string("symbol", kc_sym);
    jb.add_string_literal("side", (strcmp(side, "buy") == 0) ? "buy" : "sell");
    jb.add_string_literal("type", "market");
    jb.add_string("size", fast_fmt::qty(size));
    std::string body_str(jb.finish());
    auto headers = auth_headers("POST", path, body_str);
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        return rest_helpers::clear_and_fail(out);
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return rest_helpers::clear_and_fail(out);
    }
    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) ||
        code_sv != params::venues::kucoin::SUCCESS_CODE) {
        return rest_helpers::clear_and_fail(out);
    }
    if (out) {
        out->venue_id = state_.venue_id;
        simdjson::dom::element data;
        if (!doc["data"].get(data)) {
            std::string_view id_sv;
            if (!data["orderId"].get_string().get(id_sv)) {
                rest_helpers::safe_strcpy(out->order_id, std::string(id_sv));
            }
        }
        rest_helpers::safe_strcpy(out->symbol, kc_sym);
        rest_helpers::safe_strcpy(out->side, side);
        out->size = size;
        out->ts_local_cycles = tsc_cycles();
    }
    return 0;
}

// =============================================================================
// Place Limit Order
// =============================================================================

int KucoinAdapter::place_limit_impl(const char* sym, const char* side, double size,
                                     double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty() || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string kc_sym = symbol_to_venue(sym);
    // HF (High-Frequency) endpoint for lower latency
    std::string path = "/api/v1/hf/orders";
    std::string client_oid = generate_uuid();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("clientOid", client_oid);
    jb.add_string("symbol", kc_sym);
    jb.add_string_literal("side", (strcmp(side, "buy") == 0) ? "buy" : "sell");
    jb.add_string_literal("type", "limit");
    jb.add_string("size", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("timeInForce", "GTC");
    std::string body_str(jb.finish());
    auto headers = auth_headers("POST", path, body_str);
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        return rest_helpers::clear_and_fail(out);
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return rest_helpers::clear_and_fail(out);
    }
    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) ||
        code_sv != params::venues::kucoin::SUCCESS_CODE) {
        return rest_helpers::clear_and_fail(out);
    }
    if (out) {
        out->venue_id = state_.venue_id;
        simdjson::dom::element data;
        if (!doc["data"].get(data)) {
            std::string_view id_sv;
            if (!data["orderId"].get_string().get(id_sv)) {
                rest_helpers::safe_strcpy(out->order_id, std::string(id_sv));
            }
        }
        rest_helpers::safe_strcpy(out->symbol, kc_sym);
        rest_helpers::safe_strcpy(out->side, side);
        rest_helpers::safe_strcpy(out->type, "limit");
        rest_helpers::safe_strcpy(out->status, "new");
        out->price = price;
        out->size = size;
        out->filled = 0;
        out->ts_local_cycles = tsc_cycles();
    }
    return 0;
}

// =============================================================================
// Place IOC Order
// =============================================================================

int KucoinAdapter::place_ioc_impl(const char* sym, const char* side, double size,
                                   double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty() || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string kc_sym = symbol_to_venue(sym);
    // HF (High-Frequency) endpoint for lower latency
    std::string path = "/api/v1/hf/orders";
    std::string client_oid = generate_uuid();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("clientOid", client_oid);
    jb.add_string("symbol", kc_sym);
    jb.add_string_literal("side", (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "buy" : "sell");
    jb.add_string_literal("type", "limit");
    jb.add_string("size", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("timeInForce", "IOC");
    std::string body_str(jb.finish());
    auto headers = auth_headers("POST", path, body_str);
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kucoin", "place_ioc_failed", "status=%ld", resp.status);
        return rest_helpers::clear_and_fail(out);
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return rest_helpers::clear_and_fail(out);
    }
    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) ||
        code_sv != params::venues::kucoin::SUCCESS_CODE) {
        std::string_view msg_sv;
        if (!doc["msg"].get_string().get(msg_sv)) {
            log_event("kucoin", "place_ioc_error", "code=%.*s msg=%.*s",
                      (int)code_sv.size(), code_sv.data(),
                      (int)msg_sv.size(), msg_sv.data());
        } else {
            log_event("kucoin", "place_ioc_error", "code=%.*s msg=unknown",
                      (int)code_sv.size(), code_sv.data());
        }
        return rest_helpers::clear_and_fail(out);
    }
    if (out) {
        out->venue_id = state_.venue_id;
        simdjson::dom::element data;
        if (!doc["data"].get(data)) {
            std::string_view id_sv;
            if (!data["orderId"].get_string().get(id_sv)) {
                rest_helpers::safe_strcpy(out->order_id, std::string(id_sv));
            }
        }
        rest_helpers::safe_strcpy(out->symbol, kc_sym);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;  // Requested size; actual fill may be partial
        out->ts_local_cycles = tsc_cycles();
    }
    log_event("kucoin", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              kc_sym.c_str(), side, size, price);
    return 0;
}

// =============================================================================
// Place FOK Order
// =============================================================================

int KucoinAdapter::place_fok_impl(const char* sym, const char* side, double size,
                                   double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty() || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string kc_sym = symbol_to_venue(sym);
    // HF (High-Frequency) endpoint for lower latency
    std::string path = "/api/v1/hf/orders";
    std::string client_oid = generate_uuid();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("clientOid", client_oid);
    jb.add_string("symbol", kc_sym);
    jb.add_string_literal("side", (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "buy" : "sell");
    jb.add_string_literal("type", "limit");
    jb.add_string("size", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("timeInForce", "FOK");
    std::string body_str(jb.finish());
    auto headers = auth_headers("POST", path, body_str);
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kucoin", "place_fok_failed", "status=%ld", resp.status);
        return rest_helpers::clear_and_fail(out);
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return rest_helpers::clear_and_fail(out);
    }
    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) ||
        code_sv != params::venues::kucoin::SUCCESS_CODE) {
        std::string_view msg_sv;
        if (!doc["msg"].get_string().get(msg_sv)) {
            log_event("kucoin", "place_fok_rejected", "sym=%s code=%.*s msg=%.*s",
                      kc_sym.c_str(), (int)code_sv.size(), code_sv.data(),
                      (int)msg_sv.size(), msg_sv.data());
        } else {
            log_event("kucoin", "place_fok_rejected", "sym=%s code=%.*s msg=unknown",
                      kc_sym.c_str(), (int)code_sv.size(), code_sv.data());
        }
        return rest_helpers::clear_and_fail(out);
    }
    if (out) {
        out->venue_id = state_.venue_id;
        simdjson::dom::element data;
        if (!doc["data"].get(data)) {
            std::string_view id_sv;
            if (!data["orderId"].get_string().get(id_sv)) {
                rest_helpers::safe_strcpy(out->order_id, id_sv);
            }
        }
        rest_helpers::safe_strcpy(out->symbol, kc_sym);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;  // FOK fills completely or not at all
        out->ts_local_cycles = tsc_cycles();
    }
    log_event("kucoin", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              kc_sym.c_str(), side, size, price);
    return 0;
}

// =============================================================================
// Cancel Order
// =============================================================================

int KucoinAdapter::cancel_order_impl(const char* /*order_id*/) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    return -1;  // Would require DELETE support
}

// =============================================================================
// Get Open Orders
// =============================================================================

int KucoinAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);

    // HF (High-Frequency) endpoint for active orders
    // See: https://www.kucoin.com/docs/rest/spot-trading/spot-hf-trade-pro-account/get-active-hf-orders-list
    std::string path = "/api/v1/hf/orders/active";
    std::string url = state_.rest_url + path;
    auto headers = auth_headers("GET", path, "");

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp), resp)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return rest_helpers::clear_count_and_fail(n);
    }
    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) ||
        code_sv != params::venues::kucoin::SUCCESS_CODE) {
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    simdjson::dom::element data;
    simdjson::dom::array items;
    if (!doc["data"].get(data) &&
        !data["items"].get_array().get(items)) {
        for (simdjson::dom::element o : items) {
            if (count >= max) break;
            out[count].venue_id = state_.venue_id;
            std::string_view sv;
            if (!o["id"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].order_id, sv);
            if (!o["symbol"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].symbol, sv);
            if (!o["side"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].side, sv);
            out[count].price = fast_json::dom_get_double_str(o, "price");
            out[count].size = fast_json::dom_get_double_str(o, "size");
            out[count].filled = fast_json::dom_get_double_str(o, "dealSize");
            out[count].ts_local_cycles = tsc_cycles();
            count++;
        }
    }
    *n = count;
    return 0;
}

} // namespace adapter
