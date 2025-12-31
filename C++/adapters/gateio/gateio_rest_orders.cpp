// gateio_rest_orders.cpp - Gate.io REST order operations
// Split from gateio_adapter.cpp for modularity

#include "gateio_adapter.h"
#include "http/http_client.h"
#include "http/http_helpers.h"
#include "parsing/json_helpers.h"
#include "http/rest_helpers.h"
#include "parsing/fast_format.h"
#include "utils/logger.h"
#include "tsc_timer.h"
#include <nlohmann/json.hpp>

using json = nlohmann::json;

namespace adapter {

// =============================================================================
// Get Balances
// =============================================================================

int GateioAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);
    std::string path = "/api/v4/spot/accounts";
    auto headers = auth_headers("GET", path);
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get((state_.rest_url + path).c_str(), headers, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (auto& item : *j) {
        if (count >= max) break;
        double avail = std::stod(item["available"].get<std::string>());
        double locked = std::stod(item["locked"].get<std::string>());
        if (avail > 0.0 || locked > 0.0) {
            out[count].venue_id = state_.venue_id;
            rest_helpers::safe_strcpy(out[count].currency, item["currency"].get<std::string>());
            out[count].free = avail;
            out[count].locked = locked;
            out[count].total = avail + locked;
            out[count].ts_local = tsc_cycles();
            count++;
        }
    }
    *n = count;
    return 0;
}

// =============================================================================
// Place Market Order
// =============================================================================

int GateioAdapter::place_market_impl(const char* symbol, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!rest_allow()) return rest_helpers::clear_and_fail(out);
    std::string gt_sym = symbol_to_venue(symbol);

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("currency_pair", gt_sym);
    jb.add_string_literal("type", "market");
    jb.add_string_literal("side", side);
    jb.add_string("amount", fast_fmt::qty(size));
    std::string body_str(jb.finish());
    std::string path = "/api/v4/spot/orders";
    auto headers = auth_headers("POST", path, "", body_str);

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post((state_.rest_url + path).c_str(), headers, body_str, resp), resp, 201)) {
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_and_fail(out);

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, (*j)["id"].get<std::string>());
    rest_helpers::safe_strcpy(out->symbol, gt_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->size = size;
    out->ts_local = tsc_cycles();
    return 0;
}

// =============================================================================
// Place Limit Order
// =============================================================================

int GateioAdapter::place_limit_impl(const char* symbol, const char* side, double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!rest_allow()) return rest_helpers::clear_and_fail(out);
    std::string gt_sym = symbol_to_venue(symbol);

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("currency_pair", gt_sym);
    jb.add_string_literal("type", "limit");
    jb.add_string_literal("side", side);
    jb.add_string("amount", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    std::string body_str(jb.finish());
    std::string path = "/api/v4/spot/orders";
    auto headers = auth_headers("POST", path, "", body_str);

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post((state_.rest_url + path).c_str(), headers, body_str, resp), resp, 201)) {
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_and_fail(out);

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, (*j)["id"].get<std::string>());
    rest_helpers::safe_strcpy(out->symbol, gt_sym);
    rest_helpers::safe_strcpy(out->side, side);
    rest_helpers::safe_strcpy(out->type, "limit");
    out->price = price;
    out->size = size;
    out->ts_local = tsc_cycles();
    return 0;
}

// =============================================================================
// Place IOC Order
// =============================================================================

int GateioAdapter::place_ioc_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!rest_allow()) return rest_helpers::clear_and_fail(out);
    std::string gt_sym = symbol_to_venue(symbol);

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("currency_pair", gt_sym);
    jb.add_string_literal("type", "limit");
    jb.add_string_literal("side", side);
    jb.add_string("amount", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("time_in_force", "ioc");
    std::string body_str(jb.finish());
    std::string path = "/api/v4/spot/orders";
    auto headers = auth_headers("POST", path, "", body_str);

    HttpResponse resp;
    if (!http_helpers::check_http_logged(http_post((state_.rest_url + path).c_str(), headers, body_str, resp), resp, 201,
                                          "gateio", "place_ioc")) {
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse_logged(resp.body, "gateio", "place_ioc");
    if (!j) return rest_helpers::clear_and_fail(out);

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, (*j)["id"].get<std::string>());
    rest_helpers::safe_strcpy(out->symbol, gt_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->price = price;
    out->size = size;  // Requested size; actual fill may be partial
    out->ts_local = tsc_cycles();
    log_event("gateio", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              gt_sym.c_str(), side, size, price);
    return 0;
}

// =============================================================================
// Place FOK Order
// =============================================================================

int GateioAdapter::place_fok_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!rest_allow()) return rest_helpers::clear_and_fail(out);
    std::string gt_sym = symbol_to_venue(symbol);

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("currency_pair", gt_sym);
    jb.add_string_literal("type", "limit");
    jb.add_string_literal("side", side);
    jb.add_string("amount", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("time_in_force", "fok");
    std::string body_str(jb.finish());
    std::string path = "/api/v4/spot/orders";
    auto headers = auth_headers("POST", path, "", body_str);

    HttpResponse resp;
    int ret = http_post((state_.rest_url + path).c_str(), headers, body_str, resp);
    if (!http_helpers::check_http_result(ret, resp, 201)) {
        // FOK rejected - order could not be completely filled
        log_event("gateio", "place_fok_rejected", "sym=%s status=%ld", gt_sym.c_str(), resp.status);
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse_logged(resp.body, "gateio", "place_fok");
    if (!j) return rest_helpers::clear_and_fail(out);

    // Check if FOK was cancelled due to insufficient liquidity
    if (j->contains("finish_as") && (*j)["finish_as"].get<std::string>() == "fok") {
        log_event("gateio", "place_fok_rejected", "sym=%s reason=insufficient_liquidity", gt_sym.c_str());
        return rest_helpers::clear_and_fail(out);
    }

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, (*j)["id"].get<std::string>());
    rest_helpers::safe_strcpy(out->symbol, gt_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->price = price;
    out->size = size;  // FOK fills completely or not at all
    out->ts_local = tsc_cycles();
    log_event("gateio", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              gt_sym.c_str(), side, size, price);
    return 0;
}

// =============================================================================
// Cancel Order / Get Open Orders (stubs)
// =============================================================================

int GateioAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    (void)order_id;
    return -1;
}

int GateioAdapter::get_open_orders_impl(venue_order_t*, size_t, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    *n = 0;
    return -1;
}

} // namespace adapter
