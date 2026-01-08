/**
 * bybit_ws_output.cpp - Bybit Order Execution WebSocket Implementation
 *
 * Bybit V5 WebSocket API: https://bybit-exchange.github.io/docs/v5/ws/connect
 */

#include "bybit_ws_output.h"
#include "parsing/fast_parser.h"
#include "core/config/params.h"

#include <ctime>
#include <cstdio>

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: connect_impl
// =============================================================================

bool BybitWsOutput::connect_impl() {
    ws_ = std::make_shared<WsClientAsync>(
        ioc(),
        bybit_config_.ws_url,
        [this](std::string_view msg) { handle_message(msg); },
        [this](std::string_view err) { emit_error(err); }
    );

    ws_->set_ping_interval(bybit_config_.ping_interval_sec);
    ws_->set_on_connect([this]() { handle_ws_connect(); });

    ws_->start();
    return true;
}

// =============================================================================
// Required: disconnect_impl
// =============================================================================

void BybitWsOutput::disconnect_impl() {
    if (ws_) {
        ws_->stop();
        ws_.reset();
    }
    authenticated_.store(false, std::memory_order_relaxed);
    order_bus::bybit::publish_disconnect();
}

// =============================================================================
// Required: place_market_order_impl
// =============================================================================

std::string BybitWsOutput::place_market_order_impl(const char* symbol, const char* side,
                                                    double qty, adapter::OrderCallback cb) {
    if (!authenticated_.load(std::memory_order_relaxed)) {
        if (cb) {
            adapter::OrderResult result{};
            result.error_msg = "Not authenticated";
            cb(result);
        }
        return "";
    }

    std::string client_id = generate_request_id();

    PendingOrder pending;
    pending.request_id = client_id;
    pending.symbol = symbol;
    pending.side = side;
    pending.callback = std::move(cb);
    pending.submit_time_cycles = tsc_cycles();
    add_pending(client_id, std::move(pending));

    // Bybit V5 order format
    // Side: "Buy" or "Sell"
    const char* bybit_side = (strcmp(side, "buy") == 0) ? "Buy" : "Sell";
    uint64_t ts = static_cast<uint64_t>(std::time(nullptr)) * params::timing::MS_PER_SEC;

    char buf[params::buffers::WS_OUTPUT_BUFFER_SIZE];
    int len = snprintf(buf, sizeof(buf),
        R"({"reqId":"%s","header":{"X-BAPI-TIMESTAMP":"%llu"},"op":"order.create","args":[{"category":"spot","symbol":"%s","side":"%s","orderType":"Market","qty":"%.*f","orderLinkId":"%s"}]})",
        client_id.c_str(), (unsigned long long)ts, symbol, bybit_side,
        params::buffers::DEFAULT_QTY_PRECISION, qty, client_id.c_str());

    ws_->send(std::string(buf, len));
    return client_id;
}

// =============================================================================
// Required: place_limit_order_impl
// =============================================================================

std::string BybitWsOutput::place_limit_order_impl(const char* symbol, const char* side,
                                                   double qty, double price, const char* tif,
                                                   adapter::OrderCallback cb) {
    if (!authenticated_.load(std::memory_order_relaxed)) {
        if (cb) {
            adapter::OrderResult result{};
            result.error_msg = "Not authenticated";
            cb(result);
        }
        return "";
    }

    std::string client_id = generate_request_id();

    PendingOrder pending;
    pending.request_id = client_id;
    pending.symbol = symbol;
    pending.side = side;
    pending.callback = std::move(cb);
    pending.submit_time_cycles = tsc_cycles();
    add_pending(client_id, std::move(pending));

    const char* bybit_side = (strcmp(side, "buy") == 0) ? "Buy" : "Sell";

    // Map TIF: GTC, IOC, FOK, PostOnly
    const char* time_in_force = "GTC";
    if (strcmp(tif, "IOC") == 0) time_in_force = "IOC";
    else if (strcmp(tif, "FOK") == 0) time_in_force = "FOK";
    else if (strcmp(tif, "GTX") == 0) time_in_force = "PostOnly";

    uint64_t ts = static_cast<uint64_t>(std::time(nullptr)) * params::timing::MS_PER_SEC;

    char buf[params::buffers::WS_OUTPUT_BUFFER_SIZE];
    int len = snprintf(buf, sizeof(buf),
        R"({"reqId":"%s","header":{"X-BAPI-TIMESTAMP":"%llu"},"op":"order.create","args":[{"category":"spot","symbol":"%s","side":"%s","orderType":"Limit","qty":"%.*f","price":"%.*f","timeInForce":"%s","orderLinkId":"%s"}]})",
        client_id.c_str(), (unsigned long long)ts, symbol, bybit_side,
        params::buffers::DEFAULT_QTY_PRECISION, qty,
        params::buffers::DEFAULT_PRICE_PRECISION, price, time_in_force, client_id.c_str());

    ws_->send(std::string(buf, len));
    return client_id;
}

// =============================================================================
// Required: cancel_order_impl
// =============================================================================

std::string BybitWsOutput::cancel_order_impl(const char* symbol, const char* order_id,
                                              adapter::OrderCallback cb) {
    if (!authenticated_.load(std::memory_order_relaxed)) {
        if (cb) {
            adapter::OrderResult result{};
            result.error_msg = "Not authenticated";
            cb(result);
        }
        return "";
    }

    std::string client_id = generate_request_id();

    PendingOrder pending;
    pending.request_id = client_id;
    pending.symbol = symbol;
    pending.callback = std::move(cb);
    pending.submit_time_cycles = tsc_cycles();
    add_pending(client_id, std::move(pending));

    uint64_t ts = static_cast<uint64_t>(std::time(nullptr)) * params::timing::MS_PER_SEC;

    char buf[params::buffers::WS_OUTPUT_BUFFER_LARGE];
    int len = snprintf(buf, sizeof(buf),
        R"({"reqId":"%s","header":{"X-BAPI-TIMESTAMP":"%llu"},"op":"order.cancel","args":[{"category":"spot","symbol":"%s","orderId":"%s"}]})",
        client_id.c_str(), (unsigned long long)ts, symbol, order_id);

    ws_->send(std::string(buf, len));
    return client_id;
}

// =============================================================================
// Required: parse_response_impl
// =============================================================================

void BybitWsOutput::parse_response_impl(std::string_view msg) {
    // Called from handle_message after basic parsing
}

// =============================================================================
// WebSocket Handlers
// =============================================================================

void BybitWsOutput::handle_ws_connect() {
    log_event("bybit_out", "connected", "sending auth");

    std::string auth = build_auth_payload();
    ws_->send(auth);
}

void BybitWsOutput::handle_message(std::string_view msg) {
    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    if (parser.parse(buf, msg.size()).get(doc)) return;

    // Check for auth response
    std::string_view op;
    if (!doc["op"].get_string().get(op)) {
        if (op == "auth") {
            on_auth_response(doc);
            return;
        }
        if (op == "order.create" || op == "order.cancel") {
            parse_order_response(doc);
            return;
        }
    }

    // Check for execution.fast stream data
    // Format: {"topic":"execution.fast","data":[{...}]}
    std::string_view topic;
    if (!doc["topic"].get_string().get(topic)) {
        if (topic == "execution.fast") {
            parse_execution_fast(doc);
            return;
        }
    }

    // Check for pong
    std::string_view ret_msg;
    if (!doc["ret_msg"].get_string().get(ret_msg) && ret_msg == "pong") {
        return;
    }
}

// =============================================================================
// Authentication
// =============================================================================

std::string BybitWsOutput::build_auth_payload() {
    // Bybit auth: timestamp + api_key + recv_window*2 (extended for auth)
    uint64_t expires = static_cast<uint64_t>(std::time(nullptr)) * params::timing::MS_PER_SEC +
                       params::venues::bybit::RECV_WINDOW_MS * params::venues::bybit::AUTH_RECV_WINDOW_MULTIPLIER;

    char sign_str[params::buffers::SIGNATURE_BUFFER_SIZE];
    int sign_len = snprintf(sign_str, sizeof(sign_str), "GET/realtime%llu", (unsigned long long)expires);
    // Use ultra-fast HMAC with IPAD/OPAD pre-computation
    std::string_view signature = auth::hmac_sha256_hex_ultra(config().api_secret, {sign_str, static_cast<size_t>(sign_len)});

    char buf[params::buffers::WS_OUTPUT_BUFFER_MEDIUM];
    int len = snprintf(buf, sizeof(buf),
        R"({"op":"auth","args":["%s",%llu,"%.*s"]})",
        config().api_key.c_str(), (unsigned long long)expires, (int)signature.size(), signature.data());

    return std::string(buf, len);
}

void BybitWsOutput::on_auth_response(dom::element& doc) {
    bool success = false;
    (void)doc["success"].get_bool().get(success);

    if (success) {
        authenticated_.store(true, std::memory_order_relaxed);
        log_event("bybit_out", "authenticated", "ready for orders");

        // Subscribe to execution.fast for lower-latency fill notifications
        // See: https://bybit-exchange.github.io/docs/v5/Websocket/private/fast-execution
        const char* sub_msg = R"({"op":"subscribe","args":["execution.fast"]})";
        ws_->send(sub_msg);
        log_event("bybit_out", "subscribe", "execution.fast");

        order_bus::bybit::publish_reconnect();
        emit_connect(true);
    } else {
        std::string_view ret_msg;
        (void)doc["ret_msg"].get_string().get(ret_msg);
        log_event("bybit_out", "auth_failed", "msg=%.*s",
                  static_cast<int>(ret_msg.size()), ret_msg.data());
    }
}

// =============================================================================
// Order Response Parsing
// =============================================================================

// =============================================================================
// execution.fast Stream Parsing (lower-latency fill notifications)
// =============================================================================

void BybitWsOutput::parse_execution_fast(dom::element& doc) {
    // Format: {"topic":"execution.fast","data":[{"symbol":"BTCUSDT","orderId":"...","execQty":"0.01",...}]}
    auto data_arr = doc["data"].get_array();
    if (data_arr.error()) return;

    for (dom::element exec : data_arr.value()) {
        std::string_view symbol, order_id, order_link_id, side_sv, exec_type;
        double exec_qty = 0.0, exec_price = 0.0, exec_fee = 0.0;

        (void)exec["symbol"].get_string().get(symbol);
        (void)exec["orderId"].get_string().get(order_id);
        (void)exec["orderLinkId"].get_string().get(order_link_id);
        (void)exec["side"].get_string().get(side_sv);
        (void)exec["execType"].get_string().get(exec_type);

        // Parse numeric fields (come as strings)
        std::string_view sv;
        if (!exec["execQty"].get_string().get(sv)) {
            fast_parse::parse_double(sv, exec_qty);
        }
        if (!exec["execPrice"].get_string().get(sv)) {
            fast_parse::parse_double(sv, exec_price);
        }
        if (!exec["execFee"].get_string().get(sv)) {
            fast_parse::parse_double(sv, exec_fee);
        }

        // Only process Trade executions (not Funding, etc.)
        if (exec_type != "Trade") continue;
        if (exec_qty <= 0.0) continue;

        int8_t side = (side_sv == "Buy") ? 1 : -1;

        // Publish fill to order bus
        order_bus::bybit::publish_fill(
            std::string(order_link_id).c_str(),  // client_order_id
            std::string(order_id).c_str(),       // venue_order_id
            std::string(symbol).c_str(),
            side,
            exec_qty,
            exec_price,
            exec_fee
        );

        log_event("bybit_out", "exec_fast", "sym=%.*s qty=%.8f px=%.8f",
                  static_cast<int>(symbol.size()), symbol.data(), exec_qty, exec_price);
    }
}

void BybitWsOutput::parse_order_response(dom::element& doc) {
    std::string_view req_id;
    if (doc["reqId"].get_string().get(req_id)) return;

    PendingOrder pending;
    if (!get_pending(std::string(req_id), pending)) return;

    adapter::OrderResult result{};
    result.ts_local_cycles = tsc_cycles();

    add_latency(tsc_to_ns_fast(result.ts_local_cycles - pending.submit_time_cycles));

    int64_t ret_code = 0;
    (void)doc["retCode"].get_int64().get(ret_code);

    if (ret_code == 0) {
        result.success = true;
        result.venue_id = venue_id();

        auto data = doc["data"];
        if (!data.error()) {
            std::string_view sv;
            if (!data["orderId"].get_string().get(sv)) {
                adapter::OrderResult::copy_str(sv.data(), result.order_id, sizeof(result.order_id));
            }
            if (!data["orderLinkId"].get_string().get(sv)) {
                adapter::OrderResult::copy_str(sv.data(), result.client_order_id, sizeof(result.client_order_id));
            }
        }

        adapter::OrderResult::copy_str(pending.symbol.c_str(), result.symbol, sizeof(result.symbol));
        int8_t side = (pending.side == "buy") ? 1 : -1;

        order_bus::bybit::publish_ack(result.client_order_id, result.order_id,
                                       result.symbol, side);

    } else {
        result.success = false;
        on_reject();

        std::string_view error_msg;
        (void)doc["retMsg"].get_string().get(error_msg);

        result.error_code = static_cast<int16_t>(ret_code);

        order_bus::bybit::publish_reject(pending.request_id.c_str(),
                                          static_cast<int16_t>(ret_code),
                                          pending.symbol.c_str(),
                                          (pending.side == "buy") ? 1 : -1);
    }

    if (pending.callback) {
        pending.callback(result);
    }
}

}  // namespace ws
