/**
 * kraken_ws_output.cpp - Kraken Order Execution WebSocket Implementation
 *
 * Kraken WebSocket API v2: https://docs.kraken.com/websockets-v2/
 */

#include "kraken_ws_output.h"
#include "../common/fast_parser.h"

#include <ctime>
#include <cstdio>

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: connect_impl
// =============================================================================

bool KrakenWsOutput::connect_impl() {
    ws_ = std::make_shared<WsClientAsync>(
        ioc(),
        kraken_config_.ws_url,
        [this](std::string_view msg) { handle_message(msg); },
        [this](std::string_view err) { emit_error(err); }
    );

    ws_->set_ping_interval(kraken_config_.ping_interval_sec);
    ws_->set_on_connect([this]() { handle_ws_connect(); });

    ws_->start();
    return true;
}

// =============================================================================
// Required: disconnect_impl
// =============================================================================

void KrakenWsOutput::disconnect_impl() {
    if (ws_) {
        ws_->stop();
        ws_.reset();
    }
    authenticated_.store(false, std::memory_order_relaxed);
    order_bus::kraken::publish_disconnect();
}

// =============================================================================
// Required: place_market_order_impl
// =============================================================================

std::string KrakenWsOutput::place_market_order_impl(const char* symbol, const char* side,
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
    pending.submit_time_ns = timer::mono_ns();
    add_pending(client_id, std::move(pending));

    // Kraken V2 order format - fast snprintf
    uint64_t req_id = std::hash<std::string>{}(client_id) % 1000000;
    char buf[512];
    int len = snprintf(buf, sizeof(buf),
        R"({"method":"add_order","params":{"symbol":"%s","side":"%s","order_type":"market","order_qty":"%.8f","cl_ord_id":"%s"},"req_id":%llu})",
        symbol, side, qty, client_id.c_str(), (unsigned long long)req_id);

    ws_->send(std::string_view(buf, len));
    return client_id;
}

// =============================================================================
// Required: place_limit_order_impl
// =============================================================================

std::string KrakenWsOutput::place_limit_order_impl(const char* symbol, const char* side,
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
    pending.submit_time_ns = timer::mono_ns();
    add_pending(client_id, std::move(pending));

    // Map TIF: GTC, IOC, GTD
    const char* time_in_force = "GTC";
    if (strcmp(tif, "IOC") == 0) time_in_force = "IOC";
    else if (strcmp(tif, "GTX") == 0) time_in_force = "post_only";

    // Fast snprintf
    uint64_t req_id = std::hash<std::string>{}(client_id) % 1000000;
    char buf[512];
    int len = snprintf(buf, sizeof(buf),
        R"({"method":"add_order","params":{"symbol":"%s","side":"%s","order_type":"limit","order_qty":"%.8f","limit_price":"%.8f","time_in_force":"%s","cl_ord_id":"%s"},"req_id":%llu})",
        symbol, side, qty, price, time_in_force, client_id.c_str(), (unsigned long long)req_id);

    ws_->send(std::string_view(buf, len));
    return client_id;
}

// =============================================================================
// Required: cancel_order_impl
// =============================================================================

std::string KrakenWsOutput::cancel_order_impl(const char* symbol, const char* order_id,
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
    pending.submit_time_ns = timer::mono_ns();
    add_pending(client_id, std::move(pending));

    // Fast snprintf
    uint64_t req_id = std::hash<std::string>{}(client_id) % 1000000;
    char buf[256];
    int len = snprintf(buf, sizeof(buf),
        R"({"method":"cancel_order","params":{"order_id":["%s"]},"req_id":%llu})",
        order_id, (unsigned long long)req_id);

    ws_->send(std::string_view(buf, len));
    return client_id;
}

// =============================================================================
// Required: parse_response_impl
// =============================================================================

void KrakenWsOutput::parse_response_impl(std::string_view msg) {
    // Called from handle_message after basic parsing
}

// =============================================================================
// WebSocket Handlers
// =============================================================================

void KrakenWsOutput::handle_ws_connect() {
    log_event("kraken_out", "connected", "sending auth");

    std::string auth = build_auth_payload();
    ws_->send(auth);
}

void KrakenWsOutput::handle_message(std::string_view msg) {
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    // Check for method response
    std::string_view method;
    if (!doc["method"].get_string().get(method)) {
        if (method == "add_order" || method == "cancel_order") {
            parse_order_response(doc);
            return;
        }
    }

    // Check channel for execution reports
    std::string_view channel;
    if (!doc["channel"].get_string().get(channel)) {
        if (channel == "executions") {
            // Handle execution report
            return;
        }
    }

    // Check for auth response (result field)
    auto result = doc["result"];
    if (!result.error()) {
        on_auth_response(doc);
    }
}

// =============================================================================
// Authentication
// =============================================================================

std::string KrakenWsOutput::build_auth_payload() {
    // Kraken V2 uses token-based auth - token obtained via REST API
    char buf[256];
    int len = snprintf(buf, sizeof(buf),
        R"({"method":"subscribe","params":{"channel":"executions","token":"%s"}})",
        config().api_secret.c_str());  // api_secret should contain the WS token

    return std::string(buf, len);
}

void KrakenWsOutput::on_auth_response(dom::element& doc) {
    std::string_view result_sv;
    auto result = doc["result"];

    bool success = false;
    if (!result.error()) {
        auto channel = result["channel"];
        if (!channel.error()) {
            std::string_view ch;
            if (!channel.get_string().get(ch) && ch == "executions") {
                success = true;
            }
        }
    }

    if (success) {
        authenticated_.store(true, std::memory_order_relaxed);
        log_event("kraken_out", "authenticated", "ready for orders");

        order_bus::kraken::publish_reconnect();
        emit_connect(true);
    } else {
        std::string_view error_msg;
        doc["error"].get_string().get(error_msg);
        log_event("kraken_out", "auth_failed", "msg=%.*s",
                  static_cast<int>(error_msg.size()), error_msg.data());
    }
}

// =============================================================================
// Order Response Parsing
// =============================================================================

void KrakenWsOutput::parse_order_response(dom::element& doc) {
    int64_t req_id = 0;
    doc["req_id"].get_int64().get(req_id);

    // Find pending order by iterating (req_id is hash of client_id)
    std::string client_id;
    PendingOrder pending;

    // Try to get cl_ord_id from result
    auto result = doc["result"];
    if (!result.error()) {
        std::string_view cl_ord;
        if (!result["cl_ord_id"].get_string().get(cl_ord)) {
            client_id = std::string(cl_ord);
        }
    }

    if (client_id.empty() || !get_pending(client_id, pending)) {
        return;
    }

    adapter::OrderResult order_result{};
    order_result.ts_local = timer::mono_ns();

    add_latency(order_result.ts_local - pending.submit_time_ns);

    bool success = false;
    if (!result.error()) {
        std::string_view order_id;
        if (!result["order_id"].get_string().get(order_id)) {
            success = true;
            adapter::OrderResult::copy_str(order_id.data(), order_result.order_id, sizeof(order_result.order_id));
        }
    }

    if (success) {
        order_result.success = true;
        order_result.venue_id = venue_id();

        adapter::OrderResult::copy_str(pending.symbol.c_str(), order_result.symbol, sizeof(order_result.symbol));
        adapter::OrderResult::copy_str(client_id.c_str(), order_result.client_order_id, sizeof(order_result.client_order_id));
        int8_t side = (pending.side == "buy") ? 1 : -1;

        order_bus::kraken::publish_ack(order_result.client_order_id, order_result.order_id,
                                        order_result.symbol, side);

    } else {
        order_result.success = false;
        on_reject();

        std::string_view error_msg;
        doc["error"].get_string().get(error_msg);

        order_bus::kraken::publish_reject(pending.request_id.c_str(), -1,
                                           pending.symbol.c_str(),
                                           (pending.side == "buy") ? 1 : -1);
    }

    if (pending.callback) {
        pending.callback(order_result);
    }
}

}  // namespace ws
