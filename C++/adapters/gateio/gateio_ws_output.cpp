/**
 * gateio_ws_output.cpp - Gate.io Order Execution WebSocket Implementation
 *
 * Gate.io WebSocket API: https://www.gate.io/docs/developers/apiv4/ws/en/
 */

#include "gateio_ws_output.h"
#include "../common/fast_parser.h"

#include <ctime>
#include <cstdio>

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: connect_impl
// =============================================================================

bool GateioWsOutput::connect_impl() {
    ws_ = std::make_shared<WsClientAsync>(
        ioc(),
        gateio_config_.ws_url,
        [this](std::string_view msg) { handle_message(msg); },
        [this](std::string_view err) { emit_error(err); }
    );

    ws_->set_ping_interval(gateio_config_.ping_interval_sec);
    ws_->set_on_connect([this]() { handle_ws_connect(); });

    ws_->start();
    return true;
}

// =============================================================================
// Required: disconnect_impl
// =============================================================================

void GateioWsOutput::disconnect_impl() {
    if (ws_) {
        ws_->stop();
        ws_.reset();
    }
    authenticated_.store(false, std::memory_order_relaxed);
    order_bus::gateio::publish_disconnect();
}

// =============================================================================
// Required: place_market_order_impl
// =============================================================================

std::string GateioWsOutput::place_market_order_impl(const char* symbol, const char* side,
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

    int64_t ts = std::time(nullptr);

    // Gate.io order format - fast snprintf
    char buf[512];
    int len = snprintf(buf, sizeof(buf),
        R"({"time":%lld,"channel":"spot.order","event":"api","payload":{"req_id":"%s","currency_pair":"%s","type":"market","side":"%s","amount":"%.8f","text":"t-%s"}})",
        (long long)ts, client_id.c_str(), symbol, side, qty, client_id.c_str());

    ws_->send(std::string_view(buf, len));
    return client_id;
}

// =============================================================================
// Required: place_limit_order_impl
// =============================================================================

std::string GateioWsOutput::place_limit_order_impl(const char* symbol, const char* side,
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

    // Map TIF: gtc, ioc, poc (post-only)
    const char* time_in_force = "gtc";
    if (strcmp(tif, "IOC") == 0) time_in_force = "ioc";
    else if (strcmp(tif, "GTX") == 0) time_in_force = "poc";

    int64_t ts = std::time(nullptr);

    // Fast snprintf
    char buf[512];
    int len = snprintf(buf, sizeof(buf),
        R"({"time":%lld,"channel":"spot.order","event":"api","payload":{"req_id":"%s","currency_pair":"%s","type":"limit","side":"%s","amount":"%.8f","price":"%.8f","time_in_force":"%s","text":"t-%s"}})",
        (long long)ts, client_id.c_str(), symbol, side, qty, price, time_in_force, client_id.c_str());

    ws_->send(std::string_view(buf, len));
    return client_id;
}

// =============================================================================
// Required: cancel_order_impl
// =============================================================================

std::string GateioWsOutput::cancel_order_impl(const char* symbol, const char* order_id,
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

    int64_t ts = std::time(nullptr);

    // Fast snprintf
    char buf[384];
    int len = snprintf(buf, sizeof(buf),
        R"({"time":%lld,"channel":"spot.order","event":"api","payload":{"req_id":"%s","order_id":"%s","currency_pair":"%s","action":"cancel"}})",
        (long long)ts, client_id.c_str(), order_id, symbol);

    ws_->send(std::string_view(buf, len));
    return client_id;
}

// =============================================================================
// Required: parse_response_impl
// =============================================================================

void GateioWsOutput::parse_response_impl(std::string_view msg) {
    // Called from handle_message after basic parsing
}

// =============================================================================
// WebSocket Handlers
// =============================================================================

void GateioWsOutput::handle_ws_connect() {
    log_event("gateio_out", "connected", "sending auth");

    std::string auth = build_auth_payload();
    ws_->send(auth);
}

void GateioWsOutput::handle_message(std::string_view msg) {
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    std::string_view channel, event;
    doc["channel"].get_string().get(channel);
    doc["event"].get_string().get(event);

    // Auth response
    if (channel == "spot.login" && event == "api") {
        on_auth_response(doc);
        return;
    }

    // Order response
    if (channel == "spot.order" && event == "api") {
        parse_order_response(doc);
        return;
    }

    // Order updates (execution reports)
    if (channel == "spot.orders" && event == "update") {
        // Handle execution updates
        return;
    }

    // User trades (fill notifications)
    // See: https://www.gate.io/docs/developers/apiv4/ws/en/#spot-usertrades-channel
    if (channel == "spot.usertrades" && event == "update") {
        parse_usertrades(doc);
        return;
    }
}

// =============================================================================
// Authentication
// =============================================================================

std::string GateioWsOutput::build_auth_payload() {
    int64_t ts = std::time(nullptr);

    char sign_str[64];
    snprintf(sign_str, sizeof(sign_str), "channel=spot.login&event=api&time=%lld", (long long)ts);
    std::string signature = hmac_sha512_hex(config().api_secret, sign_str);

    char buf[384];
    int len = snprintf(buf, sizeof(buf),
        R"({"time":%lld,"channel":"spot.login","event":"api","payload":{"api_key":"%s","signature":"%s","timestamp":"%lld"}})",
        (long long)ts, config().api_key.c_str(), signature.c_str(), (long long)ts);

    return std::string(buf, len);
}

void GateioWsOutput::on_auth_response(dom::element& doc) {
    auto result = doc["result"];
    bool success = false;

    if (!result.error()) {
        std::string_view status;
        if (!result["status"].get_string().get(status) && status == "success") {
            success = true;
        }
    }

    if (success) {
        authenticated_.store(true, std::memory_order_relaxed);
        log_event("gateio_out", "authenticated", "ready for orders");

        // Subscribe to usertrades for fill notifications
        // See: https://www.gate.io/docs/developers/apiv4/ws/en/#spot-usertrades-channel
        int64_t ts = std::time(nullptr);
        char sub_buf[256];
        snprintf(sub_buf, sizeof(sub_buf),
            R"({"time":%lld,"channel":"spot.usertrades","event":"subscribe","payload":["!all"]})",
            (long long)ts);
        ws_->send(sub_buf);
        log_event("gateio_out", "subscribe", "spot.usertrades (!all)");

        order_bus::gateio::publish_reconnect();
        emit_connect(true);
    } else {
        std::string_view error_msg;
        doc["error"]["message"].get_string().get(error_msg);
        log_event("gateio_out", "auth_failed", "msg=%.*s",
                  static_cast<int>(error_msg.size()), error_msg.data());
    }
}

// =============================================================================
// Order Response Parsing
// =============================================================================

void GateioWsOutput::parse_order_response(dom::element& doc) {
    auto result = doc["result"];
    if (result.error()) return;

    std::string_view req_id;
    if (result["req_id"].get_string().get(req_id)) return;

    PendingOrder pending;
    if (!get_pending(std::string(req_id), pending)) return;

    adapter::OrderResult order_result{};
    order_result.ts_local = timer::mono_ns();

    add_latency(order_result.ts_local - pending.submit_time_ns);

    std::string_view order_id;
    if (!result["id"].get_string().get(order_id)) {
        order_result.success = true;
        order_result.venue_id = venue_id();

        adapter::OrderResult::copy_str(order_id.data(), order_result.order_id, sizeof(order_result.order_id));
        adapter::OrderResult::copy_str(pending.symbol.c_str(), order_result.symbol, sizeof(order_result.symbol));
        adapter::OrderResult::copy_str(req_id.data(), order_result.client_order_id, sizeof(order_result.client_order_id));

        int8_t side = (pending.side == "buy") ? 1 : -1;

        order_bus::gateio::publish_ack(order_result.client_order_id, order_result.order_id,
                                        order_result.symbol, side);
    } else {
        order_result.success = false;
        on_reject();

        std::string_view error_msg;
        doc["error"]["message"].get_string().get(error_msg);

        order_bus::gateio::publish_reject(pending.request_id.c_str(), -1,
                                           pending.symbol.c_str(),
                                           (pending.side == "buy") ? 1 : -1);
    }

    if (pending.callback) {
        pending.callback(order_result);
    }
}

// =============================================================================
// User Trades Parsing (Fill Notifications)
// See: https://www.gate.io/docs/developers/apiv4/ws/en/#spot-usertrades-channel
// =============================================================================

void GateioWsOutput::parse_usertrades(dom::element& doc) {
    auto result = doc["result"];
    if (result.error()) return;

    for (dom::element trade : result.get_array().value()) {
        std::string_view currency_pair, order_id, text, side_sv, role;
        double amount = 0.0, price = 0.0, fee = 0.0;

        trade["currency_pair"].get_string().get(currency_pair);
        trade["order_id"].get_string().get(order_id);
        trade["text"].get_string().get(text);  // client order id (t-xxx format)
        trade["side"].get_string().get(side_sv);
        trade["role"].get_string().get(role);  // "taker" or "maker"

        // Parse numeric fields (come as strings)
        std::string_view sv;
        if (!trade["amount"].get_string().get(sv)) {
            fast_parse::parse_double(sv, amount);
        }
        if (!trade["price"].get_string().get(sv)) {
            fast_parse::parse_double(sv, price);
        }
        if (!trade["fee"].get_string().get(sv)) {
            fast_parse::parse_double(sv, fee);
        }

        if (amount <= 0.0) continue;

        int8_t side = (side_sv == "buy") ? 1 : -1;

        // Extract client order id from text field (format: "t-xxx")
        std::string client_id;
        if (!text.empty() && text.size() > 2 && text[0] == 't' && text[1] == '-') {
            client_id = std::string(text.substr(2));
        } else {
            client_id = std::string(text);
        }

        order_bus::gateio::publish_fill(
            client_id.c_str(),
            std::string(order_id).c_str(),
            std::string(currency_pair).c_str(),
            side,
            amount,
            price,
            std::abs(fee)
        );

        log_event("gateio_out", "usertrade", "sym=%.*s qty=%.8f px=%.8f role=%.*s",
                  static_cast<int>(currency_pair.size()), currency_pair.data(),
                  amount, price,
                  static_cast<int>(role.size()), role.data());
    }
}

}  // namespace ws
