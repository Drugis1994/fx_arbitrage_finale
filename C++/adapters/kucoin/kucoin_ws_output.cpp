/**
 * kucoin_ws_output.cpp - KuCoin Order Execution WebSocket Implementation
 *
 * KuCoin WebSocket API: https://www.kucoin.com/docs/websocket/basic-info/introduction/overview
 * Note: KuCoin uses REST for orders, this WS handles execution reports
 */

#include "kucoin_ws_output.h"
#include "../common/fast_parser.h"

#include <ctime>
#include <cstdio>

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: connect_impl
// =============================================================================

bool KucoinWsOutput::connect_impl() {
    if (kucoin_config_.ws_url.empty()) {
        emit_error("KuCoin WS URL not set - must fetch token first");
        return false;
    }

    ws_ = std::make_shared<WsClientAsync>(
        ioc(),
        kucoin_config_.ws_url,
        [this](std::string_view msg) { handle_message(msg); },
        [this](std::string_view err) { emit_error(err); }
    );

    ws_->set_ping_interval(kucoin_config_.ping_interval_sec);
    ws_->set_on_connect([this]() { handle_ws_connect(); });

    ws_->start();
    return true;
}

// =============================================================================
// Required: disconnect_impl
// =============================================================================

void KucoinWsOutput::disconnect_impl() {
    if (ws_) {
        ws_->stop();
        ws_.reset();
    }
    authenticated_.store(false, std::memory_order_relaxed);
    order_bus::kucoin::publish_disconnect();
}

// =============================================================================
// Required: place_market_order_impl
// =============================================================================

std::string KucoinWsOutput::place_market_order_impl(const char* symbol, const char* side,
                                                     double qty, adapter::OrderCallback cb) {
    // KuCoin uses REST for placing orders, not WS
    // This would require integration with HTTP client
    if (cb) {
        adapter::OrderResult result{};
        result.error_msg = "KuCoin uses REST for orders - use REST client";
        cb(result);
    }
    return "";
}

// =============================================================================
// Required: place_limit_order_impl
// =============================================================================

std::string KucoinWsOutput::place_limit_order_impl(const char* symbol, const char* side,
                                                    double qty, double price, const char* tif,
                                                    adapter::OrderCallback cb) {
    // KuCoin uses REST for placing orders, not WS
    if (cb) {
        adapter::OrderResult result{};
        result.error_msg = "KuCoin uses REST for orders - use REST client";
        cb(result);
    }
    return "";
}

// =============================================================================
// Required: cancel_order_impl
// =============================================================================

std::string KucoinWsOutput::cancel_order_impl(const char* symbol, const char* order_id,
                                               adapter::OrderCallback cb) {
    // KuCoin uses REST for canceling orders, not WS
    if (cb) {
        adapter::OrderResult result{};
        result.error_msg = "KuCoin uses REST for orders - use REST client";
        cb(result);
    }
    return "";
}

// =============================================================================
// Required: parse_response_impl
// =============================================================================

void KucoinWsOutput::parse_response_impl(std::string_view msg) {
    // Called from handle_message after basic parsing
}

// =============================================================================
// WebSocket Handlers
// =============================================================================

void KucoinWsOutput::handle_ws_connect() {
    log_event("kucoin_out", "connected", "subscribing to private channels");

    std::string auth = build_auth_payload();
    ws_->send(auth);
}

void KucoinWsOutput::handle_message(std::string_view msg) {
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    std::string_view type_sv;
    auto type_result = doc["type"];
    if (!type_result.error() && type_result.is_string()) {
        type_sv = type_result.get_string().value();
    }

    // System messages
    if (type_sv == "pong" || type_sv == "welcome") return;

    if (type_sv == "ack") {
        on_auth_response(doc);
        return;
    }

    if (type_sv == "error") {
        std::string_view err_msg;
        doc["data"].get_string().get(err_msg);
        log_event("kucoin_out", "error", "msg=%.*s",
                  static_cast<int>(err_msg.size()), err_msg.data());
        return;
    }

    if (type_sv == "message") {
        parse_order_response(doc);
    }
}

// =============================================================================
// Authentication / Subscription
// =============================================================================

std::string KucoinWsOutput::build_auth_payload() {
    // Subscribe to private order channels
    // Token is already in the WS URL from the REST bullet-private call
    static int req_id = 1;

    char buf[256];
    int len = snprintf(buf, sizeof(buf),
        R"({"id":"%d","type":"subscribe","topic":"/spotMarket/tradeOrders","privateChannel":true,"response":true})",
        req_id++);

    return std::string(buf, len);
}

void KucoinWsOutput::on_auth_response(dom::element& doc) {
    // Ack response means subscription succeeded
    authenticated_.store(true, std::memory_order_relaxed);
    log_event("kucoin_out", "subscribed", "listening for order updates");

    order_bus::kucoin::publish_reconnect();
    emit_connect(true);
}

// =============================================================================
// Order Response Parsing (Execution Reports)
// =============================================================================

void KucoinWsOutput::parse_order_response(dom::element& doc) {
    std::string_view topic_sv;
    auto topic_result = doc["topic"];
    if (topic_result.error() || !topic_result.is_string()) return;
    topic_sv = topic_result.get_string().value();

    // Only handle trade orders topic
    if (topic_sv != "/spotMarket/tradeOrders") return;

    auto data_result = doc["data"];
    if (data_result.error() || !data_result.is_object()) return;
    dom::object data = data_result.get_object().value();

    std::string_view type_sv;
    data["type"].get_string().get(type_sv);

    std::string_view client_id, order_id, symbol, side_sv;
    data["clientOid"].get_string().get(client_id);
    data["orderId"].get_string().get(order_id);
    data["symbol"].get_string().get(symbol);
    data["side"].get_string().get(side_sv);

    int8_t side = (side_sv == "buy") ? 1 : -1;

    if (type_sv == "open") {
        // Order acknowledged
        order_bus::kucoin::publish_ack(std::string(client_id).c_str(),
                                        std::string(order_id).c_str(),
                                        std::string(symbol).c_str(), side);
    }
    else if (type_sv == "match") {
        // Partial fill
        double match_price = 0.0, match_size = 0.0, filled_size = 0.0, remain_size = 0.0;
        std::string_view sv;
        if (!data["matchPrice"].get_string().get(sv)) fast_parse::parse_double(sv, match_price);
        if (!data["matchSize"].get_string().get(sv)) fast_parse::parse_double(sv, match_size);
        if (!data["filledSize"].get_string().get(sv)) fast_parse::parse_double(sv, filled_size);
        if (!data["remainSize"].get_string().get(sv)) fast_parse::parse_double(sv, remain_size);

        // Note: KuCoin doesn't provide cumulative fee in WS, need to track separately
        order_bus::kucoin::publish_partial(std::string(client_id).c_str(),
                                            std::string(order_id).c_str(),
                                            std::string(symbol).c_str(), side,
                                            filled_size, match_price,
                                            match_size, match_price,
                                            remain_size, 0.0);
    }
    else if (type_sv == "filled") {
        // Complete fill
        double filled_size = 0.0, avg_price = 0.0;
        std::string_view sv;
        if (!data["filledSize"].get_string().get(sv)) fast_parse::parse_double(sv, filled_size);
        if (!data["price"].get_string().get(sv)) fast_parse::parse_double(sv, avg_price);

        order_bus::kucoin::publish_fill(std::string(client_id).c_str(),
                                         std::string(order_id).c_str(),
                                         std::string(symbol).c_str(), side,
                                         filled_size, avg_price, 0.0);
    }
    else if (type_sv == "canceled") {
        double filled_size = 0.0;
        std::string_view sv;
        if (!data["filledSize"].get_string().get(sv)) fast_parse::parse_double(sv, filled_size);

        order_bus::kucoin::publish_canceled(std::string(client_id).c_str(),
                                             std::string(order_id).c_str(),
                                             std::string(symbol).c_str(), side,
                                             filled_size);
    }
}

}  // namespace ws
