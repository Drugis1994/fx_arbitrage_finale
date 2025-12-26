/**
 * coinbase_ws_output.cpp - Coinbase Order Execution WebSocket Implementation
 *
 * Coinbase Advanced Trade WebSocket: https://docs.cloud.coinbase.com/advanced-trade-api/docs/ws-overview
 * Note: Coinbase uses REST for placing orders, WS user channel for execution reports
 */

#include "coinbase_ws_output.h"
#include "../common/fast_parser.h"

#include <ctime>
#include <cstdio>

using namespace simdjson;

namespace ws {

// =============================================================================
// Required: connect_impl
// =============================================================================

bool CoinbaseWsOutput::connect_impl() {
    ws_ = std::make_shared<WsClientAsync>(
        ioc(),
        coinbase_config_.ws_url,
        [this](std::string_view msg) { handle_message(msg); },
        [this](std::string_view err) { emit_error(err); }
    );

    ws_->set_ping_interval(coinbase_config_.ping_interval_sec);
    ws_->set_compression_enabled(true);  // Coinbase recommends permessage-deflate
    ws_->set_on_connect([this]() { handle_ws_connect(); });

    ws_->start();
    return true;
}

// =============================================================================
// Required: disconnect_impl
// =============================================================================

void CoinbaseWsOutput::disconnect_impl() {
    if (ws_) {
        ws_->stop();
        ws_.reset();
    }
    subscribed_.store(false, std::memory_order_relaxed);
    order_bus::coinbase::publish_disconnect();
}

// =============================================================================
// Required: place_market_order_impl
// =============================================================================

std::string CoinbaseWsOutput::place_market_order_impl(const char* symbol, const char* side,
                                                       double qty, adapter::OrderCallback cb) {
    // Coinbase uses REST for placing orders, not WS
    if (cb) {
        adapter::OrderResult result{};
        result.error_msg = "Coinbase uses REST for orders - use REST client";
        cb(result);
    }
    return "";
}

// =============================================================================
// Required: place_limit_order_impl
// =============================================================================

std::string CoinbaseWsOutput::place_limit_order_impl(const char* symbol, const char* side,
                                                      double qty, double price, const char* tif,
                                                      adapter::OrderCallback cb) {
    // Coinbase uses REST for placing orders, not WS
    if (cb) {
        adapter::OrderResult result{};
        result.error_msg = "Coinbase uses REST for orders - use REST client";
        cb(result);
    }
    return "";
}

// =============================================================================
// Required: cancel_order_impl
// =============================================================================

std::string CoinbaseWsOutput::cancel_order_impl(const char* symbol, const char* order_id,
                                                 adapter::OrderCallback cb) {
    // Coinbase uses REST for canceling orders, not WS
    if (cb) {
        adapter::OrderResult result{};
        result.error_msg = "Coinbase uses REST for orders - use REST client";
        cb(result);
    }
    return "";
}

// =============================================================================
// Required: parse_response_impl
// =============================================================================

void CoinbaseWsOutput::parse_response_impl(std::string_view msg) {
    // Called from handle_message after basic parsing
}

// =============================================================================
// WebSocket Handlers
// =============================================================================

void CoinbaseWsOutput::handle_ws_connect() {
    log_event("coinbase_out", "connected", "subscribing to user channel");

    std::string sub = build_subscribe_payload();
    ws_->send(sub);
}

void CoinbaseWsOutput::handle_message(std::string_view msg) {
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    // Check for type or channel fields (CDP)
    std::string_view type_sv, channel_sv;
    doc["type"].get_string().get(type_sv);
    doc["channel"].get_string().get(channel_sv);

    // Subscription confirmation
    if (type_sv == "subscriptions" || channel_sv == "subscriptions") {
        on_subscribe_response(doc);
        return;
    }

    if (type_sv == "error") {
        std::string_view msg_sv;
        doc["message"].get_string().get(msg_sv);
        log_event("coinbase_out", "error", "msg=%.*s",
                  static_cast<int>(msg_sv.size()), msg_sv.data());
        return;
    }

    // User channel (execution reports)
    if (channel_sv == "user") {
        parse_user_channel(doc);
    }
}

// =============================================================================
// Subscription
// =============================================================================

std::string CoinbaseWsOutput::build_subscribe_payload() {
    // Generate JWT for authentication
    std::string jwt = jwt_es256::generate(config().api_key, config().api_secret);

    char buf[1024];
    int len;
    if (!jwt.empty()) {
        len = snprintf(buf, sizeof(buf),
            R"({"type":"subscribe","product_ids":[],"channel":"user","jwt":"%s"})",
            jwt.c_str());
    } else {
        len = snprintf(buf, sizeof(buf),
            R"({"type":"subscribe","product_ids":[],"channel":"user"})");
    }

    return std::string(buf, len);
}

void CoinbaseWsOutput::on_subscribe_response(dom::element& doc) {
    subscribed_.store(true, std::memory_order_relaxed);
    log_event("coinbase_out", "subscribed", "listening for order updates");

    order_bus::coinbase::publish_reconnect();
    emit_connect(true);
}

// =============================================================================
// User Channel Parsing (Execution Reports)
// =============================================================================

void CoinbaseWsOutput::parse_user_channel(dom::element& doc) {
    auto events = doc["events"];
    if (events.error() || !events.is_array()) return;

    for (dom::element event : events.get_array().value()) {
        std::string_view type_sv;
        auto type_result = event["type"];
        if (!type_result.error() && type_result.is_string()) {
            type_sv = type_result.get_string().value();
        }

        auto orders = event["orders"];
        if (orders.error() || !orders.is_array()) continue;

        for (dom::element order : orders.get_array().value()) {
            std::string_view order_id, client_id, product_id, side_sv, status_sv;
            order["order_id"].get_string().get(order_id);
            order["client_order_id"].get_string().get(client_id);
            order["product_id"].get_string().get(product_id);
            order["order_side"].get_string().get(side_sv);
            order["status"].get_string().get(status_sv);

            int8_t side = (side_sv == "BUY") ? 1 : -1;

            if (status_sv == "PENDING" || status_sv == "OPEN") {
                // Order acknowledged
                order_bus::coinbase::publish_ack(std::string(client_id).c_str(),
                                                  std::string(order_id).c_str(),
                                                  std::string(product_id).c_str(), side);
            }
            else if (status_sv == "FILLED") {
                double filled_qty = 0.0, avg_price = 0.0, fee = 0.0;
                std::string_view sv;
                if (!order["filled_size"].get_string().get(sv)) fast_parse::parse_double(sv, filled_qty);
                if (!order["average_filled_price"].get_string().get(sv)) fast_parse::parse_double(sv, avg_price);
                if (!order["total_fees"].get_string().get(sv)) fast_parse::parse_double(sv, fee);

                order_bus::coinbase::publish_fill(std::string(client_id).c_str(),
                                                   std::string(order_id).c_str(),
                                                   std::string(product_id).c_str(), side,
                                                   filled_qty, avg_price, fee);
            }
            else if (status_sv == "CANCELLED") {
                double filled_qty = 0.0;
                std::string_view sv;
                if (!order["filled_size"].get_string().get(sv)) fast_parse::parse_double(sv, filled_qty);

                order_bus::coinbase::publish_canceled(std::string(client_id).c_str(),
                                                       std::string(order_id).c_str(),
                                                       std::string(product_id).c_str(), side,
                                                       filled_qty);
            }
            else if (status_sv == "EXPIRED") {
                double filled_qty = 0.0;
                std::string_view sv;
                if (!order["filled_size"].get_string().get(sv)) fast_parse::parse_double(sv, filled_qty);

                order_bus::coinbase::publish_expired(std::string(client_id).c_str(),
                                                      std::string(order_id).c_str(),
                                                      std::string(product_id).c_str(), side,
                                                      filled_qty);
            }
            else if (status_sv == "FAILED") {
                order_bus::coinbase::publish_reject(std::string(client_id).c_str(), -1,
                                                     std::string(product_id).c_str(), side);
            }
        }
    }
}

}  // namespace ws
