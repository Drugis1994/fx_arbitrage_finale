#pragma once
/**
 * coinbase_ws_output.h - Coinbase Order Execution WebSocket (Using ws_base.h)
 *
 * Coinbase Advanced Trade WebSocket: https://docs.cloud.coinbase.com/advanced-trade-api/docs/ws-overview
 * Note: Coinbase uses REST for orders, WS for execution reports via user channel
 */

#include "../ws_base.h"
#include "../common/auth/jwt_es256.h"
#include "order_event_bus_coinbase.h"
#include "utils/logger.h"

#include <simdjson.h>

namespace ws {

struct CoinbaseOutputConfig : adapter::WsOutputConfig {
    CoinbaseOutputConfig() {
        venue_id = 7;
        ws_url = "wss://advanced-trade-ws.coinbase.com";
        ping_interval_sec = 30;
    }
};

class CoinbaseWsOutput : public adapter::WsOutputBase<CoinbaseWsOutput> {
public:
    CoinbaseWsOutput() = default;

    bool connect_impl();
    void disconnect_impl();
    std::string place_market_order_impl(const char* symbol, const char* side, double qty, adapter::OrderCallback cb);
    std::string place_limit_order_impl(const char* symbol, const char* side, double qty, double price, const char* tif, adapter::OrderCallback cb);
    std::string cancel_order_impl(const char* symbol, const char* order_id, adapter::OrderCallback cb);
    void parse_response_impl(std::string_view msg);

    void set_coinbase_config(const CoinbaseOutputConfig& cfg) {
        coinbase_config_ = cfg;
        set_config(cfg);
    }

private:
    std::string build_subscribe_payload();
    void handle_message(std::string_view msg);
    void handle_ws_connect();
    void on_subscribe_response(simdjson::dom::element& doc);
    void parse_user_channel(simdjson::dom::element& doc);

    CoinbaseOutputConfig coinbase_config_;
    std::shared_ptr<WsClientAsync> ws_;
    std::atomic<bool> subscribed_{false};
};

}  // namespace ws
