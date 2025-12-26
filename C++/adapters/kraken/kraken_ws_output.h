#pragma once
/**
 * kraken_ws_output.h - Kraken Order Execution WebSocket (Using ws_base.h)
 *
 * Kraken WebSocket API v2: https://docs.kraken.com/websockets-v2/
 * Note: Kraken uses REST for orders, WS for execution reports
 */

#include "../ws_base.h"
#include "../common/auth/hmac_sha512.h"
#include "order_event_bus_kraken.h"
#include "utils/logger.h"

#include <simdjson.h>

namespace ws {

struct KrakenOutputConfig : adapter::WsOutputConfig {
    KrakenOutputConfig() {
        venue_id = 4;
        ws_url = "wss://ws-auth.kraken.com/v2";
        ping_interval_sec = 30;
    }
};

class KrakenWsOutput : public adapter::WsOutputBase<KrakenWsOutput> {
public:
    KrakenWsOutput() = default;

    bool connect_impl();
    void disconnect_impl();
    std::string place_market_order_impl(const char* symbol, const char* side, double qty, adapter::OrderCallback cb);
    std::string place_limit_order_impl(const char* symbol, const char* side, double qty, double price, const char* tif, adapter::OrderCallback cb);
    std::string cancel_order_impl(const char* symbol, const char* order_id, adapter::OrderCallback cb);
    void parse_response_impl(std::string_view msg);

    void set_kraken_config(const KrakenOutputConfig& cfg) {
        kraken_config_ = cfg;
        set_config(cfg);
    }

private:
    std::string build_auth_payload();
    void handle_message(std::string_view msg);
    void handle_ws_connect();
    void on_auth_response(simdjson::dom::element& doc);
    void parse_order_response(simdjson::dom::element& doc);

    KrakenOutputConfig kraken_config_;
    std::shared_ptr<WsClientAsync> ws_;
    std::atomic<bool> authenticated_{false};
};

}  // namespace ws
