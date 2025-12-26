#pragma once
/**
 * gateio_ws_output.h - Gate.io Order Execution WebSocket (Using ws_base.h)
 *
 * Gate.io WebSocket API: https://www.gate.io/docs/developers/apiv4/ws/en/
 */

#include "../ws_base.h"
#include "../common/auth/hmac_sha512.h"
#include "order_event_bus_gateio.h"
#include "utils/logger.h"

#include <simdjson.h>

namespace ws {

struct GateioOutputConfig : adapter::WsOutputConfig {
    GateioOutputConfig() {
        venue_id = 5;
        ws_url = "wss://api.gateio.ws/ws/v4/";
        ping_interval_sec = 15;
    }
};

class GateioWsOutput : public adapter::WsOutputBase<GateioWsOutput> {
public:
    GateioWsOutput() = default;

    bool connect_impl();
    void disconnect_impl();
    std::string place_market_order_impl(const char* symbol, const char* side, double qty, adapter::OrderCallback cb);
    std::string place_limit_order_impl(const char* symbol, const char* side, double qty, double price, const char* tif, adapter::OrderCallback cb);
    std::string cancel_order_impl(const char* symbol, const char* order_id, adapter::OrderCallback cb);
    void parse_response_impl(std::string_view msg);

    void set_gateio_config(const GateioOutputConfig& cfg) {
        gateio_config_ = cfg;
        set_config(cfg);
    }

private:
    std::string build_auth_payload();
    void handle_message(std::string_view msg);
    void handle_ws_connect();
    void on_auth_response(simdjson::dom::element& doc);
    void parse_order_response(simdjson::dom::element& doc);
    void parse_usertrades(simdjson::dom::element& doc);  // Fill notifications

    GateioOutputConfig gateio_config_;
    std::shared_ptr<WsClientAsync> ws_;
    std::atomic<bool> authenticated_{false};
};

}  // namespace ws
