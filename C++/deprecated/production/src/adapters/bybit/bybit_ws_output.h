#pragma once
#error "bybit_ws_output disabled; OrderSocketExecutor is the only execution path"
/**
 * bybit_ws_output.h - Bybit Order Execution WebSocket (Using ws_base.h)
 *
 * Bybit V5 WebSocket API: https://bybit-exchange.github.io/docs/v5/ws/connect
 */

#include "../ws_base.h"
#include "auth/hmac_ultra.h"
#include "order_event_bus_bybit.h"
#include "utils/logger.h"
#include "config/params.h"

#include <simdjson.h>

namespace ws {

struct BybitOutputConfig : adapter::WsOutputConfig {
    BybitOutputConfig() {
        venue_id = params::venues::bybit::DEFAULT_VENUE_ID;
        ws_url = "wss://stream.bybit.com/v5/private";
        ping_interval_sec = params::venues::bybit::WS_PING_SEC;
        thread_name = "bybit_out";
    }
};

class BybitWsOutput : public adapter::WsOutputBase<BybitWsOutput> {
public:
    BybitWsOutput() = default;

    bool connect_impl();
    void disconnect_impl();
    std::string place_market_order_impl(const char* symbol, const char* side, double qty, adapter::OrderCallback cb);
    std::string place_limit_order_impl(const char* symbol, const char* side, double qty, double price, const char* tif, adapter::OrderCallback cb);
    std::string cancel_order_impl(const char* symbol, const char* order_id, adapter::OrderCallback cb);
    void parse_response_impl(std::string_view msg);

    void set_bybit_config(const BybitOutputConfig& cfg) {
        bybit_config_ = cfg;
        set_config(cfg);
    }

private:
    std::string build_auth_payload();
    void handle_message(std::string_view msg);
    void handle_ws_connect();
    void on_auth_response(simdjson::dom::element& doc);
    void parse_order_response(simdjson::dom::element& doc);
    void parse_execution_fast(simdjson::dom::element& doc);

    BybitOutputConfig bybit_config_;
    std::shared_ptr<WsClientAsync> ws_;
    std::atomic<bool> authenticated_{false};
};

}  // namespace ws
