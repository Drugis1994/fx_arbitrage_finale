#pragma once
/**
 * kucoin_ws_output.h - KuCoin Order Execution WebSocket (Using ws_base.h)
 *
 * KuCoin WebSocket API: https://www.kucoin.com/docs/websocket/basic-info/introduction/overview
 * Note: KuCoin uses REST for orders, WS for execution reports
 */

#include "../ws_base.h"
#include "../common/auth/hmac_sha256.h"
#include "order_event_bus_kucoin.h"
#include "utils/logger.h"

#include <simdjson.h>

namespace ws {

struct KucoinOutputConfig : adapter::WsOutputConfig {
    KucoinOutputConfig() {
        venue_id = 6;
        // Note: ws_url must be fetched dynamically via POST /api/v1/bullet-private
        ping_interval_sec = 30;
    }
};

class KucoinWsOutput : public adapter::WsOutputBase<KucoinWsOutput> {
public:
    KucoinWsOutput() = default;

    bool connect_impl();
    void disconnect_impl();
    std::string place_market_order_impl(const char* symbol, const char* side, double qty, adapter::OrderCallback cb);
    std::string place_limit_order_impl(const char* symbol, const char* side, double qty, double price, const char* tif, adapter::OrderCallback cb);
    std::string cancel_order_impl(const char* symbol, const char* order_id, adapter::OrderCallback cb);
    void parse_response_impl(std::string_view msg);

    void set_kucoin_config(const KucoinOutputConfig& cfg) {
        kucoin_config_ = cfg;
        set_config(cfg);
    }
    void set_ws_url(const std::string& url) { kucoin_config_.ws_url = url; }

private:
    std::string build_auth_payload();
    void handle_message(std::string_view msg);
    void handle_ws_connect();
    void on_auth_response(simdjson::dom::element& doc);
    void parse_order_response(simdjson::dom::element& doc);

    KucoinOutputConfig kucoin_config_;
    std::shared_ptr<WsClientAsync> ws_;
    std::atomic<bool> authenticated_{false};
};

}  // namespace ws
