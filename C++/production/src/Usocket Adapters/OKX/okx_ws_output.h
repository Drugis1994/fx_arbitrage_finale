#pragma once
/**
 * okx_ws_output.h - OKX Order Execution WebSocket (WsOutputBase)
 *
 * Inherits from WsOutputBase - only implements venue-specific order logic.
 *
 * OKX WebSocket API: https://www.okx.com/docs-v5/en/#websocket-api-trade
 */

#include "websocket/ws_output_base.h"
#include "websocket/ws_client_async.h"
#include "auth/hmac_ultra.h"
#include "order_event_bus_okx.h"
#include "utils/logger.h"
#include "config/params.h"

#include <simdjson.h>

namespace ws {

// =============================================================================
// OKX-specific output configuration
// =============================================================================
struct OkxOutputConfig : adapter::WsOutputConfig {
    OkxOutputConfig() {
        venue_id = params::venues::okx::DEFAULT_VENUE_ID;
        ws_url = "wss://ws.okx.com:8443/ws/v5/private";
        ping_interval_sec = params::venues::okx::WS_PING_SEC;
    }
    static constexpr size_t kDefaultWriteQueueBytes = 512 * 1024;
    int order_expire_ms{params::venues::okx::ORDER_EXP_TIME_MS};
    size_t max_write_queue_bytes{kDefaultWriteQueueBytes};
};

// =============================================================================
// OkxWsOutput - Inherits boilerplate from WsOutputBase
// =============================================================================
class OkxWsOutput : public adapter::WsOutputBase<OkxWsOutput> {
public:
    OkxWsOutput() = default;

    // -------------------------------------------------------------------------
    // Required implementations for WsOutputBase
    // -------------------------------------------------------------------------

    /** Establish WebSocket connection and authenticate */
    bool connect_impl();

    /** Cleanup on disconnect */
    void disconnect_impl();

    /** Place a market order - returns client order ID */
    std::string place_market_order_impl(const char* symbol, const char* side,
                                         double qty, adapter::OrderCallback cb);

    /** Place a limit order - returns client order ID */
    std::string place_limit_order_impl(const char* symbol, const char* side,
                                        double qty, double price, const char* tif,
                                        adapter::OrderCallback cb);

    /** Cancel an order */
    std::string cancel_order_impl(const char* symbol, const char* order_id,
                                   adapter::OrderCallback cb);

    /** Parse WebSocket response */
    void parse_response_impl(std::string_view msg);

    // -------------------------------------------------------------------------
    // OKX-specific config
    // -------------------------------------------------------------------------
    void set_okx_config(const OkxOutputConfig& cfg) {
        okx_config_ = cfg;
        set_config(cfg);
    }

private:
    // Authentication
    std::string build_login_payload();
    void on_login_response(simdjson::ondemand::object& doc);

    // Response parsing
    void parse_order_response(simdjson::ondemand::object& doc);
    void parse_orders_push(simdjson::ondemand::object& doc);  // Orders channel fills

    // WebSocket handlers
    void handle_message(std::string_view msg);
    void handle_ws_connect();

    // State
    OkxOutputConfig okx_config_;
    std::shared_ptr<WsClientAsync> ws_;
    std::atomic<bool> authenticated_{false};
};

}  // namespace ws
