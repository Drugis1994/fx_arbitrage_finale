#pragma once
/**
 * bybit_out_ws.h - Bybit Outgoing (Private) WebSocket Wrapper
 *
 * Uses BybitWsApi (global wrapper) on a dedicated io_context thread so order
 * traffic stays isolated from market-data IO.
 */

#include <atomic>
#include <memory>
#include <string>
#include <thread>
#include <boost/asio/io_context.hpp>

#include "bybit_ws_api.h"

namespace adapter {

class BybitWsOut {
public:
    BybitWsOut(const std::string& api_key,
               const std::string& api_secret);
    ~BybitWsOut();

    BybitWsOut(const BybitWsOut&) = delete;
    BybitWsOut& operator=(const BybitWsOut&) = delete;
    BybitWsOut(BybitWsOut&&) = delete;
    BybitWsOut& operator=(BybitWsOut&&) = delete;

    void start();
    void stop();
    bool is_connected() const;
    bool is_authenticated() const { return is_connected(); }  // Auth happens on connect

    void place_market_order(const std::string& symbol,
                            const std::string& side,
                            double quantity,
                            BybitWsApi::OrderCallback cb);

    void place_limit_order(const std::string& symbol,
                           const std::string& side,
                           double quantity,
                           double price,
                           const std::string& time_in_force,
                           BybitWsApi::OrderCallback cb);

    void cancel_order(const std::string& symbol,
                      const std::string& order_id,
                      BybitWsApi::OrderCallback cb);

private:
    void ensure_ioc();

    std::string api_key_;
    std::string api_secret_;

    std::unique_ptr<boost::asio::io_context> ioc_;
    std::unique_ptr<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>> work_;
    std::thread io_thread_;
    std::unique_ptr<BybitWsApi> api_;
    std::atomic<bool> running_{false};
};

} // namespace adapter
