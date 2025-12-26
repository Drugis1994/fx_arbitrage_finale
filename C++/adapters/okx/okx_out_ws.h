#pragma once
/**
 * okx_out_ws.h - OKX Outgoing (Private) WebSocket Wrapper
 *
 * Uses OkxWsApi (global wrapper) on a dedicated io_context thread so order
 * traffic stays isolated from market-data IO.
 */

#include <atomic>
#include <memory>
#include <string>
#include <thread>
#include <boost/asio/io_context.hpp>

#include "okx_ws_api.h"

namespace adapter {

class OkxWsOut {
public:
    OkxWsOut(const std::string& api_key,
             const std::string& api_secret,
             const std::string& passphrase);
    ~OkxWsOut();

    OkxWsOut(const OkxWsOut&) = delete;
    OkxWsOut& operator=(const OkxWsOut&) = delete;
    OkxWsOut(OkxWsOut&&) = delete;
    OkxWsOut& operator=(OkxWsOut&&) = delete;

    void start();
    void stop();
    bool is_connected() const;

    void place_market_order(const std::string& inst_id,
                            const std::string& side,
                            double quantity,
                            OkxWsApi::OrderCallback cb);

    void place_limit_order(const std::string& inst_id,
                           const std::string& side,
                           double quantity,
                           double price,
                           const std::string& time_in_force,
                           OkxWsApi::OrderCallback cb);

    void cancel_order(const std::string& inst_id,
                      const std::string& order_id,
                      OkxWsApi::OrderCallback cb);

private:
    void ensure_ioc();

    std::string api_key_;
    std::string api_secret_;
    std::string passphrase_;

    std::unique_ptr<boost::asio::io_context> ioc_;
    std::unique_ptr<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>> work_;
    std::thread io_thread_;
    std::unique_ptr<OkxWsApi> api_;
    std::atomic<bool> running_{false};
};

} // namespace adapter
