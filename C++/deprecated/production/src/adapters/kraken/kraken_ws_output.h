#pragma once
#error "kraken_ws_output disabled; OrderSocketExecutor is the only execution path"
/**
 * kraken_ws_output.h - Kraken Outgoing (Private) WebSocket Wrapper
 *
 * Uses KrakenWsApi (global wrapper) on a dedicated io_context thread so order
 * traffic stays isolated from market-data IO.
 */

#include <atomic>
#include <memory>
#include <string>
#include <thread>
#include <boost/asio/io_context.hpp>

#include "kraken_ws_api.h"

namespace adapter {

class KrakenWsOut {
public:
    KrakenWsOut(const std::string& api_key,
                const std::string& api_secret,
                const std::string& rest_url,
                int venue_id);
    ~KrakenWsOut();

    KrakenWsOut(const KrakenWsOut&) = delete;
    KrakenWsOut& operator=(const KrakenWsOut&) = delete;
    KrakenWsOut(KrakenWsOut&&) = delete;
    KrakenWsOut& operator=(KrakenWsOut&&) = delete;

    void start();
    void stop();
    bool is_connected() const;

    void place_market_order(const std::string& symbol,
                            const std::string& side,
                            double quantity,
                            double aggressive_price,
                            KrakenWsApi::OrderCallback cb);

    void place_ioc_order(const std::string& symbol,
                         const std::string& side,
                         double quantity,
                         double price,
                         KrakenWsApi::OrderCallback cb);

private:
    void ensure_ioc();

    std::string api_key_;
    std::string api_secret_;
    std::string rest_url_;
    int venue_id_{-1};

    std::unique_ptr<boost::asio::io_context> ioc_;
    std::unique_ptr<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>> work_;
    std::thread io_thread_;
    std::unique_ptr<KrakenWsApi> api_;
    std::atomic<bool> running_{false};
};

} // namespace adapter
