#pragma once
#error "kucoin_ws_output disabled; OrderSocketExecutor is the only execution path"
/**
 * kucoin_ws_output.h - KuCoin Outgoing (Private) WebSocket Stub
 *
 * KuCoin spot does not expose a WS order API in this repo; keep a stub
 * so adapters can depend on a consistent interface without blocking.
 */

#include <functional>
#include <string>

namespace adapter {

class KucoinWsOut {
public:
    using OrderCallback = std::function<void(bool success, const std::string& response)>;

    KucoinWsOut() = default;
    ~KucoinWsOut() = default;

    KucoinWsOut(const KucoinWsOut&) = delete;
    KucoinWsOut& operator=(const KucoinWsOut&) = delete;
    KucoinWsOut(KucoinWsOut&&) = delete;
    KucoinWsOut& operator=(KucoinWsOut&&) = delete;

    void start();
    void stop();
    bool is_connected() const;

    void place_market_order(const std::string& symbol,
                            const std::string& side,
                            double quantity,
                            OrderCallback cb);

    void place_limit_order(const std::string& symbol,
                           const std::string& side,
                           double quantity,
                           double price,
                           const std::string& time_in_force,
                           OrderCallback cb);

    void cancel_order(const std::string& symbol,
                      const std::string& order_id,
                      OrderCallback cb);
};

} // namespace adapter
