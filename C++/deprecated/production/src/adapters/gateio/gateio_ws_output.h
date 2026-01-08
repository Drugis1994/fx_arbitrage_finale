#pragma once
#error "gateio_ws_output disabled; OrderSocketExecutor is the only execution path"
/**
 * gateio_ws_output.h - Gate.io Outgoing (Private) WebSocket Stub
 *
 * Gate.io spot does not expose a WS order API in this repo; keep a stub
 * so adapters can depend on a consistent interface without blocking.
 */

#include <functional>
#include <string>

namespace adapter {

class GateioWsOut {
public:
    using OrderCallback = std::function<void(bool success, const std::string& response)>;

    GateioWsOut() = default;
    ~GateioWsOut() = default;

    GateioWsOut(const GateioWsOut&) = delete;
    GateioWsOut& operator=(const GateioWsOut&) = delete;
    GateioWsOut(GateioWsOut&&) = delete;
    GateioWsOut& operator=(GateioWsOut&&) = delete;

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
