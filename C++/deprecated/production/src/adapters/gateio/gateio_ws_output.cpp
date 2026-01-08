#include "gateio_ws_output.h"
#include "utils/logger.h"

namespace adapter {

void GateioWsOut::start() {
    log_warn("gateio", "ws_out_unsupported", "WS order API not supported");
}

void GateioWsOut::stop() {}

bool GateioWsOut::is_connected() const {
    return false;
}

void GateioWsOut::place_market_order(const std::string& symbol,
                                     const std::string& side,
                                     double quantity,
                                     OrderCallback cb) {
    (void)symbol; (void)side; (void)quantity;
    log_warn("gateio", "ws_out_unsupported", "place_market_order not supported");
    if (cb) cb(false, "ws_out not supported");
}

void GateioWsOut::place_limit_order(const std::string& symbol,
                                    const std::string& side,
                                    double quantity,
                                    double price,
                                    const std::string& time_in_force,
                                    OrderCallback cb) {
    (void)symbol; (void)side; (void)quantity; (void)price; (void)time_in_force;
    log_warn("gateio", "ws_out_unsupported", "place_limit_order not supported");
    if (cb) cb(false, "ws_out not supported");
}

void GateioWsOut::cancel_order(const std::string& symbol,
                               const std::string& order_id,
                               OrderCallback cb) {
    (void)symbol; (void)order_id;
    log_warn("gateio", "ws_out_unsupported", "cancel_order not supported");
    if (cb) cb(false, "ws_out not supported");
}

} // namespace adapter
