#include "kucoin_ws_output.h"
#include "utils/logger.h"

namespace adapter {

void KucoinWsOut::start() {
    log_warn("kucoin", "ws_out_unsupported", "WS order API not supported");
}

void KucoinWsOut::stop() {}

bool KucoinWsOut::is_connected() const {
    return false;
}

void KucoinWsOut::place_market_order(const std::string& symbol,
                                     const std::string& side,
                                     double quantity,
                                     OrderCallback cb) {
    (void)symbol; (void)side; (void)quantity;
    log_warn("kucoin", "ws_out_unsupported", "place_market_order not supported");
    if (cb) cb(false, "ws_out not supported");
}

void KucoinWsOut::place_limit_order(const std::string& symbol,
                                    const std::string& side,
                                    double quantity,
                                    double price,
                                    const std::string& time_in_force,
                                    OrderCallback cb) {
    (void)symbol; (void)side; (void)quantity; (void)price; (void)time_in_force;
    log_warn("kucoin", "ws_out_unsupported", "place_limit_order not supported");
    if (cb) cb(false, "ws_out not supported");
}

void KucoinWsOut::cancel_order(const std::string& symbol,
                               const std::string& order_id,
                               OrderCallback cb) {
    (void)symbol; (void)order_id;
    log_warn("kucoin", "ws_out_unsupported", "cancel_order not supported");
    if (cb) cb(false, "ws_out not supported");
}

} // namespace adapter
