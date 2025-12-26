#include "kraken_out_ws.h"
#include "utils/logger.h"

namespace adapter {

KrakenWsOut::KrakenWsOut(const std::string& api_key,
                         const std::string& api_secret,
                         const std::string& rest_url)
    : api_key_(api_key)
    , api_secret_(api_secret)
    , rest_url_(rest_url) {}

KrakenWsOut::~KrakenWsOut() {
    stop();
}

void KrakenWsOut::ensure_ioc() {
    if (ioc_) return;
    ioc_ = std::make_unique<boost::asio::io_context>();
    work_ = std::make_unique<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>>(
        ioc_->get_executor());
    io_thread_ = std::thread([this]() {
        running_.store(true, std::memory_order_relaxed);
        try {
            ioc_->run();
        } catch (const std::exception& e) {
            log_event("kraken", "ws_out_ioc_error", "%s", e.what());
        }
        running_.store(false, std::memory_order_relaxed);
    });
}

void KrakenWsOut::start() {
    if (api_) return;
    ensure_ioc();
    api_ = std::make_unique<KrakenWsApi>(*ioc_, api_key_, api_secret_, rest_url_);
    api_->connect();
}

void KrakenWsOut::stop() {
    if (api_) {
        api_->disconnect();
    }
    if (ioc_) {
        work_.reset();
        ioc_->stop();
    }
    if (io_thread_.joinable()) {
        io_thread_.join();
    }
    if (api_) {
        api_.reset();
    }
    ioc_.reset();
    running_.store(false, std::memory_order_relaxed);
}

bool KrakenWsOut::is_connected() const {
    return api_ && api_->is_connected();
}

void KrakenWsOut::place_market_order(const std::string& symbol,
                                     const std::string& side,
                                     double quantity,
                                     double aggressive_price,
                                     KrakenWsApi::OrderCallback cb) {
    if (!api_) {
        if (cb) cb(false, "ws_out not initialized");
        return;
    }
    api_->place_market_order(symbol, side, quantity, aggressive_price, std::move(cb));
}

void KrakenWsOut::place_ioc_order(const std::string& symbol,
                                  const std::string& side,
                                  double quantity,
                                  double price,
                                  KrakenWsApi::OrderCallback cb) {
    if (!api_) {
        if (cb) cb(false, "ws_out not initialized");
        return;
    }
    api_->place_ioc_order(symbol, side, quantity, price, std::move(cb));
}

} // namespace adapter
