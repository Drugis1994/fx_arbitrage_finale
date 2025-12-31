#include "bybit_out_ws.h"
#include "utils/logger.h"
#include "infra/cpu_affinity.h"

namespace adapter {

// IO thread role counter - starts at 3 (0=ingestion, 1=engine, 2=execution, 3+=IO)
static std::atomic<int> s_io_thread_role{3};

BybitWsOut::BybitWsOut(const std::string& api_key,
                       const std::string& api_secret)
    : api_key_(api_key)
    , api_secret_(api_secret) {}

BybitWsOut::~BybitWsOut() {
    stop();
}

void BybitWsOut::ensure_ioc() {
    if (ioc_) return;
    ioc_ = std::make_unique<boost::asio::io_context>();
    work_ = std::make_unique<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>>(
        ioc_->get_executor());
    io_thread_ = std::thread([this]() {
        // Best-effort CPU pinning: IO threads use roles 3+ (E-cores on Apple Silicon)
        int role = s_io_thread_role.fetch_add(1, std::memory_order_relaxed);
        cpu_pin_latency_critical(role);

        running_.store(true, std::memory_order_relaxed);
        try {
            ioc_->run();
        } catch (const std::exception& e) {
            log_event("bybit", "ws_out_ioc_error", "%s", e.what());
        }
        running_.store(false, std::memory_order_relaxed);
    });
}

void BybitWsOut::start() {
    if (api_) return;
    ensure_ioc();
    api_ = std::make_unique<BybitWsApi>(*ioc_, api_key_, api_secret_);
    api_->connect();
}

void BybitWsOut::stop() {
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

bool BybitWsOut::is_connected() const {
    return api_ && api_->is_connected();
}

void BybitWsOut::place_market_order(const std::string& symbol,
                                    const std::string& side,
                                    double quantity,
                                    BybitWsApi::OrderCallback cb) {
    if (!api_) {
        if (cb) cb(false, "ws_out not initialized");
        return;
    }
    api_->place_market_order(symbol, side, quantity, std::move(cb));
}

void BybitWsOut::place_limit_order(const std::string& symbol,
                                   const std::string& side,
                                   double quantity,
                                   double price,
                                   const std::string& time_in_force,
                                   BybitWsApi::OrderCallback cb) {
    if (!api_) {
        if (cb) cb(false, "ws_out not initialized");
        return;
    }
    api_->place_limit_order(symbol, side, quantity, price, time_in_force, std::move(cb));
}

void BybitWsOut::cancel_order(const std::string& symbol,
                              const std::string& order_id,
                              BybitWsApi::OrderCallback cb) {
    if (!api_) {
        if (cb) cb(false, "ws_out not initialized");
        return;
    }
    api_->cancel_order(symbol, order_id, std::move(cb));
}

} // namespace adapter
