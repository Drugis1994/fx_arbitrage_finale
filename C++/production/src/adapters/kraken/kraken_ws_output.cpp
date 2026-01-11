#include "kraken_ws_output.h"
#include "utils/logger.h"
#include "infra/cpu_affinity.h"
#include "core/config/params.h"

namespace adapter {

// IO thread role counter - starts at 3 (0=ingestion, 1=engine, 2=execution, 3+=IO)
static std::atomic<int> s_io_thread_role{params::tuning::IO_THREAD_ROLE_BASE};

KrakenWsOut::KrakenWsOut(const std::string& api_key,
                         const std::string& api_secret,
                         const std::string& rest_url,
                         int venue_id)
    : api_key_(api_key)
    , api_secret_(api_secret)
    , rest_url_(rest_url)
    , venue_id_(venue_id) {}

KrakenWsOut::~KrakenWsOut() {
    stop();
}

void KrakenWsOut::run_loop() {
    // Best-effort CPU pinning: IO threads use roles 3+ (E-cores on Apple Silicon)
    int role = s_io_thread_role.fetch_add(1, std::memory_order_relaxed);
    cpu_pin_latency_critical(role);

    running_.store(true, std::memory_order_relaxed);
    while (!stop_.load(std::memory_order_relaxed)) {
        std::function<void()> task;
        {
            std::unique_lock<std::mutex> lock(task_mtx_);
            task_cv_.wait(lock, [this]() {
                return stop_.load(std::memory_order_relaxed) || !tasks_.empty();
            });
            if (stop_.load(std::memory_order_relaxed)) {
                break;
            }
            task = std::move(tasks_.front());
            tasks_.pop_front();
        }
        if (task) {
            task();
        }
    }
    running_.store(false, std::memory_order_relaxed);
}

void KrakenWsOut::enqueue_task(std::function<void()> fn) {
    if (!fn) return;
    {
        std::lock_guard<std::mutex> lock(task_mtx_);
        tasks_.push_back(std::move(fn));
    }
    task_cv_.notify_one();
}

void KrakenWsOut::start() {
    if (api_) return;
    if (!io_thread_.joinable()) {
        stop_.store(false, std::memory_order_relaxed);
        io_thread_ = std::thread([this]() { run_loop(); });
    }
    api_ = std::make_unique<KrakenWsApi>(api_key_, api_secret_, rest_url_);
    api_->set_venue_id(venue_id_);
    api_->connect();
}

void KrakenWsOut::stop() {
    if (api_) {
        api_->disconnect();
    }
    stop_.store(true, std::memory_order_relaxed);
    task_cv_.notify_all();
    if (io_thread_.joinable()) {
        io_thread_.join();
    }
    {
        std::lock_guard<std::mutex> lock(task_mtx_);
        tasks_.clear();
    }
    if (api_) {
        api_.reset();
    }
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
    enqueue_task([this, symbol, side, quantity, aggressive_price, cb = std::move(cb)]() mutable {
        if (!api_) {
            if (cb) cb(false, "ws_out not initialized");
            return;
        }
        api_->place_market_order(symbol, side, quantity, aggressive_price, std::move(cb));
    });
}

void KrakenWsOut::place_market_order(const std::string& symbol,
                                     const std::string& side,
                                     double quantity,
                                     double aggressive_price,
                                     async_order_t* async_order,
                                     on_async_order_cb async_cb,
                                     void* async_user,
                                     KrakenWsApi::OrderCallback cb) {
    if (!api_) {
        if (cb) cb(false, "ws_out not initialized");
        return;
    }
    enqueue_task([this, symbol, side, quantity, aggressive_price,
                  async_order, async_cb, async_user,
                  cb = std::move(cb)]() mutable {
        if (!api_) {
            if (cb) cb(false, "ws_out not initialized");
            return;
        }
        api_->place_market_order(symbol, side, quantity, aggressive_price,
                                 async_order, async_cb, async_user, std::move(cb));
    });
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
    enqueue_task([this, symbol, side, quantity, price, cb = std::move(cb)]() mutable {
        if (!api_) {
            if (cb) cb(false, "ws_out not initialized");
            return;
        }
        api_->place_ioc_order(symbol, side, quantity, price, std::move(cb));
    });
}

void KrakenWsOut::place_ioc_order(const std::string& symbol,
                                  const std::string& side,
                                  double quantity,
                                  double price,
                                  async_order_t* async_order,
                                  on_async_order_cb async_cb,
                                  void* async_user,
                                  KrakenWsApi::OrderCallback cb) {
    if (!api_) {
        if (cb) cb(false, "ws_out not initialized");
        return;
    }
    enqueue_task([this, symbol, side, quantity, price,
                  async_order, async_cb, async_user,
                  cb = std::move(cb)]() mutable {
        if (!api_) {
            if (cb) cb(false, "ws_out not initialized");
            return;
        }
        api_->place_ioc_order(symbol, side, quantity, price,
                              async_order, async_cb, async_user, std::move(cb));
    });
}

bool KrakenWsOut::wait_for_balances_snapshot(int timeout_ms) {
    if (!api_) return false;
    if (api_->reconcile_error(nullptr) != kraken::ws::ReconcileError::None) {
        return false;
    }
    const bool ok = api_->wait_for_balances_snapshot(timeout_ms);
    if (!ok) {
        api_->note_snapshot_timeout("balances");
    }
    return ok;
}

bool KrakenWsOut::wait_for_executions_snapshot(int timeout_ms) {
    if (!api_) return false;
    if (api_->reconcile_error(nullptr) != kraken::ws::ReconcileError::None) {
        return false;
    }
    const bool ok = api_->wait_for_executions_snapshot(timeout_ms);
    if (!ok) {
        api_->note_snapshot_timeout("executions");
    }
    return ok;
}

size_t KrakenWsOut::copy_balances(venue_balance_t* out, size_t max) {
    return api_ ? api_->copy_balances(out, max) : 0;
}

size_t KrakenWsOut::copy_open_orders(venue_order_t* out, size_t max) {
    return api_ ? api_->copy_open_orders(out, max) : 0;
}

kraken::ws::ReconcileError KrakenWsOut::reconcile_error(std::string* detail) const {
    return api_ ? api_->reconcile_error(detail) : kraken::ws::ReconcileError::WsConnectFailed;
}

void KrakenWsOut::cancel_all_orders() {
    if (!api_) return;
    enqueue_task([this]() {
        if (api_) api_->cancel_all_orders();
    });
}

void KrakenWsOut::cancel_all_orders_after_once(int timeout_sec) {
    if (!api_ || timeout_sec <= 0) return;
    enqueue_task([this, timeout_sec]() {
        if (api_) api_->cancel_all_orders_after_once(timeout_sec);
    });
}

} // namespace adapter
