// binance_fix_order_executor.cpp - FIX order execution implementation
#include "binance_fix_order_executor.h"
#include "utils/logger.h"
#include "infra/cpu_affinity.h"
#include "core/config/params.h"
#include "core/utils/thread_utils.h"
#include <chrono>
#include <cstring>
#include <future>

namespace binance_fix {

// IO thread role counter - starts at 3 (0=ingestion, 1=engine, 2=execution, 3+=IO)
static std::atomic<int> s_io_thread_role{params::tuning::IO_THREAD_ROLE_BASE};

BinanceFixOrderExecutor::~BinanceFixOrderExecutor() {
    disconnect();
}

bool BinanceFixOrderExecutor::init(const std::string& api_key,
                                    const std::string& ed25519_key,
                                    bool use_testnet,
                                    const std::string& sender_comp_id) {
    api_key_ = api_key;
    ed25519_key_ = ed25519_key;
    use_testnet_ = use_testnet;
    sender_comp_id_ = sender_comp_id;

    // Validate sender_comp_id (1-8 chars)
    if (sender_comp_id_.empty() || sender_comp_id_.size() > 8) {
        log_error("fix_executor", "init_failed", "SenderCompID must be 1-8 chars");
        return false;
    }

    return true;
}

bool BinanceFixOrderExecutor::connect() {
    if (fix_client_ && fix_client_->is_connected()) {
        return true;  // Already connected
    }

    // Create IO context
    io_ctx_ = std::make_unique<boost::asio::io_context>();
    work_guard_ = std::make_unique<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>>(
        io_ctx_->get_executor());

    // Select endpoint
    auto endpoint = use_testnet_ ? ENDPOINT_ORDER_ENTRY_TESTNET : ENDPOINT_ORDER_ENTRY;

    // Create FIX client
    fix_client_ = std::make_shared<BinanceFixClient>(
        *io_ctx_, api_key_, ed25519_key_, sender_comp_id_, endpoint);

    // Start IO thread with CPU pinning
    io_thread_ = std::thread([this]() {
        thread_utils::set_thread_name("bnfix_exec");
        // Best-effort CPU pinning: IO threads use roles 3+ (E-cores on Apple Silicon)
        int role = s_io_thread_role.fetch_add(1, std::memory_order_relaxed);
        cpu_pin_latency_critical(role);

        io_ctx_->run();
    });

    // Connect (blocking via promise)
    std::promise<bool> connect_promise;
    auto connect_future = connect_promise.get_future();
    fix_client_->connect([&connect_promise](bool success) {
        connect_promise.set_value(success);
    });
    if (!connect_future.get()) {
        log_error("fix_executor", "connect_failed", "FIX connection failed");
        disconnect();
        return false;
    }

    log_info("fix_executor", "connected", "FIX order executor connected");
    return true;
}

void BinanceFixOrderExecutor::disconnect() {
    if (fix_client_) {
        fix_client_->disconnect();
        fix_client_.reset();
    }

    if (work_guard_) {
        work_guard_.reset();
    }

    if (io_ctx_) {
        io_ctx_->stop();
    }

    if (io_thread_.joinable()) {
        io_thread_.join();
    }

    io_ctx_.reset();
}

bool BinanceFixOrderExecutor::is_connected() const {
    return fix_client_ && fix_client_->is_connected();
}

void BinanceFixOrderExecutor::set_fees(double taker_fee_bps, double maker_fee_bps) {
    taker_fee_bps_ = taker_fee_bps;
    maker_fee_bps_ = maker_fee_bps;
}

char BinanceFixOrderExecutor::to_fix_side(const char* side_str) {
    if (!side_str) return side::Buy;
    char c = side_str[0];
    if (c == 'B' || c == 'b') return side::Buy;
    if (c == 'S' || c == 's') return side::Sell;
    return side::Buy;
}

// =============================================================================
// Synchronous Order Execution
// =============================================================================

int BinanceFixOrderExecutor::place_market_order(const std::string& symbol,
                                                  const char* side_str,
                                                  double qty,
                                                  venue_fill_t* out) {
    if (!is_connected()) return -1;

    char fix_side = to_fix_side(side_str);

    // Create pending order
    auto pending = std::make_shared<PendingOrder>();
    std::string cl_ord_id;

    {
        std::lock_guard<std::mutex> lock(pending_mutex_);
        cl_ord_id = fix_client_->send_market_order(symbol, fix_side, qty,
            [pending](const FixMessage& msg) {
                std::lock_guard<std::mutex> lock(pending->mtx);
                pending->result = msg;
                if (msg.is_terminal()) {
                    pending->completed = true;
                    pending->error_code = (msg.ord_status == ordstatus::Rejected) ? -1 : 0;
                    pending->cv.notify_one();
                }
            });
        pending_orders_[cl_ord_id] = pending;
    }

    orders_sent_++;

    // Wait for completion
    {
        std::unique_lock<std::mutex> lock(pending->mtx);
        if (!pending->cv.wait_for(lock, std::chrono::seconds(params::timing::ORDER_FUTURE_WAIT_SEC), [&]{ return pending->completed; })) {
            log_warn("fix_executor", "timeout", "Market order timeout: %s", cl_ord_id.c_str());
            return -2;  // Timeout
        }
    }

    // Extract result
    if (out) {
        out->size = pending->result.cum_qty;
        out->price = pending->result.avg_px;
        out->commission = pending->result.cum_qty * pending->result.avg_px * (taker_fee_bps_ / params::tuning::BPS_SCALE);
        strncpy(out->commission_asset, "BNB", sizeof(out->commission_asset) - 1);
    }

    if (pending->error_code == 0) {
        orders_filled_++;
    } else {
        orders_rejected_++;
    }

    // Cleanup
    {
        std::lock_guard<std::mutex> lock(pending_mutex_);
        pending_orders_.erase(cl_ord_id);
    }

    return pending->error_code;
}

int BinanceFixOrderExecutor::place_limit_order(const std::string& symbol,
                                                 const char* side_str,
                                                 double qty,
                                                 double price,
                                                 venue_order_t* out) {
    if (!is_connected()) return -1;

    char fix_side = to_fix_side(side_str);

    auto pending = std::make_shared<PendingOrder>();
    std::string cl_ord_id;

    {
        std::lock_guard<std::mutex> lock(pending_mutex_);
        cl_ord_id = fix_client_->send_limit_order(symbol, fix_side, qty, price, tif::GTC,
            [pending](const FixMessage& msg) {
                std::lock_guard<std::mutex> lock(pending->mtx);
                pending->result = msg;
                // For limit orders, "New" is also a valid completion state
                if (msg.is_terminal() || msg.ord_status == ordstatus::New) {
                    pending->completed = true;
                    pending->error_code = (msg.ord_status == ordstatus::Rejected) ? -1 : 0;
                    pending->cv.notify_one();
                }
            });
        pending_orders_[cl_ord_id] = pending;
    }

    orders_sent_++;

    // Wait for completion
    {
        std::unique_lock<std::mutex> lock(pending->mtx);
        if (!pending->cv.wait_for(lock, std::chrono::seconds(params::timing::ORDER_FUTURE_WAIT_SEC), [&]{ return pending->completed; })) {
            return -2;
        }
    }

    if (out) {
        strncpy(out->order_id, cl_ord_id.c_str(), sizeof(out->order_id) - 1);
        strncpy(out->symbol, symbol.c_str(), sizeof(out->symbol) - 1);
        out->price = price;
        out->size = qty;
        out->filled = pending->result.cum_qty;
        out->avg_price = pending->result.avg_px;
    }

    {
        std::lock_guard<std::mutex> lock(pending_mutex_);
        pending_orders_.erase(cl_ord_id);
    }

    return pending->error_code;
}

int BinanceFixOrderExecutor::place_ioc_order(const std::string& symbol,
                                               const char* side_str,
                                               double qty,
                                               double price,
                                               venue_fill_t* out) {
    if (!is_connected()) return -1;

    char fix_side = to_fix_side(side_str);

    auto pending = std::make_shared<PendingOrder>();
    std::string cl_ord_id;

    {
        std::lock_guard<std::mutex> lock(pending_mutex_);
        cl_ord_id = fix_client_->send_ioc_order(symbol, fix_side, qty, price,
            [pending](const FixMessage& msg) {
                std::lock_guard<std::mutex> lock(pending->mtx);
                pending->result = msg;
                if (msg.is_terminal()) {
                    pending->completed = true;
                    pending->error_code = (msg.ord_status == ordstatus::Rejected) ? -1 : 0;
                    pending->cv.notify_one();
                }
            });
        pending_orders_[cl_ord_id] = pending;
    }

    orders_sent_++;

    {
        std::unique_lock<std::mutex> lock(pending->mtx);
        if (!pending->cv.wait_for(lock, std::chrono::seconds(params::timing::ORDER_FUTURE_WAIT_SEC), [&]{ return pending->completed; })) {
            return -2;
        }
    }

    if (out) {
        out->size = pending->result.cum_qty;
        out->price = pending->result.avg_px;
        out->commission = pending->result.cum_qty * pending->result.avg_px * (taker_fee_bps_ / params::tuning::BPS_SCALE);
    }

    if (pending->result.cum_qty > 0) {
        orders_filled_++;
    }

    {
        std::lock_guard<std::mutex> lock(pending_mutex_);
        pending_orders_.erase(cl_ord_id);
    }

    return pending->error_code;
}

int BinanceFixOrderExecutor::place_fok_order(const std::string& symbol,
                                               const char* side_str,
                                               double qty,
                                               double price,
                                               venue_fill_t* out) {
    if (!is_connected()) return -1;

    char fix_side = to_fix_side(side_str);

    auto pending = std::make_shared<PendingOrder>();
    std::string cl_ord_id;

    {
        std::lock_guard<std::mutex> lock(pending_mutex_);
        cl_ord_id = fix_client_->send_fok_order(symbol, fix_side, qty, price,
            [pending](const FixMessage& msg) {
                std::lock_guard<std::mutex> lock(pending->mtx);
                pending->result = msg;
                if (msg.is_terminal()) {
                    pending->completed = true;
                    pending->error_code = (msg.ord_status == ordstatus::Rejected) ? -1 : 0;
                    pending->cv.notify_one();
                }
            });
        pending_orders_[cl_ord_id] = pending;
    }

    orders_sent_++;

    {
        std::unique_lock<std::mutex> lock(pending->mtx);
        if (!pending->cv.wait_for(lock, std::chrono::seconds(params::timing::ORDER_FUTURE_WAIT_SEC), [&]{ return pending->completed; })) {
            return -2;
        }
    }

    if (out) {
        out->size = pending->result.cum_qty;
        out->price = pending->result.avg_px;
        out->commission = pending->result.cum_qty * pending->result.avg_px * (taker_fee_bps_ / params::tuning::BPS_SCALE);
    }

    if (pending->result.cum_qty > 0) {
        orders_filled_++;
    }

    {
        std::lock_guard<std::mutex> lock(pending_mutex_);
        pending_orders_.erase(cl_ord_id);
    }

    return pending->error_code;
}

int BinanceFixOrderExecutor::cancel_order(const std::string& orig_cl_ord_id,
                                            const std::string& symbol,
                                            const char* side_str) {
    if (!is_connected()) return -1;

    char fix_side = to_fix_side(side_str);

    // Fire-and-forget cancel - confirmation comes via execution report
    fix_client_->cancel_order(orig_cl_ord_id, symbol, fix_side);

    return 0;
}

// =============================================================================
// Asynchronous Order Execution
// =============================================================================

async_order_t* BinanceFixOrderExecutor::place_market_order_async(const std::string& symbol,
                                                                   const char* side_str,
                                                                   double qty,
                                                                   on_async_order_cb callback,
                                                                   void* user_data) {
    if (!is_connected()) return nullptr;

    char fix_side = to_fix_side(side_str);

    async_order_t* order = async_pool_.acquire();
    if (!order) return nullptr;

    order->user_data = user_data;
    async_order_status_store(order, ASYNC_ORDER_PENDING);

    fix_client_->send_market_order(symbol, fix_side, qty,
        [this, order, callback](const FixMessage& msg) {
            order->fill.size = msg.cum_qty;
            order->fill.price = msg.avg_px;
            order->fill.commission = msg.cum_qty * msg.avg_px * (taker_fee_bps_ / params::tuning::BPS_SCALE);

            if (msg.is_terminal()) {
                if (msg.ord_status == ordstatus::Filled) {
                    async_order_status_store(order, ASYNC_ORDER_FILLED);
                    orders_filled_++;
                } else if (msg.ord_status == ordstatus::Rejected) {
                    async_order_status_store(order, ASYNC_ORDER_REJECTED);
                    orders_rejected_++;
                } else {
                    async_order_status_store(order, ASYNC_ORDER_TIMEOUT);
                }

                if (callback) {
                    callback(order, order->user_data);
                }
            }
        });

    orders_sent_++;
    return order;
}

async_order_t* BinanceFixOrderExecutor::place_ioc_order_async(const std::string& symbol,
                                                                const char* side_str,
                                                                double qty,
                                                                double price,
                                                                on_async_order_cb callback,
                                                                void* user_data) {
    if (!is_connected()) return nullptr;

    char fix_side = to_fix_side(side_str);

    async_order_t* order = async_pool_.acquire();
    if (!order) return nullptr;

    order->user_data = user_data;
    async_order_status_store(order, ASYNC_ORDER_PENDING);

    fix_client_->send_ioc_order(symbol, fix_side, qty, price,
        [this, order, callback](const FixMessage& msg) {
            order->fill.size = msg.cum_qty;
            order->fill.price = msg.avg_px;
            order->fill.commission = msg.cum_qty * msg.avg_px * (taker_fee_bps_ / params::tuning::BPS_SCALE);

            if (msg.is_terminal()) {
                if (msg.cum_qty > 0) {
                    async_order_status_store(order, ASYNC_ORDER_FILLED);
                    orders_filled_++;
                } else {
                    async_order_status_store(order, ASYNC_ORDER_TIMEOUT);
                }

                if (callback) {
                    callback(order, order->user_data);
                }
            }
        });

    orders_sent_++;
    return order;
}

} // namespace binance_fix
