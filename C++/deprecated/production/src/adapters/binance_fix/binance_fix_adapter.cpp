// binance_fix_adapter.cpp - Binance FIX API adapter implementation
#include "binance_fix_adapter.h"
#include "http/http_client.h"  // http_get, http_post
#include "auth/hmac_sha256.h"
#include "utils/logger.h"
#include "utils/ticks.h"
#include "venue/venue_symbol_normalizer.h"  // sym_to_venue
#include "infra/cpu_affinity.h"
#include "core/utils/thread_utils.h"
#include "core/config/params.h"
#include "parsing/fast_parser.h"
#include <simdjson.h>
#include <chrono>
#include <cstring>

namespace adapter {

// IO thread role counter - starts at IO base (0=ingestion, 1=engine, 2=execution, 3+=IO)
static std::atomic<int> s_io_thread_role{params::tuning::IO_THREAD_ROLE_BASE};

// =============================================================================
// C API Trampolines
// =============================================================================

static int fix_connect(venue_stream_t* s, const char** symbols, size_t n_symbols, int channels) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    return adapter->connect(symbols, n_symbols, channels);
}

static void fix_disconnect(venue_stream_t* s) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    adapter->disconnect();
}

static async_order_t* fix_place_market_async(venue_stream_t* s, const char* sym, const char* side,
                                              double size, on_async_order_cb cb, void* user) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    return adapter->place_market_async(sym, side, size, cb, user);
}

static async_order_t* fix_place_ioc_async(venue_stream_t* s, const char* sym, const char* side,
                                           double size, double price, on_async_order_cb cb, void* user) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    return adapter->place_ioc_async(sym, side, size, price, cb, user);
}

static int fix_place_limit(venue_stream_t* s, const char* sym, const char* side,
                           double size, double price, venue_order_t* out) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    return adapter->place_limit(sym, side, size, price, out);
}

static int fix_cancel_order(venue_stream_t* s, const char* order_id) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    return adapter->cancel_order(order_id);
}

static int fix_get_open_orders(venue_stream_t* s, venue_order_t* out, size_t max, size_t* n) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    return adapter->get_open_orders(out, max, n);
}

static int fix_get_balances(venue_stream_t* s, venue_balance_t* out, size_t max, size_t* n) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    return adapter->get_balances(out, max, n);
}

static double fix_get_taker_fee_bps(venue_stream_t* s) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    return adapter->get_taker_fee_bps();
}

static double fix_get_maker_fee_bps(venue_stream_t* s) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    return adapter->get_maker_fee_bps();
}

static int fix_is_connected(venue_stream_t* s) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    return adapter->is_connected() ? 1 : 0;
}

static void fix_destroy(venue_stream_t* s) {
    auto* adapter = static_cast<BinanceFixAdapter*>(s->state);
    delete adapter;
}

// =============================================================================
// BinanceFixAdapter Implementation
// =============================================================================

BinanceFixAdapter::BinanceFixAdapter() = default;

BinanceFixAdapter::~BinanceFixAdapter() {
    disconnect();
}

bool BinanceFixAdapter::init(const venue_config_t* cfg) {
    if (!cfg) return false;

    api_key_ = cfg->api_key ? cfg->api_key : "";
    api_secret_ = cfg->api_secret ? cfg->api_secret : "";
    ed25519_key_ = cfg->ed25519_private_key ? cfg->ed25519_private_key : "";

    // FIX requires Ed25519
    if (ed25519_key_.empty()) {
        log_error("binance_fix", "init", "FIX API requires Ed25519 key (ed25519_private_key)");
        return false;
    }

    if (cfg->rest_url && cfg->rest_url[0]) {
        rest_url_ = cfg->rest_url;
    }

    use_testnet_ = (rest_url_.find("testnet") != std::string::npos);

    // Setup venue_stream_t interface
    stream_.name = "binance_fix";
    stream_.venue_id = cfg->venue_id;
    stream_.state = this;

    // Function pointers
    stream_.connect = fix_connect;
    stream_.disconnect = fix_disconnect;
    stream_.place_market_async = fix_place_market_async;
    stream_.place_ioc_async = fix_place_ioc_async;
    stream_.place_limit = fix_place_limit;
    stream_.cancel_order = fix_cancel_order;
    stream_.get_open_orders = fix_get_open_orders;
    stream_.get_balances = fix_get_balances;
    stream_.get_taker_fee_bps = fix_get_taker_fee_bps;
    stream_.get_maker_fee_bps = fix_get_maker_fee_bps;
    stream_.is_connected = fix_is_connected;
    stream_.destroy = fix_destroy;

    // NULL out methods not supported by FIX order entry
    stream_.place_market = nullptr;  // Use async version
    stream_.place_ioc = nullptr;     // Use async version
    stream_.attach_on_quote = nullptr;  // Market data via separate FIX connection
    stream_.attach_on_depth = nullptr;

    log_info("binance_fix", "init", "FIX adapter initialized (testnet=%d)", use_testnet_ ? 1 : 0);
    return true;
}

int BinanceFixAdapter::connect(const char** symbols, size_t n_symbols, int channels) {
    (void)channels;  // FIX order entry doesn't use channel flags

    if (fix_client_ && fix_client_->is_connected()) {
        return 0;  // Already connected
    }

    // Build symbol mappings
    for (size_t i = 0; i < n_symbols; ++i) {
        const char* sym = symbols[i];
        std::string bn_sym = sym_to_venue(sym, VENUE_BINANCE);
        symbol_to_binance_[sym] = bn_sym;
        binance_to_symbol_[bn_sym] = sym;
    }

    // Load trading fees first (via REST)
    load_trading_fees();

    // Create io_context
    io_ctx_ = std::make_unique<boost::asio::io_context>();
    work_guard_ = std::make_unique<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>>(
        io_ctx_->get_executor());

    // Create FIX client
    // SenderCompID must be 1-8 chars per Binance FIX spec
    static const std::string SENDER_COMP_ID = "BNFIX01";
    auto endpoint = use_testnet_ ? binance_fix::ENDPOINT_ORDER_ENTRY_TESTNET
                                 : binance_fix::ENDPOINT_ORDER_ENTRY;

    fix_client_ = std::make_shared<binance_fix::BinanceFixClient>(
        *io_ctx_, api_key_, ed25519_key_, SENDER_COMP_ID, endpoint);

    // Setup callbacks
    fix_client_->set_on_message([this](const binance_fix::FixMessage& msg) {
        handle_execution_report(msg);
    });

    fix_client_->set_on_disconnect([](const std::string& reason) {
        log_warn("binance_fix", "disconnected", "FIX disconnected: %s", reason.c_str());
    });

    // Start IO thread with CPU pinning
    io_thread_ = std::thread([this]() {
        thread_utils::set_thread_name("bnfix_io");
        // Best-effort CPU pinning: IO threads use roles 3+ (E-cores on Apple Silicon)
        int role = s_io_thread_role.fetch_add(1, std::memory_order_relaxed);
        cpu_pin_latency_critical(role);

        io_ctx_->run();
    });

    // Connect synchronously
    std::promise<bool> connect_promise;
    auto connect_future = connect_promise.get_future();

    fix_client_->connect([&connect_promise](bool success) {
        connect_promise.set_value(success);
    });

    bool connected = connect_future.get();
    if (connected) {
        log_info("binance_fix", "connected", "FIX session established with %zu symbols", n_symbols);
        return 0;
    } else {
        log_error("binance_fix", "connect_failed", "Failed to establish FIX session");
        return -1;
    }
}

void BinanceFixAdapter::disconnect() {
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

bool BinanceFixAdapter::is_connected() const {
    return fix_client_ && fix_client_->is_connected();
}

// =============================================================================
// Trading
// =============================================================================

async_order_t* BinanceFixAdapter::place_market_async(const char* symbol, const char* side,
                                                      double size, on_async_order_cb callback,
                                                      void* user_data) {
    if (!fix_client_ || !fix_client_->is_connected()) {
        return nullptr;
    }

    std::string bn_sym = to_binance_symbol(symbol);
    char fix_side = to_fix_side(side);

    // Allocate async order from pool
    async_order_t* order = async_pool_.acquire();
    if (!order) return nullptr;

    order->user_data = user_data;
    async_order_status_store(order, ASYNC_ORDER_PENDING);

    // Send FIX order
    std::string cl_ord_id = fix_client_->send_market_order(
        bn_sym, fix_side, size,
        [this, order, callback](const binance_fix::FixMessage& msg) {
            // Fill order result
            order->fill.size = msg.cum_qty;
            order->fill.price = msg.avg_px;
            order->fill.commission = msg.cum_qty * msg.avg_px * (taker_fee_bps_ / params::tuning::BPS_SCALE);
            strncpy(order->fill.commission_asset, "USDT", sizeof(order->fill.commission_asset) - 1);

            if (msg.is_terminal()) {
                if (msg.ord_status == binance_fix::ordstatus::Filled) {
                    async_order_status_store(order, ASYNC_ORDER_FILLED);
                    orders_filled_++;
                } else if (msg.ord_status == binance_fix::ordstatus::Rejected) {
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

    strncpy(order->fill.order_id, cl_ord_id.c_str(), sizeof(order->fill.order_id) - 1);
    orders_sent_++;

    return order;
}

async_order_t* BinanceFixAdapter::place_ioc_async(const char* symbol, const char* side,
                                                   double size, double price,
                                                   on_async_order_cb callback, void* user_data) {
    if (!fix_client_ || !fix_client_->is_connected()) {
        return nullptr;
    }

    std::string bn_sym = to_binance_symbol(symbol);
    char fix_side = to_fix_side(side);

    async_order_t* order = async_pool_.acquire();
    if (!order) return nullptr;

    order->user_data = user_data;
    async_order_status_store(order, ASYNC_ORDER_PENDING);

    std::string cl_ord_id = fix_client_->send_ioc_order(
        bn_sym, fix_side, size, price,
        [this, order, callback](const binance_fix::FixMessage& msg) {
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

    strncpy(order->fill.order_id, cl_ord_id.c_str(), sizeof(order->fill.order_id) - 1);
    orders_sent_++;

    return order;
}

int BinanceFixAdapter::place_limit(const char* symbol, const char* side,
                                    double size, double price, venue_order_t* out) {
    if (!fix_client_ || !fix_client_->is_connected()) {
        return -1;
    }

    std::string bn_sym = to_binance_symbol(symbol);
    char fix_side = to_fix_side(side);

    // Create pending result for sync wait
    auto result = std::make_shared<PendingOrderResult>();
    std::string cl_ord_id = generate_client_order_id();

    {
        std::lock_guard<std::mutex> lock(pending_mutex_);
        pending_orders_[cl_ord_id] = result;
    }

    // Send order
    fix_client_->send_limit_order(
        bn_sym, fix_side, size, price, binance_fix::tif::GTC,
        [result](const binance_fix::FixMessage& msg) {
            std::lock_guard<std::mutex> lock(result->mtx);

            if (msg.ord_status == binance_fix::ordstatus::Rejected) {
                result->error_code = -1;
            } else {
                result->fill.size = msg.cum_qty;
                result->fill.price = msg.avg_px;
            }

            if (msg.is_terminal() || msg.ord_status == binance_fix::ordstatus::New) {
                result->completed = true;
                result->cv.notify_one();
            }
        });

    // Wait for response
    {
        std::unique_lock<std::mutex> lock(result->mtx);
        result->cv.wait_for(lock, std::chrono::seconds(params::timing::ORDER_FUTURE_WAIT_SEC), [&result]() {
            return result->completed;
        });
    }

    // Cleanup
    {
        std::lock_guard<std::mutex> lock(pending_mutex_);
        pending_orders_.erase(cl_ord_id);
    }

    if (!result->completed) {
        return -2;  // Timeout
    }

    if (out) {
        strncpy(out->order_id, cl_ord_id.c_str(), sizeof(out->order_id) - 1);
        strncpy(out->symbol, symbol, sizeof(out->symbol) - 1);
        out->price = price;
        out->size = size;
        out->filled = result->fill.size;
        out->avg_price = result->fill.price;
    }

    return result->error_code;
}

int BinanceFixAdapter::cancel_order(const char* order_id) {
    if (!fix_client_ || !fix_client_->is_connected()) {
        return -1;
    }

    // Note: FIX cancel requires symbol and side, but our interface only has order_id
    // For now, return not implemented
    (void)order_id;
    log_warn("binance_fix", "cancel", "Cancel by order_id only not fully supported in FIX");
    return -1;
}

int BinanceFixAdapter::get_open_orders(venue_order_t* out, size_t max, size_t* n_out) {
    // FIX doesn't have a query for open orders, would need to use REST
    (void)out;
    (void)max;
    if (n_out) *n_out = 0;
    return 0;
}

int BinanceFixAdapter::get_balances(venue_balance_t* out, size_t max, size_t* n_out) {
    // FIX doesn't support balance queries, use REST
    if (n_out) *n_out = 0;

    try {
        uint64_t ts = static_cast<uint64_t>(
            std::chrono::duration_cast<std::chrono::milliseconds>(
                std::chrono::system_clock::now().time_since_epoch()).count());

        std::string query = "timestamp=" + std::to_string(ts);
        std::string signature = auth::hmac_sha256_hex(api_secret_, query);
        query += "&signature=" + signature;

        std::string url = rest_url_ + "/api/v3/account?" + query;
        std::vector<std::string> headers = {"X-MBX-APIKEY: " + api_key_};

        HttpResponse response;
        if (http_get(url, headers, response) != 0 || response.status != params::http::STATUS_OK) {
            return -1;
        }

        auto& parser = fast_json::get_dom_parser();
        simdjson::padded_string padded(response.body);
        simdjson::dom::element doc;
        if (parser.parse(padded).get(doc)) {
            return -1;
        }
        simdjson::dom::array balances;
        if (doc["balances"].get_array().get(balances)) {
            return -1;
        }

        size_t count = 0;
        for (simdjson::dom::element b : balances) {
            if (count >= max) break;

            double free = fast_json::dom_get_double_str(b, "free");
            double locked = fast_json::dom_get_double_str(b, "locked");

            if (free > 0 || locked > 0) {
                std::string_view asset_sv;
                if (!b["asset"].get_string().get(asset_sv)) {
                    strncpy(out[count].currency, asset_sv.data(), sizeof(out[count].currency) - 1);
                    out[count].currency[sizeof(out[count].currency) - 1] = '\0';
                }
                out[count].free = free;
                out[count].locked = locked;
                out[count].total = free + locked;
                count++;
            }
        }

        if (n_out) *n_out = count;
        return 0;

    } catch (const std::exception& e) {
        log_error("binance_fix", "get_balances", "Failed: %s", e.what());
        return -1;
    }
}

// =============================================================================
// Internal Helpers
// =============================================================================

std::string BinanceFixAdapter::to_binance_symbol(const char* symbol) {
    auto it = symbol_to_binance_.find(symbol);
    if (it != symbol_to_binance_.end()) {
        return it->second;
    }
    return sym_to_venue(symbol, VENUE_BINANCE);
}

char BinanceFixAdapter::to_fix_side(const char* side) {
    if (!side) return binance_fix::side::Buy;
    if (side[0] == 'B' || side[0] == 'b') return binance_fix::side::Buy;
    if (side[0] == 'S' || side[0] == 's') return binance_fix::side::Sell;
    return binance_fix::side::Buy;
}

void BinanceFixAdapter::handle_execution_report(const binance_fix::FixMessage& msg) {
    // Log execution reports
    if (msg.exec_type == binance_fix::exectype::Trade) {
        log_info("binance_fix", "fill",
                 "FILL: %.*s %c %.6f @ %.8f (cum=%.6f avg=%.8f)",
                 static_cast<int>(msg.symbol.size()), msg.symbol.data(),
                 msg.side, msg.last_qty, msg.last_px,
                 msg.cum_qty, msg.avg_px);
    } else if (msg.exec_type == binance_fix::exectype::Rejected) {
        log_warn("binance_fix", "reject",
                 "REJECTED: %.*s reason=%d text=%.*s",
                 static_cast<int>(msg.cl_ord_id.size()), msg.cl_ord_id.data(),
                 msg.ord_rej_reason,
                 static_cast<int>(msg.text.size()), msg.text.data());
    }
}

void BinanceFixAdapter::load_trading_fees() {
    try {
        uint64_t ts = static_cast<uint64_t>(
            std::chrono::duration_cast<std::chrono::milliseconds>(
                std::chrono::system_clock::now().time_since_epoch()).count());

        std::string query = "timestamp=" + std::to_string(ts);
        std::string signature = auth::hmac_sha256_hex(api_secret_, query);
        query += "&signature=" + signature;

        std::string url = rest_url_ + "/api/v3/account?" + query;
        std::vector<std::string> headers = {"X-MBX-APIKEY: " + api_key_};

        HttpResponse response;
        if (http_get(url, headers, response) == 0 && response.status == params::http::STATUS_OK) {
            auto& parser = fast_json::get_dom_parser();
            simdjson::padded_string padded(response.body);
            simdjson::dom::element doc;
            if (!parser.parse(padded).get(doc)) {
                simdjson::dom::element rates;
                if (!doc["commissionRates"].get(rates)) {
                    double taker = fast_json::dom_get_double_str(rates, "taker");
                    double maker = fast_json::dom_get_double_str(rates, "maker");
                    if (taker > 0.0) {
                        taker_fee_bps_ = taker * params::tuning::BPS_SCALE;
                    }
                    if (maker > 0.0) {
                        maker_fee_bps_ = maker * params::tuning::BPS_SCALE;
                    }
                }
            }

            log_info("binance_fix", "fees", "Loaded fees: taker=%.2f bps, maker=%.2f bps",
                     taker_fee_bps_, maker_fee_bps_);
        }
    } catch (const std::exception& e) {
        log_warn("binance_fix", "fees", "Failed to load fees: %s (using defaults)", e.what());
    }
}

std::string BinanceFixAdapter::generate_client_order_id() {
    auto now = std::chrono::system_clock::now();
    auto ns = std::chrono::duration_cast<std::chrono::nanoseconds>(
        now.time_since_epoch()).count();
    return "FIX" + std::to_string(ns);
}

const binance_fix::FixSessionStats& BinanceFixAdapter::stats() const {
    static binance_fix::FixSessionStats empty;
    return fix_client_ ? fix_client_->stats() : empty;
}

} // namespace adapter

// =============================================================================
// C API Factory
// =============================================================================

extern "C" venue_stream_t* binance_fix_stream_create(const venue_config_t* cfg) {
    auto* adapter = new adapter::BinanceFixAdapter();
    if (!adapter->init(cfg)) {
        delete adapter;
        return nullptr;
    }
    return adapter->stream();
}
