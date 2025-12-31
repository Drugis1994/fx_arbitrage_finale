#include "bybit_ws_api.h"
#include "../adapters/common/websocket/ws_client_async.h"
#include "../adapters/common/http/http_client.h"
#include "../adapters/common/auth/hmac_sha256.h"
#include "../adapters/common/parsing/fast_parser.h"
#include <nlohmann/json.hpp>
#include <simdjson.h>
#include <chrono>
#include <cmath>
#include <algorithm>
#include "utils/math_utils.h"
#include <unordered_set>

using json = nlohmann::json;
using namespace simdjson;

// Thread-local simdjson parser for hot path response parsing
static ondemand::parser& get_simdjson_parser() {
    thread_local ondemand::parser parser;
    return parser;
}

static uint64_t now_us() {
    return static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::microseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count());
}

static uint64_t now_ms() {
    return static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::system_clock::now().time_since_epoch()).count());
}

static std::string double_to_string(double val, int precision = 8) {
    char buf[32];
    int len = snprintf(buf, sizeof(buf), "%.*f", precision, val);
    // Remove trailing zeros
    while (len > 0 && buf[len - 1] == '0') --len;
    if (len > 0 && buf[len - 1] == '.') --len;
    return std::string(buf, len);
}

static int count_decimals(double step) {
    if (step <= 0.0 || step >= 1.0) return 0;
    int decimals = 0;
    while (step < 1.0 && decimals < 10) {
        step *= 10.0;
        decimals++;
    }
    return decimals;
}

// =============================================================================
// Constructor / Destructor
// =============================================================================

BybitWsApi::BybitWsApi(boost::asio::io_context& ioc,
                       const std::string& api_key,
                       const std::string& api_secret)
    : ioc_(ioc)
    , api_key_(api_key)
    , api_secret_(api_secret)
{
    // ByBit WebSocket Trade API v5 endpoint
    ws_url_ = "wss://stream.bybit.com/v5/trade";
    rest_url_ = "https://api.bybit.com";
}

BybitWsApi::~BybitWsApi() {
    disconnect();
}

// =============================================================================
// Connection Management
// =============================================================================

void BybitWsApi::connect() {
    if (connected_.load(std::memory_order_relaxed)) return;

    ws_client_ = std::make_shared<WsClientAsync>(
        ioc_,
        ws_url_,
        [this](std::string_view msg) { on_message(msg); },
        [this](std::string_view err) { on_error(err); }
    );

    ws_client_->set_ping_interval(0);  // We handle ping manually
    ws_client_->set_max_retries(0);    // Infinite retries
    ws_client_->start();
    connected_.store(true, std::memory_order_relaxed);

    // Start timeout sweeper
    start_timeout_sweeper();

    // Start keep-alive timer
    start_keepalive_timer();

    fprintf(stderr, "BybitWsApi: connecting to %s\n", ws_url_.c_str());

    // Send auth after short delay (wait for connection)
    auto auth_timer = std::make_shared<boost::asio::steady_timer>(ioc_);
    auth_timer->expires_after(std::chrono::milliseconds(500));
    auth_timer->async_wait([this, auth_timer](const boost::system::error_code& ec) {
        if (!ec && connected_.load()) {
            send_auth();
        }
    });
}

void BybitWsApi::disconnect() {
    if (!connected_.load(std::memory_order_relaxed)) return;

    // Stop timeout sweeper
    stop_timeout_sweeper();

    // Stop keep-alive timer
    stop_keepalive_timer();

    if (ws_client_) {
        ws_client_->stop();
        ws_client_.reset();
    }

    connected_.store(false, std::memory_order_relaxed);
    authenticated_.store(false, std::memory_order_relaxed);

    // Clear pending requests and call callbacks with error
    std::vector<OrderCallback> pending_cbs;
    {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        for (auto& [id, req] : pending_requests_) {
            if (req.callback) pending_cbs.push_back(req.callback);
        }
        pending_requests_.clear();
    }
    for (auto& cb : pending_cbs) {
        cb(false, R"({"error":"Disconnected"})");
    }
}

bool BybitWsApi::is_connected() const {
    return connected_.load(std::memory_order_relaxed) &&
           authenticated_.load(std::memory_order_relaxed) &&
           ws_client_ && ws_client_->is_running();
}

// =============================================================================
// Authentication
// =============================================================================

std::string BybitWsApi::sign_auth(uint64_t expires) {
    // ByBit WebSocket auth signature:
    // prehash = "GET/realtime" + expires
    // signature = HexEncode(HMAC-SHA256(prehash, secret))
    char prehash[64];
    int len = snprintf(prehash, sizeof(prehash), "GET/realtime%llu", (unsigned long long)expires);
    return auth::hmac_sha256_hex(api_secret_, std::string(prehash, len));
}

void BybitWsApi::send_auth() {
    // Expires: current time + 5 seconds (in milliseconds)
    uint64_t expires = now_ms() + 5000;
    std::string signature = sign_auth(expires);

    json auth_msg;
    auth_msg["op"] = "auth";
    auth_msg["args"] = json::array({api_key_, expires, signature});

    std::string msg = auth_msg.dump();
    fprintf(stderr, "BybitWsApi: sending auth...\n");

    ws_client_->send_async(msg, [](bool success) {
        if (!success) {
            fprintf(stderr, "BybitWsApi: auth send failed\n");
        }
    });
}

// =============================================================================
// Request/Response Handling
// =============================================================================

std::string BybitWsApi::generate_request_id() {
    uint64_t id = request_id_.fetch_add(1, std::memory_order_relaxed);
    char buf[32];
    int len = snprintf(buf, sizeof(buf), "bybit_%llu", (unsigned long long)id);
    return std::string(buf, len);
}

void BybitWsApi::send_request(const std::string& op,
                              const std::string& args_json,
                              OrderCallback cb) {
    if (!is_connected()) {
        if (cb) cb(false, R"({"error":"Not connected or not authenticated"})");
        return;
    }

    std::string req_id = generate_request_id();

    // Build request - ByBit Trade API format
    // {"reqId": "...", "header": {"X-BAPI-TIMESTAMP": ..., "X-BAPI-RECV-WINDOW": ...},
    //  "op": "order.create", "args": [...]}
    json req;
    req["reqId"] = req_id;
    req["op"] = op;
    req["args"] = json::parse(args_json);

    // Add header with timestamp and recv_window
    uint64_t ts = now_ms();
    char ts_buf[24];
    snprintf(ts_buf, sizeof(ts_buf), "%llu", (unsigned long long)ts);
    json header;
    header["X-BAPI-TIMESTAMP"] = ts_buf;
    header["X-BAPI-RECV-WINDOW"] = "5000";
    req["header"] = header;

    std::string req_str = req.dump();

    // Track request
    {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        pending_requests_[req_id] = PendingRequest{cb, now_us(), op};
    }

    orders_sent_.fetch_add(1, std::memory_order_relaxed);

    // Send via WebSocket
    ws_client_->send_async(req_str, [this, req_id, cb](bool success) {
        if (!success) {
            std::lock_guard<std::mutex> lock(pending_mtx_);
            pending_requests_.erase(req_id);
            orders_failed_.fetch_add(1, std::memory_order_relaxed);
            if (cb) cb(false, R"({"error":"Send failed"})");
        }
    });
}

void BybitWsApi::on_message(std::string_view msg) {
    // Use simdjson for fast parsing (zero-allocation via thread-local buffer)
    auto& parser = get_simdjson_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);

    ondemand::document doc;
    if (parser.iterate(buf, msg.size(), msg.size() + SIMDJSON_PADDING).get(doc) != SUCCESS) {
        fprintf(stderr, "BybitWsApi: simdjson parse error\n");
        return;
    }

    // Check for auth response
    std::string_view op_sv;
    if (doc["op"].get_string().get(op_sv) == SUCCESS) {
        if (op_sv == "auth") {
            // Check auth success: {"success": true, "op": "auth"}
            bool success = false;
            if (doc["success"].get_bool().get(success) == SUCCESS && success) {
                authenticated_.store(true, std::memory_order_relaxed);
                fprintf(stderr, "BybitWsApi: auth successful\n");
            } else {
                fprintf(stderr, "BybitWsApi: auth failed: %.*s\n",
                        static_cast<int>(msg.size()), msg.data());
            }
            return;
        }
        // pong response
        if (op_sv == "pong") {
            return;
        }
    }

    // Check for order response (has "reqId" field)
    std::string_view req_id_sv;
    if (doc["reqId"].get_string().get(req_id_sv) != SUCCESS) {
        // No reqId - could be a push notification, ignore
        return;
    }
    std::string req_id(req_id_sv);

    // Find pending request
    OrderCallback cb;
    uint64_t send_time = 0;
    {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        auto it = pending_requests_.find(req_id);
        if (it == pending_requests_.end()) return;
        cb = std::move(it->second.callback);
        send_time = it->second.send_time_us;
        pending_requests_.erase(it);
    }

    // Calculate latency
    uint64_t latency_us = now_us() - send_time;
    total_latency_us_.fetch_add(latency_us, std::memory_order_relaxed);

    // Check response code
    // ByBit format: {"reqId":"...", "retCode": 0, "retMsg":"OK", "result":{...}}
    // retCode 0 = success
    int64_t ret_code = -1;
    if (doc["retCode"].get_int64().get(ret_code) != SUCCESS) {
        ret_code = -1;
    }
    bool success = (ret_code == 0);

    if (success) {
        orders_acked_.fetch_add(1, std::memory_order_relaxed);
    } else {
        orders_failed_.fetch_add(1, std::memory_order_relaxed);
    }

    // Invoke callback (outside lock)
    if (cb) cb(success, std::string(msg));
}

void BybitWsApi::on_error(std::string_view err) {
    fprintf(stderr, "BybitWsApi: WebSocket error: %.*s\n",
            static_cast<int>(err.size()), err.data());
}

// =============================================================================
// Order Methods
// =============================================================================

void BybitWsApi::place_market_order(const std::string& symbol,
                                    const std::string& side,
                                    double quantity,
                                    OrderCallback cb) {
    // Format quantity
    double formatted_qty = format_quantity(symbol, quantity);

    // Validate
    const SymbolMeta* meta = get_symbol_meta(symbol);
    if (meta) {
        if (meta->min_qty > 0.0 && formatted_qty < meta->min_qty) {
            if (cb) cb(false, R"({"error":"quantity below minimum"})");
            return;
        }
        if (meta->max_qty > 0.0 && formatted_qty > meta->max_qty) {
            if (cb) cb(false, R"({"error":"quantity above maximum"})");
            return;
        }
    }

    int precision = (meta && meta->qty_precision > 0) ? meta->qty_precision : 8;

    // ByBit order format
    // Note: ByBit uses "Buy"/"Sell" (capitalized)
    json args = json::array({
        {
            {"category", "spot"},
            {"symbol", symbol},
            {"side", side},            // "Buy" or "Sell"
            {"orderType", "Market"},
            {"qty", double_to_string(formatted_qty, precision)}
        }
    });

    fprintf(stderr, "BybitWsApi: MARKET %s %s qty=%.8f (formatted=%.8f)\n",
            side.c_str(), symbol.c_str(), quantity, formatted_qty);

    send_request("order.create", args.dump(), cb);
}

void BybitWsApi::place_limit_order(const std::string& symbol,
                                   const std::string& side,
                                   double quantity,
                                   double price,
                                   const std::string& time_in_force,
                                   OrderCallback cb) {
    double formatted_qty = format_quantity(symbol, quantity);
    double formatted_px = format_price(symbol, price);

    const SymbolMeta* meta = get_symbol_meta(symbol);
    int qty_prec = (meta && meta->qty_precision > 0) ? meta->qty_precision : 8;
    int px_prec = (meta && meta->price_precision > 0) ? meta->price_precision : 8;

    // ByBit TIF: "GTC", "IOC", "FOK" (same as input)
    json args = json::array({
        {
            {"category", "spot"},
            {"symbol", symbol},
            {"side", side},
            {"orderType", "Limit"},
            {"qty", double_to_string(formatted_qty, qty_prec)},
            {"price", double_to_string(formatted_px, px_prec)},
            {"timeInForce", time_in_force}
        }
    });

    send_request("order.create", args.dump(), cb);
}

void BybitWsApi::cancel_order(const std::string& symbol,
                              const std::string& order_id,
                              OrderCallback cb) {
    json args = json::array({
        {
            {"category", "spot"},
            {"symbol", symbol},
            {"orderId", order_id}
        }
    });

    send_request("order.cancel", args.dump(), cb);
}

// =============================================================================
// Keep-Alive
// =============================================================================

void BybitWsApi::start_keepalive_timer() {
    keepalive_timer_ = std::make_unique<boost::asio::steady_timer>(ioc_);
    keepalive_timer_->expires_after(std::chrono::seconds(KEEPALIVE_INTERVAL_SEC));
    keepalive_timer_->async_wait([this](const boost::system::error_code& ec) {
        on_keepalive_timer(ec);
    });
}

void BybitWsApi::stop_keepalive_timer() {
    if (keepalive_timer_) {
        keepalive_timer_->cancel();
        keepalive_timer_.reset();
    }
}

void BybitWsApi::on_keepalive_timer(const boost::system::error_code& ec) {
    if (ec || !connected_.load()) return;

    // Send ping to ByBit
    if (ws_client_ && ws_client_->is_running()) {
        // ByBit expects {"op": "ping"} as JSON message
        ws_client_->send_async(R"({"op":"ping"})", [](bool) {});
    }

    // Reschedule
    if (keepalive_timer_) {
        keepalive_timer_->expires_after(std::chrono::seconds(KEEPALIVE_INTERVAL_SEC));
        keepalive_timer_->async_wait([this](const boost::system::error_code& ec2) {
            on_keepalive_timer(ec2);
        });
    }
}

// =============================================================================
// Timeout Sweeper
// =============================================================================

void BybitWsApi::start_timeout_sweeper() {
    sweeper_running_.store(true);
    sweeper_thread_ = std::thread([this]() {
        while (sweeper_running_.load()) {
            std::unique_lock<std::mutex> lock(sweeper_mtx_);
            sweeper_cv_.wait_for(lock, std::chrono::seconds(1), [this]() {
                return !sweeper_running_.load();
            });

            if (!sweeper_running_.load()) break;

            sweep_timeouts();
        }
    });
}

void BybitWsApi::stop_timeout_sweeper() {
    sweeper_running_.store(false);
    sweeper_cv_.notify_all();
    if (sweeper_thread_.joinable()) {
        sweeper_thread_.join();
    }
}

void BybitWsApi::sweep_timeouts() {
    uint64_t now = now_us();
    uint64_t timeout_us = request_timeout_ms_ * 1000;

    std::vector<std::pair<std::string, OrderCallback>> timed_out;

    {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        for (auto it = pending_requests_.begin(); it != pending_requests_.end(); ) {
            uint64_t age_us = now - it->second.send_time_us;
            if (age_us > timeout_us) {
                timed_out.emplace_back(it->first, std::move(it->second.callback));
                orders_timeout_.fetch_add(1, std::memory_order_relaxed);
                fprintf(stderr, "BybitWsApi: request %s timed out after %llu ms (op=%s)\n",
                        it->first.c_str(),
                        static_cast<unsigned long long>(age_us / 1000),
                        it->second.op.c_str());
                it = pending_requests_.erase(it);
            } else {
                ++it;
            }
        }
    }

    // Invoke callbacks outside lock
    for (auto& [req_id, cb] : timed_out) {
        if (cb) {
            cb(false, R"({"error":"Request timeout"})");
        }
    }
}

// =============================================================================
// Statistics
// =============================================================================

double BybitWsApi::avg_latency_us() const {
    uint64_t acked = orders_acked_.load(std::memory_order_relaxed);
    if (acked == 0) return 0.0;
    uint64_t total = total_latency_us_.load(std::memory_order_relaxed);
    return static_cast<double>(total) / static_cast<double>(acked);
}

// =============================================================================
// Symbol Metadata
// =============================================================================

bool BybitWsApi::load_exchange_info(const std::vector<std::string>& symbols) {
    // ByBit REST API: GET /v5/market/instruments-info?category=spot
    std::string url = rest_url_ + "/v5/market/instruments-info?category=spot";

    fprintf(stderr, "BybitWsApi: loading exchange info from %s\n", url.c_str());

    HttpResponse resp;
    if (http_get(url.c_str(), {}, resp) != 0 || resp.status != 200) {
        fprintf(stderr, "BybitWsApi: failed to load instruments (status=%ld)\n", resp.status);
        return false;
    }

    try {
        auto j = json::parse(resp.body);
        int ret_code = j["retCode"].get<int>();
        if (ret_code != 0) {
            fprintf(stderr, "BybitWsApi: instruments API error: %s\n",
                    j["retMsg"].get<std::string>().c_str());
            return false;
        }

        if (!j.contains("result") || !j["result"].contains("list")) return false;

        // Build wanted set
        std::unordered_set<std::string> wanted;
        for (const auto& sym : symbols) {
            wanted.insert(sym);
        }

        std::lock_guard<std::mutex> lock(meta_mtx_);
        size_t loaded = 0;

        for (const auto& inst : j["result"]["list"]) {
            if (!inst.contains("symbol")) continue;
            std::string symbol = inst["symbol"].get<std::string>();

            if (!wanted.empty() && wanted.find(symbol) == wanted.end()) continue;

            SymbolMeta meta;

            // lotSizeFilter
            if (inst.contains("lotSizeFilter")) {
                auto& lsf = inst["lotSizeFilter"];
                if (lsf.contains("basePrecision")) {
                    meta.qty_step = std::stod(lsf["basePrecision"].get<std::string>());
                    meta.qty_precision = count_decimals(meta.qty_step);
                }
                if (lsf.contains("minOrderQty")) {
                    meta.min_qty = std::stod(lsf["minOrderQty"].get<std::string>());
                }
                if (lsf.contains("maxOrderQty")) {
                    meta.max_qty = std::stod(lsf["maxOrderQty"].get<std::string>());
                }
            }

            // priceFilter
            if (inst.contains("priceFilter")) {
                auto& pf = inst["priceFilter"];
                if (pf.contains("tickSize")) {
                    meta.tick_size = std::stod(pf["tickSize"].get<std::string>());
                    meta.price_precision = count_decimals(meta.tick_size);
                }
            }

            symbol_meta_[symbol] = meta;
            loaded++;
        }

        fprintf(stderr, "BybitWsApi: loaded metadata for %zu instruments\n", loaded);
        return true;

    } catch (const std::exception& e) {
        fprintf(stderr, "BybitWsApi: parse error: %s\n", e.what());
        return false;
    }
}

const BybitWsApi::SymbolMeta* BybitWsApi::get_symbol_meta(const std::string& symbol) const {
    std::lock_guard<std::mutex> lock(meta_mtx_);
    auto it = symbol_meta_.find(symbol);
    if (it == symbol_meta_.end()) return nullptr;
    return &it->second;
}

double BybitWsApi::format_quantity(const std::string& symbol, double qty) const {
    std::lock_guard<std::mutex> lock(meta_mtx_);
    auto it = symbol_meta_.find(symbol);
    if (it == symbol_meta_.end()) return qty;

    const auto& meta = it->second;
    if (meta.qty_step <= 0.0) return qty;

    // Round DOWN to step
    double rounded = round_qty_down(qty, meta.qty_step);

    // Clamp
    if (meta.min_qty > 0.0 && rounded < meta.min_qty) {
        rounded = meta.min_qty;
    }
    if (meta.max_qty > 0.0 && rounded > meta.max_qty) {
        rounded = meta.max_qty;
    }

    return rounded;
}

double BybitWsApi::format_price(const std::string& symbol, double price) const {
    std::lock_guard<std::mutex> lock(meta_mtx_);
    auto it = symbol_meta_.find(symbol);
    if (it == symbol_meta_.end() || it->second.tick_size <= 0.0) return price;

    return std::round(price / it->second.tick_size) * it->second.tick_size;
}
