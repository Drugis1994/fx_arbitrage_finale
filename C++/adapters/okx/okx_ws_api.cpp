#include "okx_ws_api.h"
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

OkxWsApi::OkxWsApi(boost::asio::io_context& ioc,
                   const std::string& api_key,
                   const std::string& api_secret,
                   const std::string& passphrase)
    : ioc_(ioc)
    , api_key_(api_key)
    , api_secret_(api_secret)
    , passphrase_(passphrase)
{
    // OKX WebSocket Private API endpoint (EEA region)
    ws_url_ = "wss://wseea.okx.com:8443/ws/v5/private";
    rest_url_ = "https://eea.okx.com";
}

OkxWsApi::~OkxWsApi() {
    disconnect();
}

// =============================================================================
// Connection Management
// =============================================================================

void OkxWsApi::connect() {
    if (connected_.load(std::memory_order_relaxed)) return;

    ws_client_ = std::make_shared<WsClientAsync>(
        ioc_,
        ws_url_,
        [this](std::string_view msg) { on_message(msg); },
        [this](std::string_view err) { on_error(err); }
    );

    ws_client_->set_ping_interval(0);  // We handle ping manually for OKX
    ws_client_->set_max_retries(0);    // Infinite retries
    ws_client_->start();
    connected_.store(true, std::memory_order_relaxed);

    // Start timeout sweeper
    start_timeout_sweeper();

    // Start keep-alive timer
    start_keepalive_timer();

    fprintf(stderr, "OkxWsApi: connecting to %s\n", ws_url_.c_str());

    // Start login retry loop - keeps trying until authenticated
    schedule_login_retry(0);
}

void OkxWsApi::schedule_login_retry(int attempt) {
    // Give WebSocket time to connect (longer delay for first attempt)
    int delay_ms = (attempt == 0) ? 2000 : 1000;

    auto login_timer = std::make_shared<boost::asio::steady_timer>(ioc_);
    login_timer->expires_after(std::chrono::milliseconds(delay_ms));
    login_timer->async_wait([this, login_timer, attempt](const boost::system::error_code& ec) {
        if (ec || !connected_.load()) return;

        // Already authenticated? Stop retrying
        if (authenticated_.load(std::memory_order_relaxed)) return;

        // Max 10 login attempts
        if (attempt >= 10) {
            fprintf(stderr, "OkxWsApi: login failed after %d attempts, giving up\n", attempt);
            return;
        }

        fprintf(stderr, "OkxWsApi: login attempt %d...\n", attempt + 1);
        send_login();

        // Schedule next retry in case this one fails
        schedule_login_retry(attempt + 1);
    });
}

void OkxWsApi::disconnect() {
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

bool OkxWsApi::is_connected() const {
    return connected_.load(std::memory_order_relaxed) &&
           authenticated_.load(std::memory_order_relaxed) &&
           ws_client_ && ws_client_->is_running();
}

// =============================================================================
// Authentication
// =============================================================================

std::string OkxWsApi::sign_login(const std::string& timestamp) {
    // OKX WebSocket login signature:
    // prehash = timestamp + "GET" + "/users/self/verify"
    // signature = Base64(HMAC-SHA256(prehash, secret))
    std::string prehash = timestamp + "GET" + "/users/self/verify";
    return auth::hmac_sha256_base64(api_secret_, prehash);
}

void OkxWsApi::send_login() {
    // OKX uses Unix timestamp in SECONDS (not milliseconds)
    char ts_buf[24];
    snprintf(ts_buf, sizeof(ts_buf), "%lld", (long long)std::time(nullptr));
    std::string timestamp = ts_buf;
    std::string sign = sign_login(timestamp);

    json login_msg;
    login_msg["op"] = "login";
    login_msg["args"] = json::array({
        {
            {"apiKey", api_key_},
            {"passphrase", passphrase_},
            {"timestamp", timestamp},
            {"sign", sign}
        }
    });

    std::string msg = login_msg.dump();
    fprintf(stderr, "OkxWsApi: sending login...\n");

    ws_client_->send_async(msg, [](bool success) {
        if (!success) {
            fprintf(stderr, "OkxWsApi: login send failed\n");
        }
    });
}

// =============================================================================
// Request/Response Handling
// =============================================================================

std::string OkxWsApi::generate_request_id() {
    uint64_t id = request_id_.fetch_add(1, std::memory_order_relaxed);
    char buf[32];
    int len = snprintf(buf, sizeof(buf), "okx_%llu", (unsigned long long)id);
    return std::string(buf, len);
}

void OkxWsApi::send_request(const std::string& op,
                            const std::string& args_json,
                            OrderCallback cb) {
    if (!is_connected()) {
        if (cb) cb(false, R"({"error":"Not connected or not authenticated"})");
        return;
    }

    std::string req_id = generate_request_id();

    // Build request
    json req;
    req["id"] = req_id;
    req["op"] = op;
    req["args"] = json::parse(args_json);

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

void OkxWsApi::on_message(std::string_view msg) {
    // Use simdjson for fast parsing (zero-allocation via thread-local buffer)
    auto& parser = get_simdjson_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);

    ondemand::document doc;
    if (parser.iterate(buf, msg.size(), msg.size() + SIMDJSON_PADDING).get(doc) != SUCCESS) {
        fprintf(stderr, "OkxWsApi: simdjson parse error\n");
        return;
    }

    // Check for login response
    std::string_view event_sv;
    if (doc["event"].get_string().get(event_sv) == SUCCESS) {
        if (event_sv == "login") {
            // Check login success
            std::string_view code_sv;
            if (doc["code"].get_string().get(code_sv) == SUCCESS && code_sv == "0") {
                authenticated_.store(true, std::memory_order_relaxed);
                fprintf(stderr, "OkxWsApi: login successful\n");
            } else {
                fprintf(stderr, "OkxWsApi: login failed: %.*s\n",
                        static_cast<int>(msg.size()), msg.data());
            }
            return;
        }
        if (event_sv == "error") {
            fprintf(stderr, "OkxWsApi: error event: %.*s\n",
                    static_cast<int>(msg.size()), msg.data());
            return;
        }
    }

    // Check for order response (has "id" field)
    std::string_view req_id_sv;
    if (doc["id"].get_string().get(req_id_sv) != SUCCESS) {
        // No id field - could be a push notification, ignore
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
    // OKX format: {"id":"...", "op":"...", "code":"0", "data":[...]}
    // code "0" = success, anything else = error
    std::string_view code_sv;
    bool success = false;
    if (doc["code"].get_string().get(code_sv) == SUCCESS) {
        success = (code_sv == "0");
    }

    if (success) {
        orders_acked_.fetch_add(1, std::memory_order_relaxed);
    } else {
        orders_failed_.fetch_add(1, std::memory_order_relaxed);
    }

    // Invoke callback (outside lock)
    if (cb) cb(success, std::string(msg));
}

void OkxWsApi::on_error(std::string_view err) {
    fprintf(stderr, "OkxWsApi: WebSocket error: %.*s\n",
            static_cast<int>(err.size()), err.data());
}

// =============================================================================
// Order Methods
// =============================================================================

void OkxWsApi::place_market_order(const std::string& inst_id,
                                  const std::string& side,
                                  double quantity,
                                  OrderCallback cb) {
    // Format quantity
    double formatted_qty = format_quantity(inst_id, quantity);

    // Validate
    const SymbolMeta* meta = get_symbol_meta(inst_id);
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

    // OKX order format
    json args = json::array({
        {
            {"instId", inst_id},
            {"tdMode", "cash"},        // cash = spot trading
            {"side", side},            // "buy" or "sell"
            {"ordType", "market"},
            {"sz", double_to_string(formatted_qty, precision)}
        }
    });

    fprintf(stderr, "OkxWsApi: MARKET %s %s qty=%.8f (formatted=%.8f)\n",
            side.c_str(), inst_id.c_str(), quantity, formatted_qty);

    send_request("order", args.dump(), cb);
}

void OkxWsApi::place_limit_order(const std::string& inst_id,
                                 const std::string& side,
                                 double quantity,
                                 double price,
                                 const std::string& time_in_force,
                                 OrderCallback cb) {
    double formatted_qty = format_quantity(inst_id, quantity);
    double formatted_px = format_price(inst_id, price);

    const SymbolMeta* meta = get_symbol_meta(inst_id);
    int qty_prec = (meta && meta->qty_precision > 0) ? meta->qty_precision : 8;
    int px_prec = (meta && meta->price_precision > 0) ? meta->price_precision : 8;

    // Map time_in_force to OKX format
    // OKX uses: "GTC", "IOC", "FOK" (same as input)
    json args = json::array({
        {
            {"instId", inst_id},
            {"tdMode", "cash"},
            {"side", side},
            {"ordType", "limit"},
            {"sz", double_to_string(formatted_qty, qty_prec)},
            {"px", double_to_string(formatted_px, px_prec)}
        }
    });

    // Add time-in-force if not GTC (default)
    if (time_in_force == "IOC") {
        args[0]["ordType"] = "ioc";
    } else if (time_in_force == "FOK") {
        args[0]["ordType"] = "fok";
    }

    send_request("order", args.dump(), cb);
}

void OkxWsApi::cancel_order(const std::string& inst_id,
                            const std::string& order_id,
                            OrderCallback cb) {
    json args = json::array({
        {
            {"instId", inst_id},
            {"ordId", order_id}
        }
    });

    send_request("cancel-order", args.dump(), cb);
}

// =============================================================================
// Keep-Alive
// =============================================================================

void OkxWsApi::start_keepalive_timer() {
    keepalive_timer_ = std::make_unique<boost::asio::steady_timer>(ioc_);
    keepalive_timer_->expires_after(std::chrono::seconds(KEEPALIVE_INTERVAL_SEC));
    keepalive_timer_->async_wait([this](const boost::system::error_code& ec) {
        on_keepalive_timer(ec);
    });
}

void OkxWsApi::stop_keepalive_timer() {
    if (keepalive_timer_) {
        keepalive_timer_->cancel();
        keepalive_timer_.reset();
    }
}

void OkxWsApi::on_keepalive_timer(const boost::system::error_code& ec) {
    if (ec || !connected_.load()) return;

    // Send ping to OKX
    if (ws_client_ && ws_client_->is_running()) {
        // OKX expects "ping" as a text message
        ws_client_->send_async("ping", [](bool) {});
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

void OkxWsApi::start_timeout_sweeper() {
    sweeper_running_.store(true);
    sweeper_thread_ = std::thread([this]() {
        while (sweeper_running_.load()) {
            // Sleep for 1 second between sweeps
            std::unique_lock<std::mutex> lock(sweeper_mtx_);
            sweeper_cv_.wait_for(lock, std::chrono::seconds(1), [this]() {
                return !sweeper_running_.load();
            });

            if (!sweeper_running_.load()) break;

            sweep_timeouts();
        }
    });
}

void OkxWsApi::stop_timeout_sweeper() {
    sweeper_running_.store(false);
    sweeper_cv_.notify_all();
    if (sweeper_thread_.joinable()) {
        sweeper_thread_.join();
    }
}

void OkxWsApi::sweep_timeouts() {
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
                fprintf(stderr, "OkxWsApi: request %s timed out after %llu ms (op=%s)\n",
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

double OkxWsApi::avg_latency_us() const {
    uint64_t acked = orders_acked_.load(std::memory_order_relaxed);
    if (acked == 0) return 0.0;
    uint64_t total = total_latency_us_.load(std::memory_order_relaxed);
    return static_cast<double>(total) / static_cast<double>(acked);
}

// =============================================================================
// Symbol Metadata
// =============================================================================

bool OkxWsApi::load_exchange_info(const std::vector<std::string>& symbols) {
    // OKX REST API: GET /api/v5/public/instruments?instType=SPOT
    std::string url = rest_url_ + "/api/v5/public/instruments?instType=SPOT";

    fprintf(stderr, "OkxWsApi: loading exchange info from %s\n", url.c_str());

    HttpResponse resp;
    if (http_get(url.c_str(), {}, resp) != 0 || resp.status != 200) {
        fprintf(stderr, "OkxWsApi: failed to load instruments (status=%ld)\n", resp.status);
        return false;
    }

    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") {
            fprintf(stderr, "OkxWsApi: instruments API error: %s\n",
                    j["msg"].get<std::string>().c_str());
            return false;
        }

        if (!j.contains("data")) return false;

        // Build wanted set
        std::unordered_set<std::string> wanted;
        for (const auto& sym : symbols) {
            wanted.insert(sym);
        }

        std::lock_guard<std::mutex> lock(meta_mtx_);
        size_t loaded = 0;

        for (const auto& inst : j["data"]) {
            if (!inst.contains("instId")) continue;
            std::string inst_id = inst["instId"].get<std::string>();

            if (!wanted.empty() && wanted.find(inst_id) == wanted.end()) continue;

            SymbolMeta meta;

            // lotSz = lot size (quantity step)
            if (inst.contains("lotSz")) {
                meta.lot_step = std::stod(inst["lotSz"].get<std::string>());
                meta.qty_precision = count_decimals(meta.lot_step);
            }

            // tickSz = tick size (price step)
            if (inst.contains("tickSz")) {
                meta.tick_size = std::stod(inst["tickSz"].get<std::string>());
                meta.price_precision = count_decimals(meta.tick_size);
            }

            // minSz = minimum order size
            if (inst.contains("minSz")) {
                meta.min_qty = std::stod(inst["minSz"].get<std::string>());
            }

            // maxSz is not directly provided, leave as 0 (no max)

            symbol_meta_[inst_id] = meta;
            loaded++;
        }

        fprintf(stderr, "OkxWsApi: loaded metadata for %zu instruments\n", loaded);
        return true;

    } catch (const std::exception& e) {
        fprintf(stderr, "OkxWsApi: parse error: %s\n", e.what());
        return false;
    }
}

const OkxWsApi::SymbolMeta* OkxWsApi::get_symbol_meta(const std::string& inst_id) const {
    std::lock_guard<std::mutex> lock(meta_mtx_);
    auto it = symbol_meta_.find(inst_id);
    if (it == symbol_meta_.end()) return nullptr;
    return &it->second;
}

double OkxWsApi::format_quantity(const std::string& inst_id, double qty) const {
    std::lock_guard<std::mutex> lock(meta_mtx_);
    auto it = symbol_meta_.find(inst_id);
    if (it == symbol_meta_.end()) return qty;

    const auto& meta = it->second;
    if (meta.lot_step <= 0.0) return qty;

    // Round DOWN to lot step
    double rounded = round_qty_down(qty, meta.lot_step);

    // Clamp to min
    if (meta.min_qty > 0.0 && rounded < meta.min_qty) {
        rounded = meta.min_qty;
    }
    if (meta.max_qty > 0.0 && rounded > meta.max_qty) {
        rounded = meta.max_qty;
    }

    return rounded;
}

double OkxWsApi::format_price(const std::string& inst_id, double price) const {
    std::lock_guard<std::mutex> lock(meta_mtx_);
    auto it = symbol_meta_.find(inst_id);
    if (it == symbol_meta_.end() || it->second.tick_size <= 0.0) return price;

    // Round to tick size
    return std::round(price / it->second.tick_size) * it->second.tick_size;
}
