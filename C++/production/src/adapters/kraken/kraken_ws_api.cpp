#include "kraken_ws_api.h"
#include "../adapters/common/websocket/ws_client_async.h"
#include "../adapters/common/http/http_client.h"
#include "../adapters/common/auth/hmac_sha512.h"
#include "../adapters/common/parsing/fast_parser.h"
#include "utils/logger.h"
#include "config/params.h"
#include <nlohmann/json.hpp>
#include <simdjson.h>
#include <chrono>

using json = nlohmann::json;
using namespace simdjson;

// Thread-local simdjson parser for hot path response parsing
static ondemand::parser& get_simdjson_parser() {
    thread_local ondemand::parser parser;
    return parser;
}

static uint64_t now_us() {
    return (uint64_t)std::chrono::duration_cast<std::chrono::microseconds>(
        std::chrono::steady_clock::now().time_since_epoch()).count();
}

static uint64_t now_ms() {
    return (uint64_t)std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::system_clock::now().time_since_epoch()).count();
}

static std::string double_to_string(double val, int precision = params::buffers::DEFAULT_PRICE_PRECISION) {
    char buf[params::buffers::TEMP_FORMAT_BUFFER_SMALL];
    int len = snprintf(buf, sizeof(buf), "%.*f", precision, val);
    // Remove trailing zeros
    while (len > 0 && buf[len - 1] == '0') --len;
    if (len > 0 && buf[len - 1] == '.') --len;
    return std::string(buf, len);
}

KrakenWsApi::KrakenWsApi(boost::asio::io_context& ioc,
                         const std::string& api_key,
                         const std::string& api_secret,
                         const std::string& rest_url)
    : ioc_(ioc)
    , api_key_(api_key)
    , api_secret_(api_secret)
    , rest_url_(rest_url)
{
    // Kraken WebSocket v2 authenticated endpoint
    ws_url_ = "wss://ws-auth.kraken.com/v2";
}

KrakenWsApi::~KrakenWsApi() {
    disconnect();
}

std::string KrakenWsApi::sign_request(const std::string& uri, const std::string& nonce,
                                       const std::string& postdata) {
    return auth::kraken_sign(api_secret_, uri, nonce, postdata);
}

bool KrakenWsApi::fetch_ws_token() {
    // POST /0/private/GetWebSocketsToken
    uint64_t nonce = now_ms() * params::timing::US_PER_MS;
    char nonce_buf[params::buffers::KRAKEN_NONCE_SIZE];
    int nonce_len = snprintf(nonce_buf, sizeof(nonce_buf), "%llu", (unsigned long long)nonce);
    std::string nonce_str(nonce_buf, nonce_len);
    std::string postdata = "nonce=" + nonce_str;
    std::string uri = "/0/private/GetWebSocketsToken";

    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty()) {
        log_event("kraken_ws_api", "token_fetch_failed", "signing error");
        return false;
    }

    std::string url = rest_url_ + uri;
    std::vector<std::string> headers = {
        "API-Key: " + api_key_,
        "API-Sign: " + sig,
        "Content-Type: application/x-www-form-urlencoded"
    };

    HttpResponse resp;
    if (http_post(url.c_str(), headers, postdata, resp) != 0 || resp.status != params::http::STATUS_OK) {
        log_event("kraken_ws_api", "token_fetch_failed", "status=%ld", resp.status);
        return false;
    }

    try {
        auto j = json::parse(resp.body);
        if (j.contains("error") && !j["error"].empty()) {
            std::string err = j["error"][0].get<std::string>();
            log_event("kraken_ws_api", "token_error", "%s", err.c_str());
            return false;
        }
        if (j.contains("result") && j["result"].contains("token")) {
            std::lock_guard<std::mutex> lock(token_mtx_);
            ws_token_ = j["result"]["token"].get<std::string>();
            // Token valid for 15 minutes
            token_expire_time_ms_ = now_ms() + params::venues::kraken::TOKEN_EXPIRE_SEC * params::timing::MS_PER_SEC;
            log_event("kraken_ws_api", "token_fetched", "expires_in=%ds", params::venues::kraken::TOKEN_EXPIRE_SEC);
            return true;
        }
    } catch (const std::exception& e) {
        log_event("kraken_ws_api", "token_parse_error", "%s", e.what());
    }

    return false;
}

void KrakenWsApi::schedule_token_refresh() {
    if (!token_refresh_timer_) {
        token_refresh_timer_ = std::make_unique<boost::asio::steady_timer>(ioc_);
    }

    // Refresh 60 seconds before expiry (at TOKEN_REFRESH_MIN mark)
    token_refresh_timer_->expires_after(std::chrono::minutes(params::venues::kraken::TOKEN_REFRESH_MIN));
    token_refresh_timer_->async_wait([this](const boost::system::error_code& ec) {
        if (!ec && connected_.load()) {
            log_event("kraken_ws_api", "token_refresh", "refreshing token");
            if (fetch_ws_token()) {
                schedule_token_refresh();
            } else {
                log_event("kraken_ws_api", "token_refresh_failed", "will retry");
                // Retry after failure
                token_refresh_timer_->expires_after(std::chrono::seconds(params::venues::kraken::TOKEN_RETRY_SEC));
                token_refresh_timer_->async_wait([this](const boost::system::error_code& ec2) {
                    if (!ec2 && connected_.load()) {
                        if (fetch_ws_token()) {
                            schedule_token_refresh();
                        }
                    }
                });
            }
        }
    });
}

bool KrakenWsApi::has_valid_token() const {
    std::lock_guard<std::mutex> lock(const_cast<std::mutex&>(token_mtx_));
    return !ws_token_.empty() && (int64_t)now_ms() < token_expire_time_ms_;
}

int64_t KrakenWsApi::token_expires_in_ms() const {
    std::lock_guard<std::mutex> lock(const_cast<std::mutex&>(token_mtx_));
    if (ws_token_.empty()) return 0;
    int64_t remaining = token_expire_time_ms_ - (int64_t)now_ms();
    return remaining > 0 ? remaining : 0;
}

void KrakenWsApi::connect() {
    if (connected_.load(std::memory_order_relaxed)) return;

    // Step 1: Fetch WebSocket token
    if (!fetch_ws_token()) {
        fprintf(stderr, "KrakenWsApi: failed to fetch WebSocket token\n");
        return;
    }

    // Step 2: Connect to WebSocket
    ws_client_ = std::make_shared<WsClientAsync>(
        ioc_,
        ws_url_,
        [this](std::string_view msg) { on_message(msg); },
        [this](std::string_view err) { on_error(err); }
    );

    ws_client_->set_venue_id(venue_id_);
    ws_client_->set_ping_interval(params::venues::kraken::WS_PING_SEC);
    ws_client_->set_max_retries(params::venues::kraken::WS_API_MAX_RETRIES);  // Infinite retries
    ws_client_->start();
    connected_.store(true, std::memory_order_relaxed);
    authenticated_.store(true, std::memory_order_relaxed);  // Token-based auth, no WS handshake needed

    // Schedule token refresh
    schedule_token_refresh();

    // Enable Dead Man's Switch by default for safety
    // This ensures orders are cancelled if connection drops unexpectedly
    enable_dead_mans_switch(params::venues::kraken::DEAD_MANS_SWITCH_SEC);

    fprintf(stderr, "KrakenWsApi: connecting to %s\n", ws_url_.c_str());
}

void KrakenWsApi::disconnect() {
    if (!connected_.load(std::memory_order_relaxed)) return;

    if (token_refresh_timer_) {
        token_refresh_timer_->cancel();
    }

    // Stop Dead Man's Switch refresh
    if (cancel_after_timer_) {
        cancel_after_timer_->cancel();
    }
    cancel_after_timeout_sec_ = 0;

    if (ws_client_) {
        ws_client_->stop();
        ws_client_.reset();
    }

    connected_.store(false, std::memory_order_relaxed);
    authenticated_.store(false, std::memory_order_relaxed);

    {
        std::lock_guard<std::mutex> lock(token_mtx_);
        ws_token_.clear();
        token_expire_time_ms_ = 0;
    }
}

bool KrakenWsApi::is_connected() const {
    return connected_.load(std::memory_order_relaxed) &&
           authenticated_.load(std::memory_order_relaxed) &&
           ws_client_ && ws_client_->is_running() &&
           has_valid_token();
}

std::string KrakenWsApi::generate_request_id() {
    uint64_t id = request_id_.fetch_add(1, std::memory_order_relaxed);
    char buf[params::buffers::TIMESTAMP_BUFFER_SIZE];
    int len = snprintf(buf, sizeof(buf), "%llu", (unsigned long long)id);
    return std::string(buf, len);
}

void KrakenWsApi::send_order_request(const std::string& order_type,
                                      const std::string& symbol,
                                      const std::string& side,
                                      double quantity,
                                      double price,
                                      const std::string& time_in_force,
                                      OrderCallback cb) {
    if (!is_connected()) {
        if (cb) cb(false, "{\"error\":\"Not connected\"}");
        return;
    }

    std::string token;
    {
        std::lock_guard<std::mutex> lock(token_mtx_);
        token = ws_token_;
    }

    if (token.empty()) {
        if (cb) cb(false, "{\"error\":\"No valid token\"}");
        return;
    }

    std::string req_id = generate_request_id();

    // Build Kraken v2 add_order request
    json req;
    req["method"] = "add_order";
    req["req_id"] = std::stoull(req_id);

    json params;
    params["order_type"] = order_type;  // "limit" for IOC
    params["side"] = side;              // "buy" or "sell"
    params["order_qty"] = double_to_string(quantity);
    params["symbol"] = symbol;          // "BTC/USD" format
    params["token"] = token;

    if (price > 0.0) {
        params["limit_price"] = double_to_string(price);
    }

    if (!time_in_force.empty()) {
        params["time_in_force"] = time_in_force;  // "ioc"
    }

    req["params"] = params;
    std::string req_str = req.dump();

    // Track request
    {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        pending_requests_[req_id] = PendingRequest{cb, now_us()};
    }

    orders_sent_.fetch_add(1, std::memory_order_relaxed);

    // Send via WebSocket
    ws_client_->send_async(req_str, [this, req_id, cb](bool success) {
        if (!success) {
            std::lock_guard<std::mutex> lock(pending_mtx_);
            pending_requests_.erase(req_id);
            orders_failed_.fetch_add(1, std::memory_order_relaxed);
            if (cb) cb(false, "{\"error\":\"Send failed\"}");
        }
    });
}

void KrakenWsApi::place_ioc_order(const std::string& symbol,
                                   const std::string& side,
                                   double quantity,
                                   double price,
                                   OrderCallback cb) {
    send_order_request("limit", symbol, side, quantity, price, "ioc", cb);
}

void KrakenWsApi::place_market_order(const std::string& symbol,
                                      const std::string& side,
                                      double quantity,
                                      double aggressive_price,
                                      OrderCallback cb) {
    // Kraken doesn't have true market orders - use IOC with aggressive price
    // The caller should provide best bid (for sell) or best ask (for buy)
    place_ioc_order(symbol, side, quantity, aggressive_price, cb);
}

void KrakenWsApi::on_message(std::string_view msg) {
    // Parse response with simdjson (zero-allocation via thread-local buffer)
    auto& parser = get_simdjson_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);

    ondemand::document doc;
    if (parser.iterate(buf, msg.size(), msg.size() + SIMDJSON_PADDING).get(doc) != SUCCESS) {
        fprintf(stderr, "KrakenWsApi: simdjson parse error\n");
        return;
    }

    // Check for heartbeat or system messages
    std::string_view method_sv;
    if (doc["method"].get_string().get(method_sv) == SUCCESS) {
        if (method_sv == "heartbeat") {
            return;  // Ignore heartbeats
        }
    }

    // Extract request ID for order responses
    uint64_t req_id_num = 0;
    if (doc["req_id"].get_uint64().get(req_id_num) != SUCCESS) {
        // No req_id, might be subscription update or heartbeat
        return;
    }
    char req_buf[params::buffers::TIMESTAMP_BUFFER_SIZE];
    int req_len = snprintf(req_buf, sizeof(req_buf), "%llu", (unsigned long long)req_id_num);
    std::string req_id(req_buf, req_len);

    // Find pending request
    OrderCallback cb;
    uint64_t send_time = 0;
    {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        auto it = pending_requests_.find(req_id);
        if (it == pending_requests_.end()) return;
        cb = it->second.callback;
        send_time = it->second.send_time_us;
        pending_requests_.erase(it);
    }

    // Calculate latency
    uint64_t latency_us = now_us() - send_time;
    total_latency_us_.fetch_add(latency_us, std::memory_order_relaxed);

    // Check success field
    bool success = false;
    if (doc["success"].get_bool().get(success) != SUCCESS) {
        success = false;
    }

    if (success) {
        orders_acked_.fetch_add(1, std::memory_order_relaxed);
        if (cb) cb(true, std::string(msg));
    } else {
        orders_failed_.fetch_add(1, std::memory_order_relaxed);
        if (cb) cb(false, std::string(msg));
    }
}

void KrakenWsApi::on_error(std::string_view err) {
    fprintf(stderr, "KrakenWsApi: %.*s\n", (int)err.size(), err.data());
}

double KrakenWsApi::avg_latency_us() const {
    uint64_t acked = orders_acked_.load(std::memory_order_relaxed);
    if (acked == 0) return 0.0;
    uint64_t total = total_latency_us_.load(std::memory_order_relaxed);
    return (double)total / (double)acked;
}

// =============================================================================
// Dead Man's Switch - automatically cancels all orders if connection drops
// https://docs.kraken.com/api/docs/websocket-v2/cancel_after/
// =============================================================================

void KrakenWsApi::enable_dead_mans_switch(int timeout_sec) {
    if (timeout_sec <= 0) {
        disable_dead_mans_switch();
        return;
    }
    cancel_after_timeout_sec_ = timeout_sec;
    log_event("kraken_ws_api", "dead_mans_switch", "enabled timeout=%ds", timeout_sec);

    if (is_connected()) {
        send_cancel_after(timeout_sec);
        schedule_cancel_after_refresh();
    }
}

void KrakenWsApi::disable_dead_mans_switch() {
    if (cancel_after_timeout_sec_ == 0) return;

    cancel_after_timeout_sec_ = 0;
    if (cancel_after_timer_) {
        cancel_after_timer_->cancel();
    }

    // Send timeout=0 to disable
    if (is_connected()) {
        send_cancel_after(0);
    }
    log_event("kraken_ws_api", "dead_mans_switch", "disabled");
}

void KrakenWsApi::send_cancel_after(int timeout_sec) {
    if (!ws_client_) return;

    std::string token;
    {
        std::lock_guard<std::mutex> lock(token_mtx_);
        token = ws_token_;
    }
    if (token.empty()) return;

    std::string req_id = generate_request_id();

    // Build cancel_after request
    // {"method":"cancel_after","params":{"timeout":60,"token":"..."},"req_id":123}
    char buf[params::buffers::WS_OUTPUT_BUFFER_MEDIUM];
    int len = snprintf(buf, sizeof(buf),
        R"({"method":"cancel_after","params":{"timeout":%d,"token":"%s"},"req_id":%s})",
        timeout_sec, token.c_str(), req_id.c_str());

    ws_client_->send(std::string(buf, static_cast<size_t>(len)));
}

void KrakenWsApi::schedule_cancel_after_refresh() {
    if (cancel_after_timeout_sec_ <= 0) return;

    if (!cancel_after_timer_) {
        cancel_after_timer_ = std::make_unique<boost::asio::steady_timer>(ioc_);
    }

    // Refresh at half the timeout interval to ensure safety margin
    int refresh_sec = cancel_after_timeout_sec_ / params::venues::kraken::CANCEL_AFTER_REFRESH_DIVISOR;
    if (refresh_sec < params::venues::kraken::CANCEL_AFTER_REFRESH_MIN_SEC) {
        refresh_sec = params::venues::kraken::CANCEL_AFTER_REFRESH_MIN_SEC;
    }

    cancel_after_timer_->expires_after(std::chrono::seconds(refresh_sec));
    cancel_after_timer_->async_wait([this](const boost::system::error_code& ec) {
        if (!ec && connected_.load() && cancel_after_timeout_sec_ > 0) {
            send_cancel_after(cancel_after_timeout_sec_);
            schedule_cancel_after_refresh();
        }
    });
}
