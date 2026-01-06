#include "binance_ws_api.h"
#include "../adapters/common/websocket/ws_client_async.h"
#include "../adapters/common/http/http_client.h"
#include "../adapters/common/parsing/fast_format.h"
#include "../adapters/common/parsing/fast_parser.h"
#include "config/params.h"
#include <nlohmann/json.hpp>
#include <simdjson.h>
#include <chrono>
#include <cmath>
#include <algorithm>
#include "utils/math_utils.h"
#include <unordered_set>
#include <cctype>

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

BinanceWsApi::BinanceWsApi(boost::asio::io_context& ioc,
                           const std::string& api_key,
                           const std::string& api_secret,
                           const std::string& ed25519_private_key)
    : ioc_(ioc)
    , api_key_(api_key)
    , api_secret_(api_secret)
{
    // Binance WebSocket API endpoints
    ws_url_ = "wss://ws-api.binance.com/ws-api/v3";
    rest_url_ = "https://api.binance.com";

    // Initialize ultra-fast HMAC signer with IPAD/OPAD pre-computation
    if (!api_secret.empty()) {
        hmac_signer_.init(api_secret);
        hmac_signer_.warmup();  // Pre-heat caches
    }

    // Initialize Ed25519 signer if key provided (even faster than HMAC)
    if (!ed25519_private_key.empty()) {
        set_ed25519_key(ed25519_private_key);
    }
}

void BinanceWsApi::set_ed25519_key(const std::string& pem_private_key) {
    if (pem_private_key.empty()) {
        ed25519_signer_.reset();
        return;
    }
    ed25519_signer_ = std::make_unique<auth::Ed25519Signer>(pem_private_key);
    if (ed25519_signer_->is_valid()) {
        fprintf(stderr, "BinanceWsApi: Ed25519 signing enabled (faster than HMAC-SHA256)\n");
    } else {
        fprintf(stderr, "BinanceWsApi: Invalid Ed25519 key, falling back to HMAC-SHA256\n");
        ed25519_signer_.reset();
    }
}

BinanceWsApi::~BinanceWsApi() {
    disconnect();
}

void BinanceWsApi::connect() {
    if (connected_.load(std::memory_order_relaxed)) return;

    ws_client_ = std::make_shared<WsClientAsync>(
        ioc_,
        ws_url_,
        [this](std::string_view msg) { on_message(msg); },
        [this](std::string_view err) { on_error(err); }
    );

    ws_client_->set_venue_id(venue_id_);
    ws_client_->set_ping_interval(params::venues::binance::WS_PING_SEC);
    ws_client_->set_max_retries(params::venues::binance::WS_API_MAX_RETRIES);
    ws_client_->start();
    connected_.store(true, std::memory_order_relaxed);

    fprintf(stderr, "🔌 BinanceWsApi: connecting to %s\n", ws_url_.c_str());
}

void BinanceWsApi::disconnect() {
    if (!connected_.load(std::memory_order_relaxed)) return;

    if (ws_client_) {
        ws_client_->stop();
        ws_client_.reset();
    }
    connected_.store(false, std::memory_order_relaxed);
}

bool BinanceWsApi::is_connected() const {
    return connected_.load(std::memory_order_relaxed) &&
           ws_client_ && ws_client_->is_running();
}

std::string BinanceWsApi::generate_request_id() {
    uint64_t id = request_id_.fetch_add(1, std::memory_order_relaxed);
    char buf[params::buffers::TEMP_FORMAT_BUFFER_SMALL];
    int len = snprintf(buf, sizeof(buf), "req_%llu", (unsigned long long)id);
    return std::string(buf, len);
}

std::string BinanceWsApi::sign_request(const std::string& params, uint64_t timestamp) {
    // Build query string for signing
    char ts_buf[params::buffers::TEMP_FORMAT_BUFFER_SMALL];
    int ts_len = snprintf(ts_buf, sizeof(ts_buf), "timestamp=%llu", (unsigned long long)timestamp);
    std::string to_sign = params;
    if (!to_sign.empty()) to_sign += "&";
    to_sign.append(ts_buf, ts_len);
    // Use ultra-fast HMAC with IPAD/OPAD pre-computation (~70ns vs ~500ns)
    return std::string(hmac_signer_.sign_hex(to_sign));
}

void BinanceWsApi::send_request(const std::string& method,
                                const std::string& params_json,
                                bool needs_signature,
                                OrderCallback cb) {
    if (!is_connected()) {
        if (cb) cb(false, "Not connected");
        return;
    }

    std::string req_id = generate_request_id();
    uint64_t ts = now_ms();

    // Build request JSON
    json req;
    req["id"] = req_id;
    req["method"] = method;

    // Parse params and add signature if needed
    json params = params_json.empty() ? json::object() : json::parse(params_json);
    params["apiKey"] = api_key_;
    params["timestamp"] = ts;

    if (needs_signature) {
        // Build signature string from params
        std::string sig_str;
        char num_buf[params::buffers::TEMP_FORMAT_BUFFER_SMALL];
        for (auto& [key, val] : params.items()) {
            if (!sig_str.empty()) sig_str += "&";
            if (val.is_string()) {
                sig_str += key + "=" + val.get<std::string>();
            } else if (val.is_number_integer()) {
                int len = snprintf(num_buf, sizeof(num_buf), "%lld", (long long)val.get<int64_t>());
                sig_str += key + "=";
                sig_str.append(num_buf, len);
            } else if (val.is_number_float()) {
                sig_str += key + "=" + double_to_string(val.get<double>());
            }
        }
        // Use Ed25519 if available (fastest), otherwise use ultra-fast HMAC
        std::string signature;
        if (ed25519_signer_ && ed25519_signer_->is_valid()) {
            signature = ed25519_signer_->sign(sig_str);
        } else {
            signature = std::string(hmac_signer_.sign_hex(sig_str));
        }
        params["signature"] = signature;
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
            if (cb) cb(false, "Send failed");
        }
    });
}

void BinanceWsApi::on_message(std::string_view msg) {
    // Use simdjson for fast hot-path parsing (zero-allocation via thread-local buffer)
    auto& parser = get_simdjson_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);

    ondemand::document doc;
    if (parser.iterate(buf, msg.size(), msg.size() + SIMDJSON_PADDING).get(doc) != SUCCESS) {
        fprintf(stderr, "BinanceWsApi: simdjson parse error\n");
        return;
    }

    // Extract request ID
    std::string_view req_id_sv;
    if (doc["id"].get_string().get(req_id_sv) != SUCCESS) {
        return;  // No id field, not a response we're tracking
    }
    std::string req_id(req_id_sv);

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

    // Check for error - if "error" field exists, it's an error response
    ondemand::value error_val;
    if (doc["error"].get(error_val) == SUCCESS) {
        orders_failed_.fetch_add(1, std::memory_order_relaxed);
        if (cb) cb(false, std::string(msg));
        return;
    }

    // Success
    orders_acked_.fetch_add(1, std::memory_order_relaxed);
    if (cb) cb(true, std::string(msg));
}

void BinanceWsApi::on_error(std::string_view err) {
    fprintf(stderr, "BinanceWsApi: %.*s\n", (int)err.size(), err.data());
}

double BinanceWsApi::avg_latency_us() const {
    uint64_t acked = orders_acked_.load(std::memory_order_relaxed);
    if (acked == 0) return 0.0;
    uint64_t total = total_latency_us_.load(std::memory_order_relaxed);
    return (double)total / (double)acked;
}

// Order methods

void BinanceWsApi::place_market_order(const std::string& symbol,
                                      const std::string& side,
                                      double quantity,
                                      OrderCallback cb) {
    // Format quantity according to MARKET_LOT_SIZE filter (or LOT_SIZE as fallback)
    double formatted_qty = format_quantity(symbol, quantity);

    // Check if quantity is valid after formatting using MARKET_LOT_SIZE if available
    const SymbolMeta* meta = get_symbol_meta(symbol);
    if (meta) {
        double min_q = (meta->market_min_qty > 0.0) ? meta->market_min_qty : meta->min_qty;
        double max_q = (meta->market_max_qty > 0.0) ? meta->market_max_qty : meta->max_qty;

        if (min_q > 0.0 && formatted_qty < min_q) {
            if (cb) cb(false, "{\"error\":\"quantity below MARKET_LOT_SIZE minimum\"}");
            return;
        }
        if (max_q > 0.0 && formatted_qty > max_q) {
            if (cb) cb(false, "{\"error\":\"quantity above MARKET_LOT_SIZE maximum\"}");
            return;
        }
    }

    json params;
    params["symbol"] = symbol;
    params["side"] = side;
    params["type"] = "MARKET";

    // Use appropriate precision
    int precision = (meta && meta->qty_precision > 0)
                        ? meta->qty_precision
                        : params::buffers::DEFAULT_QTY_PRECISION;
    params["quantity"] = double_to_string(formatted_qty, precision);

    fprintf(stderr, "BinanceWsApi: MARKET %s %s qty=%.8f (formatted=%.8f, precision=%d)\n",
            side.c_str(), symbol.c_str(), quantity, formatted_qty, precision);

    send_request("order.place", params.dump(), true, cb);
}

// =============================================================================
// Symbol Metadata & LOT_SIZE Validation
// =============================================================================

static int count_decimals(double step) {
    if (step <= 0.0 || step >= 1.0) return 0;
    int decimals = 0;
    while (step < 1.0 && decimals < params::buffers::MAX_DECIMAL_ITERATIONS) {
        step *= 10.0;
        decimals++;
    }
    return decimals;
}

bool BinanceWsApi::load_exchange_info(const std::vector<std::string>& symbols) {
    std::string url = rest_url_ + "/api/v3/exchangeInfo";

    fprintf(stderr, "BinanceWsApi: starting HTTP request for exchangeInfo...\n");
    auto start = std::chrono::steady_clock::now();

    HttpResponse resp;
    if (http_get(url.c_str(), {}, resp) != 0 || resp.status != params::http::STATUS_OK) {
        auto elapsed = std::chrono::duration_cast<std::chrono::milliseconds>(
            std::chrono::steady_clock::now() - start).count();
        fprintf(stderr, "BinanceWsApi: failed to load exchangeInfo (status=%ld) after %lldms\n",
                resp.status, (long long)elapsed);
        return false;
    }

    auto elapsed = std::chrono::duration_cast<std::chrono::milliseconds>(
        std::chrono::steady_clock::now() - start).count();
    fprintf(stderr, "BinanceWsApi: HTTP request completed in %lldms\n", (long long)elapsed);

    try {
        auto j = json::parse(resp.body);
        if (!j.contains("symbols")) {
            fprintf(stderr, "BinanceWsApi: exchangeInfo missing 'symbols'\n");
            return false;
        }

        // Build set of wanted symbols (uppercase, no slash)
        std::unordered_set<std::string> wanted;
        for (const auto& sym : symbols) {
            std::string upper;
            for (char c : sym) {
                if (c != '/') upper += (char)std::toupper(c);
            }
            wanted.insert(upper);
        }

        std::lock_guard<std::mutex> lock(meta_mtx_);
        size_t loaded = 0;

        for (const auto& sym_info : j["symbols"]) {
            if (!sym_info.contains("symbol")) continue;
            std::string sym = sym_info["symbol"].get<std::string>();

            // If specific symbols requested, filter
            if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

            SymbolMeta meta;

            // Parse filters
            if (sym_info.contains("filters")) {
                for (const auto& f : sym_info["filters"]) {
                    if (!f.contains("filterType")) continue;
                    std::string ft = f["filterType"].get<std::string>();

                    if (ft == "LOT_SIZE") {
                        meta.min_qty = std::stod(f["minQty"].get<std::string>());
                        meta.max_qty = std::stod(f["maxQty"].get<std::string>());
                        meta.step_size = std::stod(f["stepSize"].get<std::string>());
                        meta.qty_precision = count_decimals(meta.step_size);
                    } else if (ft == "MARKET_LOT_SIZE") {
                        meta.market_min_qty = std::stod(f["minQty"].get<std::string>());
                        meta.market_max_qty = std::stod(f["maxQty"].get<std::string>());
                        meta.market_step_size = std::stod(f["stepSize"].get<std::string>());
                    } else if (ft == "PRICE_FILTER") {
                        meta.price_tick = std::stod(f["tickSize"].get<std::string>());
                        meta.price_precision = count_decimals(meta.price_tick);
                    } else if (ft == "NOTIONAL" || ft == "MIN_NOTIONAL") {
                        if (f.contains("minNotional")) {
                            meta.min_notional = std::stod(f["minNotional"].get<std::string>());
                        }
                    }
                }
            }

            symbol_meta_[sym] = meta;
            loaded++;
        }

        fprintf(stderr, "BinanceWsApi: loaded metadata for %zu symbols\n", loaded);
        return true;

    } catch (const std::exception& e) {
        fprintf(stderr, "BinanceWsApi: exchangeInfo parse error: %s\n", e.what());
        return false;
    }
}

const BinanceWsApi::SymbolMeta* BinanceWsApi::get_symbol_meta(const std::string& symbol) const {
    std::lock_guard<std::mutex> lock(meta_mtx_);
    auto it = symbol_meta_.find(symbol);
    if (it == symbol_meta_.end()) return nullptr;
    return &it->second;
}

double BinanceWsApi::format_quantity(const std::string& symbol, double qty) const {
    std::lock_guard<std::mutex> lock(meta_mtx_);
    auto it = symbol_meta_.find(symbol);
    if (it == symbol_meta_.end()) {
        return qty; // No metadata, return as-is
    }

    const auto& meta = it->second;

    // For market orders, use MARKET_LOT_SIZE if available, otherwise LOT_SIZE
    double step = (meta.market_step_size > 0.0) ? meta.market_step_size : meta.step_size;
    double min_q = (meta.market_min_qty > 0.0) ? meta.market_min_qty : meta.min_qty;
    double max_q = (meta.market_max_qty > 0.0) ? meta.market_max_qty : meta.max_qty;

    if (step <= 0.0) return qty;

    // Round DOWN to step size
    double rounded = round_qty_down(qty, step);

    // Clamp to min/max
    if (min_q > 0.0 && rounded < min_q) {
        rounded = min_q;
    }
    if (max_q > 0.0 && rounded > max_q) {
        rounded = max_q;
    }

    return rounded;
}

double BinanceWsApi::format_price(const std::string& symbol, double price) const {
    std::lock_guard<std::mutex> lock(meta_mtx_);
    auto it = symbol_meta_.find(symbol);
    if (it == symbol_meta_.end() || it->second.price_tick <= 0.0) {
        return price; // No metadata, return as-is
    }

    const auto& meta = it->second;

    // Round to tick size
    return std::round(price / meta.price_tick) * meta.price_tick;
}
