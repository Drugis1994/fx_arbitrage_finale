/**
 * binance_ws_output.cpp - Binance Order WebSocket API Implementation
 *
 * Clean implementation using:
 * - WsClientAsync for async WebSocket
 * - HMAC-SHA256 for request signing
 * - OrderEventBus for fill notifications
 * - simdjson for response parsing
 */

#include "binance_ws_output.h"
#include "../common/fast_parser.h"
#include "order_event_bus_binance.h"
#include "utils/logger.h"

#include <nlohmann/json.hpp>
#include <simdjson.h>
#include <cstdio>
#include <algorithm>
#include <cctype>
#include <cstring>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {

// =============================================================================
// simdjson helpers
// =============================================================================
namespace {

inline double sj_double(ondemand::value& v) {
    auto d = v.get_double();
    if (!d.error()) return d.value_unsafe();
    auto sv = v.get_string();
    if (!sv.error()) {
        double out;
        if (fast_parse::parse_double(sv.value_unsafe(), out)) return out;
    }
    return 0.0;
}

inline int64_t sj_int64(ondemand::value& v) {
    auto i = v.get_int64();
    if (!i.error()) return i.value_unsafe();
    auto sv = v.get_string();
    if (!sv.error()) {
        int64_t out;
        if (fast_parse::parse_int64(sv.value_unsafe(), out)) return out;
    }
    return 0;
}

inline std::string_view sj_string(ondemand::value& v) {
    auto sv = v.get_string();
    return sv.error() ? std::string_view{} : sv.value_unsafe();
}

inline std::string to_upper(std::string s) {
    std::transform(s.begin(), s.end(), s.begin(), ::toupper);
    return s;
}

} // anonymous namespace

// =============================================================================
// Construction / Destruction
// =============================================================================
BinanceWsOutput::BinanceWsOutput(boost::asio::io_context& ioc)
    : ioc_(ioc)
{
}

BinanceWsOutput::~BinanceWsOutput() {
    disconnect();
}

void BinanceWsOutput::set_credentials(const std::string& key, const std::string& secret) {
    config_.api_key = key;
    config_.api_secret = secret;
}

void BinanceWsOutput::set_ed25519_key(const std::string& pem_private_key) {
    if (pem_private_key.empty()) {
        ed25519_signer_.reset();
        return;
    }
    config_.ed25519_private_key = pem_private_key;
    ed25519_signer_ = std::make_unique<auth::Ed25519Signer>(pem_private_key);
    if (ed25519_signer_->is_valid()) {
        log_info("binance_ws_output", "ed25519", "Ed25519 signing enabled (faster than HMAC)");
    } else {
        log_warn("binance_ws_output", "ed25519", "Invalid Ed25519 key, falling back to HMAC");
        ed25519_signer_.reset();
    }
}

// =============================================================================
// Connection Lifecycle
// =============================================================================
bool BinanceWsOutput::connect() {
    // Ed25519 requires only api_key, HMAC requires both key and secret
    if (config_.api_key.empty()) {
        log_error("binance_ws_output", "connect", "missing API key");
        return false;
    }

    // Initialize Ed25519 signer if key provided
    if (!config_.ed25519_private_key.empty() && !ed25519_signer_) {
        set_ed25519_key(config_.ed25519_private_key);
    }

    // Require either Ed25519 key or HMAC secret
    if (!ed25519_signer_ && config_.api_secret.empty()) {
        log_error("binance_ws_output", "connect", "missing API secret (no Ed25519 key configured)");
        return false;
    }

    log_info("binance_ws_output", "connect", "url=%s venue_id=%d signing=%s",
             config_.ws_url.c_str(), config_.venue_id,
             ed25519_signer_ ? "Ed25519" : "HMAC-SHA256");

    // Create WebSocket client
    ws_ = std::make_shared<WsClientAsync>(
        ioc_,
        config_.ws_url,
        [this](std::string_view msg) { handle_message(msg); },
        [this](std::string_view err) { handle_error(err); }
    );

    ws_->set_ping_interval(config_.ping_interval_sec);
    ws_->set_on_connect([this]() { handle_connect(); });

    // Start connection
    ws_->start();
    return true;
}

void BinanceWsOutput::disconnect() {
    if (ws_) {
        ws_->stop();
        ws_.reset();
    }
    connected_.store(false, std::memory_order_relaxed);

    // Fail all pending orders
    std::lock_guard<std::mutex> lock(pending_mtx_);
    for (auto& [req_id, pending] : pending_orders_) {
        if (pending.callback) {
            BinanceOrderResult result{};
            result.venue_id = config_.venue_id;
            result.success = false;
            result.error_msg = "WebSocket disconnected";
            result.ts_local = timer::mono_ns();
            pending.callback(result);
        }
    }
    pending_orders_.clear();

    if (cb_connect_) {
        cb_connect_(config_.venue_id, false);
    }
}

double BinanceWsOutput::avg_latency_us() const {
    uint64_t filled = orders_filled_.load(std::memory_order_relaxed);
    if (filled == 0) return 0.0;
    uint64_t total_ns = total_latency_ns_.load(std::memory_order_relaxed);
    return static_cast<double>(total_ns) / static_cast<double>(filled) / 1000.0;
}

// =============================================================================
// WebSocket Handlers
// =============================================================================
void BinanceWsOutput::handle_connect() {
    connected_.store(true, std::memory_order_relaxed);
    log_info("binance_ws_output", "connected", "venue_id=%d", config_.venue_id);

    if (cb_connect_) {
        cb_connect_(config_.venue_id, true);
    }
}

void BinanceWsOutput::handle_error(std::string_view err) {
    log_warn("binance_ws_output", "error", "%.*s", (int)err.size(), err.data());
    connected_.store(false, std::memory_order_relaxed);

    if (cb_error_) {
        std::string err_str(err);
        cb_error_(config_.venue_id, err_str.c_str());
    }
}

void BinanceWsOutput::handle_message(std::string_view msg) {
    auto& parser = fast_json::get_parser();
    padded_string padded(msg.data(), msg.size());
    auto doc_result = parser.iterate(padded);
    if (doc_result.error()) {
        log_warn("binance_ws_output", "parse_error", "invalid JSON");
        return;
    }
    auto doc = std::move(doc_result).value_unsafe();

    // Extract request ID
    auto id_field = doc["id"].get_string();
    if (id_field.error()) {
        log_debug("binance_ws_output", "message", "no id field");
        return;
    }
    std::string request_id(id_field.value_unsafe());

    // Check for error
    auto error_field = doc["error"];
    if (!error_field.error()) {
        auto err_obj = error_field.get_object();
        if (!err_obj.error()) {
            auto msg_field = err_obj.value_unsafe()["msg"].get_string();
            std::string err_msg = msg_field.error() ? "Unknown error"
                                                     : std::string(msg_field.value_unsafe());
            fail_pending_order(request_id, err_msg.c_str());
            return;
        }
    }

    // Success - parse result
    auto result_field = doc["result"].get_object();
    if (result_field.error()) {
        fail_pending_order(request_id, "Missing result field");
        return;
    }
    auto result_obj = result_field.value_unsafe();
    parse_order_response(request_id, result_obj);
}

// =============================================================================
// Request Helpers
// =============================================================================
std::string BinanceWsOutput::generate_request_id() {
    uint64_t counter = request_counter_.fetch_add(1, std::memory_order_relaxed);
    char buf[48];
    int len = snprintf(buf, sizeof(buf), "req_%d_%llu",
                       config_.venue_id, (unsigned long long)counter);
    return std::string(buf, len);
}

std::string BinanceWsOutput::sign_params(const std::string& params) {
    // Use Ed25519 if available (faster), otherwise fall back to HMAC-SHA256
    if (ed25519_signer_ && ed25519_signer_->is_valid()) {
        return ed25519_signer_->sign(params);
    }
    return auth::hmac_sha256_hex(config_.api_secret, params);
}

void BinanceWsOutput::send_request(const std::string& method,
                                    const std::string& params,
                                    const std::string& request_id,
                                    PendingOrder pending) {
    // Add timestamp and signature
    uint64_t ts = timer::wall_ms();
    char ts_buf[32];
    snprintf(ts_buf, sizeof(ts_buf), "%llu", (unsigned long long)ts);
    std::string full_params = params + "&timestamp=" + ts_buf;
    std::string signature = sign_params(full_params);

    // Build JSON request
    json req;
    req["id"] = request_id;
    req["method"] = method;

    // Parse params into JSON object
    json params_obj;
    params_obj["apiKey"] = config_.api_key;
    params_obj["timestamp"] = ts;
    params_obj["signature"] = signature;

    // Parse key=value pairs from params using pointer arithmetic
    const char* ptr = params.c_str();
    const char* end = ptr + params.size();
    while (ptr < end) {
        const char* amp = static_cast<const char*>(memchr(ptr, '&', end - ptr));
        size_t pair_len = amp ? (amp - ptr) : (end - ptr);
        const char* eq = static_cast<const char*>(memchr(ptr, '=', pair_len));
        if (eq) {
            std::string key(ptr, eq - ptr);
            std::string val(eq + 1, pair_len - (eq - ptr + 1));

            // Try to parse as number
            char* num_end;
            if (val.find('.') != std::string::npos) {
                double d = strtod(val.c_str(), &num_end);
                if (num_end == val.c_str() + val.size()) {
                    params_obj[key] = d;
                } else {
                    params_obj[key] = val;
                }
            } else {
                params_obj[key] = val;
            }
        }
        ptr += pair_len + 1;
    }
    req["params"] = params_obj;

    // Store pending order
    {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        pending_orders_[request_id] = std::move(pending);
    }

    // Send request
    std::string req_str = req.dump();
    log_debug("binance_ws_output", "send", "id=%s method=%s",
              request_id.c_str(), method.c_str());

    ws_->send(req_str);
    orders_sent_.fetch_add(1, std::memory_order_relaxed);
}

// =============================================================================
// Order Operations
// =============================================================================
std::string BinanceWsOutput::place_market_order(const char* symbol, const char* side,
                                                  double qty, OrderCallback cb) {
    if (!is_connected()) {
        if (cb) {
            BinanceOrderResult result{};
            result.venue_id = config_.venue_id;
            result.success = false;
            result.error_msg = "Not connected";
            cb(result);
        }
        return "";
    }

    std::string request_id = generate_request_id();
    std::string bn_symbol = to_upper(symbol);
    std::string bn_side = to_upper(side);

    char params[256];
    snprintf(params, sizeof(params), "symbol=%s&side=%s&type=MARKET&quantity=%.8f",
             bn_symbol.c_str(), bn_side.c_str(), qty);

    PendingOrder pending;
    pending.request_id = request_id;
    pending.symbol = bn_symbol;
    pending.side = bn_side;
    pending.callback = std::move(cb);
    pending.submit_time_ns = timer::mono_ns();

    send_request("order.place", params, request_id, std::move(pending));
    return request_id;
}

std::string BinanceWsOutput::place_limit_order(const char* symbol, const char* side,
                                                 double qty, double price,
                                                 const char* time_in_force,
                                                 OrderCallback cb) {
    if (!is_connected()) {
        if (cb) {
            BinanceOrderResult result{};
            result.venue_id = config_.venue_id;
            result.success = false;
            result.error_msg = "Not connected";
            cb(result);
        }
        return "";
    }

    std::string request_id = generate_request_id();
    std::string bn_symbol = to_upper(symbol);
    std::string bn_side = to_upper(side);
    std::string tif = time_in_force ? to_upper(time_in_force) : "GTC";

    char params[256];
    snprintf(params, sizeof(params),
             "symbol=%s&side=%s&type=LIMIT&timeInForce=%s&quantity=%.8f&price=%.8f",
             bn_symbol.c_str(), bn_side.c_str(), tif.c_str(), qty, price);

    PendingOrder pending;
    pending.request_id = request_id;
    pending.symbol = bn_symbol;
    pending.side = bn_side;
    pending.callback = std::move(cb);
    pending.submit_time_ns = timer::mono_ns();

    send_request("order.place", params, request_id, std::move(pending));
    return request_id;
}

std::string BinanceWsOutput::cancel_order(const char* symbol, const char* order_id,
                                           OrderCallback cb) {
    if (!is_connected()) {
        if (cb) {
            BinanceOrderResult result{};
            result.venue_id = config_.venue_id;
            result.success = false;
            result.error_msg = "Not connected";
            cb(result);
        }
        return "";
    }

    std::string request_id = generate_request_id();
    std::string bn_symbol = to_upper(symbol);

    char params[128];
    snprintf(params, sizeof(params), "symbol=%s&orderId=%s",
             bn_symbol.c_str(), order_id);

    PendingOrder pending;
    pending.request_id = request_id;
    pending.symbol = bn_symbol;
    pending.callback = std::move(cb);
    pending.submit_time_ns = timer::mono_ns();

    send_request("order.cancel", params, request_id, std::move(pending));
    return request_id;
}

std::string BinanceWsOutput::query_order(const char* symbol, const char* order_id,
                                          OrderCallback cb) {
    if (!is_connected()) {
        if (cb) {
            BinanceOrderResult result{};
            result.venue_id = config_.venue_id;
            result.success = false;
            result.error_msg = "Not connected";
            cb(result);
        }
        return "";
    }

    std::string request_id = generate_request_id();
    std::string bn_symbol = to_upper(symbol);

    char params[128];
    snprintf(params, sizeof(params), "symbol=%s&orderId=%s",
             bn_symbol.c_str(), order_id);

    PendingOrder pending;
    pending.request_id = request_id;
    pending.symbol = bn_symbol;
    pending.callback = std::move(cb);
    pending.submit_time_ns = timer::mono_ns();

    send_request("order.status", params, request_id, std::move(pending));
    return request_id;
}

// =============================================================================
// Response Parsing
// =============================================================================
void BinanceWsOutput::parse_order_response(const std::string& request_id,
                                            ondemand::object& result) {
    PendingOrder pending;
    {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        auto it = pending_orders_.find(request_id);
        if (it == pending_orders_.end()) {
            log_warn("binance_ws_output", "orphan_response", "id=%s", request_id.c_str());
            return;
        }
        pending = std::move(it->second);
        pending_orders_.erase(it);
    }

    uint64_t now_ns = timer::mono_ns();
    uint64_t latency_ns = now_ns - pending.submit_time_ns;

    BinanceOrderResult out{};
    out.venue_id = config_.venue_id;
    out.success = true;
    out.ts_local = now_ns;

    // Parse order ID
    auto order_id_val = result["orderId"];
    if (!order_id_val.error()) {
        snprintf(out.order_id, sizeof(out.order_id), "%lld",
                 (long long)sj_int64(order_id_val.value_unsafe()));
    }

    // Parse client order ID
    auto client_id_val = result["clientOrderId"].get_string();
    if (!client_id_val.error()) {
        fast_parse::copy_to_buffer(client_id_val.value_unsafe(),
                                   out.client_order_id, sizeof(out.client_order_id));
    }

    // Symbol and side
    fast_parse::copy_to_buffer(pending.symbol, out.symbol, sizeof(out.symbol));
    fast_parse::copy_to_buffer(pending.side, out.side, sizeof(out.side));

    // Parse status
    auto status_val = result["status"].get_string();
    if (!status_val.error()) {
        fast_parse::copy_to_buffer(status_val.value_unsafe(),
                                   out.status, sizeof(out.status));
    }

    // Parse fills
    auto exec_qty_val = result["executedQty"];
    if (!exec_qty_val.error()) {
        out.filled_qty = sj_double(exec_qty_val.value_unsafe());
    }

    auto cum_quote_val = result["cummulativeQuoteQty"];
    if (!cum_quote_val.error() && out.filled_qty > 0.0) {
        double cum_quote = sj_double(cum_quote_val.value_unsafe());
        out.avg_price = cum_quote / out.filled_qty;
    }

    // Parse timestamp
    auto transact_val = result["transactTime"];
    if (!transact_val.error()) {
        out.ts_exchange = sj_int64(transact_val.value_unsafe()) * 1000000LL;
    }

    // Parse commission from fills array
    auto fills_val = result["fills"].get_array();
    if (!fills_val.error()) {
        double total_commission = 0.0;
        std::string_view commission_asset;
        for (auto fill : fills_val.value_unsafe()) {
            auto fill_obj = fill.get_object();
            if (fill_obj.error()) continue;

            auto comm_val = fill_obj.value_unsafe()["commission"];
            if (!comm_val.error()) {
                total_commission += sj_double(comm_val.value_unsafe());
            }
            auto asset_val = fill_obj.value_unsafe()["commissionAsset"].get_string();
            if (!asset_val.error()) {
                commission_asset = asset_val.value_unsafe();
            }
        }
        out.commission = total_commission;
        if (!commission_asset.empty()) {
            fast_parse::copy_to_buffer(commission_asset,
                                       out.commission_asset, sizeof(out.commission_asset));
        }
    }

    // Update statistics
    if (out.filled_qty > 0.0) {
        orders_filled_.fetch_add(1, std::memory_order_relaxed);
        total_latency_ns_.fetch_add(latency_ns, std::memory_order_relaxed);

        // Publish to OrderEventBus
        publish_fill_event(out);
    }

    log_info("binance_ws_output", "fill", "id=%s status=%s qty=%.8f price=%.8f latency=%.2fms",
             out.order_id, out.status, out.filled_qty, out.avg_price,
             static_cast<double>(latency_ns) / 1e6);

    // Invoke callback
    if (pending.callback) {
        pending.callback(out);
    }
}

void BinanceWsOutput::fail_pending_order(const std::string& request_id, const char* error) {
    PendingOrder pending;
    {
        std::lock_guard<std::mutex> lock(pending_mtx_);
        auto it = pending_orders_.find(request_id);
        if (it == pending_orders_.end()) return;
        pending = std::move(it->second);
        pending_orders_.erase(it);
    }

    orders_failed_.fetch_add(1, std::memory_order_relaxed);

    log_warn("binance_ws_output", "order_failed", "id=%s error=%s",
             request_id.c_str(), error);

    if (pending.callback) {
        BinanceOrderResult result{};
        result.venue_id = config_.venue_id;
        result.success = false;
        result.error_msg = error;
        result.ts_local = timer::mono_ns();
        fast_parse::copy_to_buffer(pending.symbol, result.symbol, sizeof(result.symbol));
        fast_parse::copy_to_buffer(pending.side, result.side, sizeof(result.side));
        pending.callback(result);
    }

    // Publish rejection event to per-venue bus
    int8_t side_val = (strcmp(pending.side, "BUY") == 0) ? 1 : -1;
    order_bus::binance::publish_reject(pending.client_order_id, -1, pending.symbol, side_val);
}

void BinanceWsOutput::publish_fill_event(const BinanceOrderResult& result) {
    // Determine side
    std::string_view side_sv(result.side);
    int8_t side = (side_sv == "BUY") ? 1 : (side_sv == "SELL") ? -1 : 0;

    // Publish to per-venue bus based on status
    std::string_view status(result.status);
    if (status == "FILLED") {
        order_bus::binance::publish_fill(result.client_order_id, result.order_id,
                                         result.symbol, side,
                                         result.filled_qty, result.avg_price,
                                         result.commission);
    } else if (status == "PARTIALLY_FILLED") {
        order_bus::binance::publish_partial(result.client_order_id, result.order_id,
                                            result.symbol, side,
                                            result.filled_qty, result.avg_price,
                                            result.filled_qty, result.avg_price,  // last_qty, last_price
                                            0.0,  // remaining_qty not available
                                            result.commission);
    } else if (status == "CANCELED") {
        order_bus::binance::publish_canceled(result.client_order_id, result.order_id,
                                             result.symbol, side, result.filled_qty);
    } else if (status == "EXPIRED") {
        order_bus::binance::publish_expired(result.client_order_id, result.order_id,
                                            result.symbol, side, result.filled_qty, false);
    } else if (status == "REJECTED") {
        order_bus::binance::publish_reject(result.client_order_id, -1,
                                           result.symbol, side);
    } else {
        order_bus::binance::publish_ack(result.client_order_id, result.order_id,
                                        result.symbol, side);
    }
}

// =============================================================================
// Factory Functions
// =============================================================================
BinanceWsOutput* binance_ws_output_create(boost::asio::io_context& ioc) {
    return new BinanceWsOutput(ioc);
}

void binance_ws_output_destroy(BinanceWsOutput* output) {
    delete output;
}

} // namespace adapter