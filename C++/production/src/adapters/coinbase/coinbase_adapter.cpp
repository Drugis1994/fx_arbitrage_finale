// coinbase_adapter.cpp - Coinbase adapter implementation
// Split files: coinbase_exchange_info.cpp, coinbase_adapter_trading.cpp
// CDP Advanced Trade API only

#include "coinbase_adapter.h"
#include "base_adapter_impl.h"
#include "http/http_client.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "parsing/json_helpers.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "order_event_bus.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "core/config/params.h"
#include "./coinbase_ws_input.h"
#include "./coinbase_ws_output.h"
#include <nlohmann/json.hpp>
#include <random>
#include <unordered_set>

using json = nlohmann::json;

namespace adapter {

// Coinbase CDP requires HTTP/1.1 (HTTP/2 causes ALPN negotiation issues)
static const HttpOptions kCoinbaseHttpOpts = {
    .connect_timeout_ms = params::venues::coinbase::CONNECT_TIMEOUT_MS,
    .request_timeout_ms = params::venues::coinbase::REQUEST_TIMEOUT_MS,
    .verify_tls = true,
    .verbose = false,
    .force_http11 = true          // Critical: Coinbase CDP needs HTTP/1.1
};

// =============================================================================
// C Interface Trampolines
// =============================================================================
DEFINE_ADAPTER_TRAMPOLINES(CoinbaseAdapter, coinbase)

// Thread-local DOM parser: Use fast_json::get_dom_parser() from fast_parser.h

// =============================================================================
// Helper Functions
// =============================================================================

static std::string generate_nonce() {
    static constexpr char kHexChars[] = "0123456789abcdef";
    std::random_device rd;
    std::mt19937 gen(rd());
    constexpr size_t kHexCharsLen = sizeof(kHexChars) - 1;
    std::uniform_int_distribution<size_t> dis(0, kHexCharsLen - 1);
    constexpr size_t kNonceLen = params::buffers::UUID_HEX_LENGTH;
    char buf[params::buffers::UUID_BUFFER_SIZE];
    for (size_t i = 0; i < kNonceLen; ++i) {
        buf[i] = kHexChars[dis(gen)];
    }
    buf[kNonceLen] = '\0';
    return std::string(buf, kNonceLen);
}

static bool url_matches_prefix(const std::string& url, const char* expected_prefix) {
    return !url.empty() && url.rfind(expected_prefix, 0) == 0;
}

static bool parse_json_double_field(const json& obj, const char* key, double* out) {
    if (!obj.contains(key)) return false;
    const auto& val = obj.at(key);
    try {
        if (val.is_string()) {
            *out = std::stod(val.get<std::string>());
            return true;
        }
        if (val.is_number_float() || val.is_number_integer()) {
            *out = val.get<double>();
            return true;
        }
    } catch (...) {
        return false;
    }
    return false;
}

bool CoinbaseAdapter::check_sequence(std::string_view channel, int64_t seq) {
    if (seq < 0) return true;
    std::string key(channel);
    bool gap = false;
    {
        std::lock_guard<std::mutex> lock(seq_mtx_);
        auto it = seq_last_.find(key);
        if (it == seq_last_.end()) {
            seq_last_.emplace(std::move(key), seq);
            return true;
        }
        if (it->second >= 0 && seq != it->second + 1) {
            gap = true;
        }
        it->second = seq;
    }
    if (gap) {
        log_warn("coinbase", "seq_gap", "channel=%.*s seq=%lld",
                 (int)channel.size(), channel.data(),
                 (long long)seq);
        if (channel == "level2" || channel == "l2_data") {
            request_book_resync("coinbase_seq_gap");
        }
        return false;
    }
    return true;
}

// =============================================================================
// Destructor
// =============================================================================

CoinbaseAdapter::~CoinbaseAdapter() {
    stop_rest_order_worker();
    stop_user_ws();
    if (ec_key_) {
        EVP_PKEY_free(ec_key_);
        ec_key_ = nullptr;
    }
}

// =============================================================================
// Extra State Initialization
// =============================================================================

void CoinbaseAdapter::init_extra_state(const venue_config_t* cfg) {
    (void)cfg;
    constexpr const char* kCdpRest = "https://api.coinbase.com";
    constexpr const char* kCdpWs = "wss://advanced-trade-ws.coinbase.com";
    constexpr const char* kCdpWsUser = "wss://advanced-trade-ws-user.coinbase.com";

    auto apply_urls = [&](const char* rest, const char* ws, const char* mode) {
        bool rest_mismatch = !url_matches_prefix(state_.rest_url, rest);
        bool ws_mismatch = !url_matches_prefix(state_.ws_url, ws);
        if (rest_mismatch || ws_mismatch) {
            log_event("coinbase", "url_override", "mode=%s rest=%s ws=%s", mode, rest, ws);
        }
        state_.rest_url = rest;
        state_.ws_url = ws;
    };

    // CDP-only: enforce Advanced Trade endpoints
    apply_urls(kCdpRest, kCdpWs, "CDP");
    ws_user_url_ = kCdpWsUser;

    if (!state_.api_key.empty() &&
        state_.api_key.rfind("organizations/", 0) != 0) {
        log_warn("coinbase", "cdp_key_format", "API key is not CDP format (organizations/...)");
    }

    // Parse EC private key for authenticated endpoints
    if (!state_.api_secret.empty()) {
        fprintf(stderr, "⚙️  Coinbase: Parsing EC key (len=%zu)...\n", state_.api_secret.length());
        fflush(stderr);
        ec_key_ = auth::parse_ec_private_key(state_.api_secret);
        if (ec_key_) {
            fprintf(stderr, "✓ Coinbase: EC key parsed successfully\n");
            fflush(stderr);
            log_event("coinbase", "cdp_init", "EC key parsed successfully");
        } else {
            fprintf(stderr, "✗ Coinbase: Failed to parse EC key\n");
            fflush(stderr);
            log_event("coinbase", "cdp_init_error", "Failed to parse EC key");
        }
    } else if (!state_.api_key.empty()) {
        fprintf(stderr, "✗ Coinbase: EC key is empty (api_secret not set)\n");
        fflush(stderr);
        log_event("coinbase", "cdp_init_error", "Missing EC private key");
    }
    log_event("coinbase", "mode", "CDP Advanced Trade API");
}

void CoinbaseAdapter::configure_ws_client(WsClientAsync& client) {
    // Coinbase unauth WS messages are limited to 8/sec per IP
    client.set_sub_delay_ms(params::network::COINBASE_SUB_DELAY_MS);
}

int CoinbaseAdapter::connect_impl(const char** symbols, size_t n_symbols, int channels) {
    int rc = BaseAdapter<CoinbaseAdapter>::connect_impl(symbols, n_symbols, channels);
    if (rc != 0) return rc;

    if (ec_key_) {
        start_rest_order_worker();
    }

    if ((channels & CHANNEL_ORDERS) == 0) {
        log_event("coinbase", "user_ws_skip", "CHANNEL_ORDERS not set");
        return rc;
    }
    if (state_.api_key.empty() || !ec_key_) {
        log_event("coinbase", "user_ws_skip", "missing CDP credentials");
        return rc;
    }

    std::vector<std::string> sym_list;
    sym_list.reserve(n_symbols);
    for (size_t i = 0; i < n_symbols; ++i) {
        sym_list.push_back(symbols[i]);
    }

    start_user_ws(sym_list);
    return rc;
}

void CoinbaseAdapter::on_disconnect() {
    stop_user_ws();
    stop_rest_order_worker();
}

// =============================================================================
// JWT Creation for CDP
// =============================================================================

std::string CoinbaseAdapter::create_jwt(const std::string& method, const std::string& path) {
    if (!ec_key_) return "";
    return auth::create_cdp_jwt(ec_key_, state_.api_key, state_.rest_url, method, path);
}

// =============================================================================
// WebSocket URL & Subscribe Payload
// =============================================================================

std::string CoinbaseAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    std::vector<std::string> product_ids;
    for (const auto& sym : symbols) {
        product_ids.push_back(symbol_to_venue(sym));
    }

    const size_t kMaxProductsPerMsg = params::buffers::COINBASE_BATCH_SIZE;
    std::vector<std::vector<std::string>> chunks;
    for (size_t i = 0; i < product_ids.size(); i += kMaxProductsPerMsg) {
        size_t end = i + kMaxProductsPerMsg;
        if (end > product_ids.size()) end = product_ids.size();
        chunks.emplace_back(product_ids.begin() + i, product_ids.begin() + end);
    }

    // CDP Advanced Trade subscription - need multiple subscribe messages
    // First: heartbeats channel (REQUIRED to keep connection alive!)
    auto make_sub = [&](const char* channel, const std::vector<std::string>& ids) {
        json sub;
        sub["type"] = "subscribe";
        sub["product_ids"] = ids;
        sub["channel"] = channel;
        std::string jwt = create_jwt("", "");
        if (!jwt.empty()) {
            sub["jwt"] = jwt;
        }
        return sub.dump();
    };

    std::vector<std::string> messages;
    for (const auto& ids : chunks) {
        messages.push_back(make_sub("heartbeats", ids));
        if (channels & CHANNEL_QUOTES) messages.push_back(make_sub("ticker", ids));
        if (channels & CHANNEL_TRADES) messages.push_back(make_sub("market_trades", ids));
        if (channels & CHANNEL_DEPTH) messages.push_back(make_sub("l2_data", ids));
    }

    std::string result;
    for (size_t i = 0; i < messages.size(); ++i) {
        if (i > 0) result += '\n';
        result += messages[i];
    }
    return result;
}

std::string CoinbaseAdapter::build_user_subscribe_payload(const std::vector<std::string>& symbols) {
    std::string jwt = create_jwt("", "");
    if (jwt.empty()) {
        log_event("coinbase", "user_ws_jwt_failed", "empty JWT");
        return "";
    }

    std::vector<std::string> product_ids;
    product_ids.reserve(symbols.size());
    for (const auto& sym : symbols) {
        product_ids.push_back(symbol_to_venue(sym));
    }

    json hb;
    hb["type"] = "subscribe";
    hb["channel"] = "heartbeats";
    hb["jwt"] = jwt;

    json user;
    user["type"] = "subscribe";
    user["channel"] = "user";
    if (!product_ids.empty()) {
        user["product_ids"] = product_ids;
    }
    user["jwt"] = jwt;

    std::string result = hb.dump();
    result += '\n';
    result += user.dump();
    return result;
}

void CoinbaseAdapter::start_user_ws(const std::vector<std::string>& symbols) {
    CoinbaseWsOut::start(*this, symbols);
}

void CoinbaseAdapter::stop_user_ws() {
    CoinbaseWsOut::stop(*this);
}

// =============================================================================
// REST Async Order Worker
// =============================================================================

void CoinbaseAdapter::start_rest_order_worker() {
    bool expected = false;
    if (!rest_order_running_.compare_exchange_strong(expected, true, std::memory_order_acq_rel)) {
        return;
    }
    rest_order_thread_ = std::thread([this]() { rest_order_worker(); });
}

void CoinbaseAdapter::stop_rest_order_worker() {
    if (!rest_order_running_.exchange(false, std::memory_order_acq_rel)) {
        return;
    }
    rest_order_cv_.notify_all();
    if (rest_order_thread_.joinable()) {
        rest_order_thread_.join();
    }
    std::deque<RestOrderTask> dropped;
    {
        std::lock_guard<std::mutex> lock(rest_order_mtx_);
        dropped.swap(rest_order_queue_);
    }
    for (auto& task : dropped) {
        PendingAsyncOrder pending;
        bool found = false;
        {
            std::lock_guard<std::mutex> lock(pending_orders_mtx_);
            auto it = pending_orders_.find(task.client_order_id);
            if (it != pending_orders_.end()) {
                pending = std::move(it->second);
                pending_orders_.erase(it);
                found = true;
            }
        }
        if (!found || !pending.order) continue;
        pending.order->complete_time_ns = tsc_cycles();
        pending.order->error_msg = "Order queue stopped";
        async_order_status_update(pending.order, ASYNC_ORDER_REJECTED);
        if (pending.callback) {
            pending.callback(pending.order, pending.user);
        }
    }
}

CoinbaseAdapter::RestOrderResponse CoinbaseAdapter::submit_cdp_order(RestOrderType type,
                                                                     const std::string& product_id,
                                                                     const char* side, double size,
                                                                     double price,
                                                                     const std::string& client_order_id) {
    RestOrderResponse result;

    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) {
        result.error_msg = "REST not available";
        return result;
    }

    std::string path = "/api/v3/brokerage/orders";
    const char* side_str = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    auto size_sv = fast_fmt::qty(size);
    auto price_sv = fast_fmt::price(price);

    // Fast nested JSON body building
    char body_buf[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    if (type == RestOrderType::Market) {
        snprintf(body_buf, sizeof(body_buf),
            R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"market_market_ioc":{"base_size":"%.*s"}}})",
            client_order_id.c_str(), product_id.c_str(), side_str,
            (int)size_sv.size(), size_sv.data());
    } else {
        snprintf(body_buf, sizeof(body_buf),
            R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"limit_limit_ioc":{"base_size":"%.*s","limit_price":"%.*s"}}})",
            client_order_id.c_str(), product_id.c_str(), side_str,
            (int)size_sv.size(), size_sv.data(),
            (int)price_sv.size(), price_sv.data());
    }
    std::string body_str(body_buf);
    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) {
        result.error_msg = "JWT creation failed";
        return result;
    }

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts), resp)) {
        result.error_msg = "HTTP order failed";
        return result;
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) {
        result.error_msg = "order response parse failed";
        return result;
    }

    if (j->contains("error_response")) {
        auto& err = (*j)["error_response"];
        if (err.contains("message")) {
            result.error_msg = err["message"].get<std::string>();
        } else {
            result.error_msg = "order error_response";
        }
        return result;
    }

    const json* payload = nullptr;
    if (j->contains("success_response")) {
        payload = &(*j)["success_response"];
    } else if (j->contains("order")) {
        payload = &(*j)["order"];
    } else {
        payload = &(*j);
    }

    if (payload->contains("order_id")) {
        const auto& oid = (*payload)["order_id"];
        if (oid.is_string()) {
            result.order_id = oid.get<std::string>();
        } else if (oid.is_number_integer()) {
            result.order_id = std::string(fast_fmt::i64(oid.get<int64_t>()));
        }
    } else if (payload->contains("orderId")) {
        const auto& oid = (*payload)["orderId"];
        if (oid.is_string()) {
            result.order_id = oid.get<std::string>();
        } else if (oid.is_number_integer()) {
            result.order_id = std::string(fast_fmt::i64(oid.get<int64_t>()));
        }
    }

    double filled_size = 0.0;
    double avg_price = 0.0;
    double filled_value = 0.0;
    bool have_filled_size = parse_json_double_field(*payload, "filled_size", &filled_size) ||
                            parse_json_double_field(*payload, "total_filled_size", &filled_size) ||
                            parse_json_double_field(*payload, "cumulative_quantity", &filled_size);
    bool have_avg_price = parse_json_double_field(*payload, "average_filled_price", &avg_price) ||
                          parse_json_double_field(*payload, "avg_price", &avg_price) ||
                          parse_json_double_field(*payload, "average_price", &avg_price);
    bool have_filled_value = parse_json_double_field(*payload, "filled_value", &filled_value) ||
                             parse_json_double_field(*payload, "filled_notional", &filled_value);

    if (have_filled_size) {
        result.filled_size = filled_size;
    }
    if (have_avg_price) {
        result.avg_price = avg_price;
    }
    if (result.filled_size > 0.0 && result.avg_price <= 0.0 && have_filled_value) {
        result.avg_price = filled_value / result.filled_size;
    }
    result.have_fill = (result.filled_size > 0.0 && result.avg_price > 0.0);
    result.ok = true;
    return result;
}

void CoinbaseAdapter::rest_order_worker() {
    for (;;) {
        RestOrderTask task;
        {
            std::unique_lock<std::mutex> lock(rest_order_mtx_);
            rest_order_cv_.wait(lock, [this]() {
                return !rest_order_running_.load(std::memory_order_relaxed) || !rest_order_queue_.empty();
            });
            if (!rest_order_running_.load(std::memory_order_relaxed)) {
                break;
            }
            task = std::move(rest_order_queue_.front());
            rest_order_queue_.pop_front();
        }

        RestOrderResponse resp = submit_cdp_order(task.type, task.symbol, task.side.c_str(),
                                                  task.size, task.price, task.client_order_id);

        PendingAsyncOrder pending;
        bool pending_found = false;
        {
            std::lock_guard<std::mutex> lock(pending_orders_mtx_);
            auto it = pending_orders_.find(task.client_order_id);
            if (it != pending_orders_.end()) {
                if (!resp.order_id.empty()) {
                    it->second.venue_order_id = resp.order_id;
                }
                pending = it->second;
                pending_found = true;
                if (!resp.ok || resp.have_fill || !user_ws_connected_.load(std::memory_order_relaxed)) {
                    pending_orders_.erase(it);
                }
            }
        }

        if (!pending_found || !pending.order) {
            log_event("coinbase", "async_order_drop", "missing pending handle");
            continue;
        }

        if (!resp.ok) {
            pending.order->complete_time_ns = tsc_cycles();
            pending.order->error_msg = "REST order failed";
            async_order_status_update(pending.order, ASYNC_ORDER_REJECTED);
            log_event("coinbase", "async_reject", "client_id=%s err=%s",
                      task.client_order_id.c_str(), resp.error_msg.c_str());
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }

        if (resp.have_fill) {
            pending.order->complete_time_ns = tsc_cycles();
            pending.order->fill.venue_id = state_.venue_id;
            if (!resp.order_id.empty()) {
                rest_helpers::safe_strcpy(pending.order->fill.order_id, resp.order_id);
            }
            rest_helpers::safe_strcpy(pending.order->fill.symbol, pending.symbol);
            rest_helpers::safe_strcpy(pending.order->fill.side, pending.side);
            pending.order->fill.size = resp.filled_size > 0.0 ? resp.filled_size : pending.qty;
            pending.order->fill.price = resp.avg_price > 0.0 ? resp.avg_price : pending.ref_price;
            pending.order->fill.ts_local = tsc_cycles();
            async_order_status_update(pending.order, ASYNC_ORDER_FILLED);
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }

        if (!user_ws_connected_.load(std::memory_order_relaxed)) {
            pending.order->complete_time_ns = tsc_cycles();
            pending.order->error_msg = "No user WS for fill confirmation";
            async_order_status_update(pending.order, ASYNC_ORDER_REJECTED);
            log_event("coinbase", "async_reject", "client_id=%s no user ws", task.client_order_id.c_str());
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }
        // Await user WS events for final fill/cancel/reject.
    }
}

// =============================================================================
// WebSocket Message Handler (HOT PATH - simdjson DOM)
// =============================================================================

void CoinbaseAdapter::handle_ws_message(std::string_view msg) {
    CoinbaseWsIn::handle_message(*this, msg);
}

// REST Trading implementations moved to coinbase_adapter_trading.cpp
// Includes: get_balances_impl, place_market_impl, place_limit_impl, cancel_order_impl,
// get_open_orders_impl, place_ioc_impl, place_fok_impl, place_market_async_impl,
// place_ioc_async_impl, poll_async_order_impl, free_async_order_impl, update_pending_async_order

} // namespace adapter

// =============================================================================
// C Factory Function
// =============================================================================

venue_stream_t* coinbase_stream_create(const venue_config_t* cfg) {
    using namespace adapter;

    auto* stream = create_adapter_stream<CoinbaseAdapter>(cfg, "coinbase");
    WIRE_ADAPTER_INTERFACE(stream, CoinbaseAdapter, coinbase);

    return stream;
}
