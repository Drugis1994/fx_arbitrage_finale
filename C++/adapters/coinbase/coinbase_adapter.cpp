// coinbase_adapter.cpp - Coinbase adapter implementation
// Refactored using BaseAdapter CRTP (~550 lines, down from 1898)
// CDP Advanced Trade API only

#include "coinbase_adapter.h"
#include "../common/base_adapter_impl.h"
#include "../common/http_client.h"
#include "../common/fast_parser.h"
#include "../common/fast_format.h"
#include "../common/json_helpers.h"
#include "../common/http_helpers.h"
#include "../common/rest_helpers.h"
#include "../common/order_event_bus.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "./coinbase_in_ws.h"
#include "./coinbase_out_ws.h"
#include <nlohmann/json.hpp>
#include <random>
#include <unordered_set>

using json = nlohmann::json;

namespace adapter {

// Coinbase CDP requires HTTP/1.1 (HTTP/2 causes ALPN negotiation issues)
static const HttpOptions kCoinbaseHttpOpts = {
    .connect_timeout_ms = 5000,   // 5s connect (Coinbase can be slow)
    .request_timeout_ms = 10000,  // 10s total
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
    std::uniform_int_distribution<uint32_t> dis(0, 15);
    char buf[33];
    for (int i = 0; i < 32; ++i) {
        buf[i] = kHexChars[dis(gen)];
    }
    buf[32] = '\0';
    return std::string(buf, 32);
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
        ec_key_ = auth::parse_ec_private_key(state_.api_secret);
        if (ec_key_) {
            log_event("coinbase", "cdp_init", "EC key parsed successfully");
        } else {
            log_event("coinbase", "cdp_init_error", "Failed to parse EC key");
        }
    } else if (!state_.api_key.empty()) {
        log_event("coinbase", "cdp_init_error", "Missing EC private key");
    }
    log_event("coinbase", "mode", "CDP Advanced Trade API");
}

void CoinbaseAdapter::configure_ws_client(WsClientAsync& client) {
    // Coinbase unauth WS messages are limited to 8/sec per IP
    client.set_sub_delay_ms(150);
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

    const size_t kMaxProductsPerMsg = 100;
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
        pending.order->complete_time_ns = timer::mono_ns();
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
    char body_buf[512];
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
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts), resp, 200)) {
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
            pending.order->complete_time_ns = timer::mono_ns();
            pending.order->error_msg = "REST order failed";
            async_order_status_update(pending.order, ASYNC_ORDER_REJECTED);
            log_event("coinbase", "async_reject", "client_id=%s err=%s",
                      task.client_order_id.c_str(), resp.error_msg.c_str());
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }

        if (resp.have_fill) {
            pending.order->complete_time_ns = timer::mono_ns();
            pending.order->fill.venue_id = state_.venue_id;
            if (!resp.order_id.empty()) {
                rest_helpers::safe_strcpy(pending.order->fill.order_id, resp.order_id);
            }
            rest_helpers::safe_strcpy(pending.order->fill.symbol, pending.symbol);
            rest_helpers::safe_strcpy(pending.order->fill.side, pending.side);
            pending.order->fill.size = resp.filled_size > 0.0 ? resp.filled_size : pending.qty;
            pending.order->fill.price = resp.avg_price > 0.0 ? resp.avg_price : pending.ref_price;
            pending.order->fill.ts_local = timer::mono_ns();
            async_order_status_update(pending.order, ASYNC_ORDER_FILLED);
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }

        if (!user_ws_connected_.load(std::memory_order_relaxed)) {
            pending.order->complete_time_ns = timer::mono_ns();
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
// Exchange Info & Fees
// =============================================================================

void CoinbaseAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;
    sleep_backoff();

    std::string path = "/api/v3/brokerage/products";
    std::vector<std::string> headers;
    if (!state_.api_key.empty() && !state_.api_secret.empty() && ec_key_) {
        std::string jwt = create_jwt("GET", path);
        if (jwt.empty()) {
            log_event("coinbase", "auth_error", "CDP JWT creation failed");
            return;
        }
        headers.push_back("Authorization: Bearer " + jwt);
    } else {
        log_event("coinbase", "auth_skip", "no CDP credentials; requesting public products");
    }
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    if (http_get(url.c_str(), headers, resp, kCoinbaseHttpOpts) != 0 || resp.status != 200) {
        if (resp.status == 401 || resp.status == 403) {
            log_event("coinbase", "auth_error", "products HTTP %ld: check API key/secret", resp.status);
        } else {
            log_event("coinbase", "products_failed", "status=%ld body=%s",
                      resp.status, resp.body.substr(0, 200).c_str());
        }
        return;
    }
    decay_backoff();

    try {
        auto j = json::parse(resp.body);

        // Build set of wanted symbols (converted to Coinbase format)
        std::unordered_set<std::string> wanted;
        for (const auto& sym : symbols) {
            wanted.insert(symbol_to_venue(sym));
        }

        // Parse products array (response shape can vary)
        json products_array;
        if (j.contains("products")) {
            products_array = j["products"];
        } else if (j.is_array()) {
            products_array = j;
        }

        std::lock_guard<std::mutex> lock(state_.meta_mtx);
        size_t found = 0;
        for (const auto& product : products_array) {
            std::string product_id;
            if (product.contains("product_id")) {
                product_id = product["product_id"].get<std::string>();
            } else if (product.contains("id")) {
                product_id = product["id"].get<std::string>();
            }

            if (product_id.empty()) continue;

            // Check if this is a product we want
            if (!wanted.empty() && wanted.find(product_id) == wanted.end()) continue;

            CommonState::InstrumentMeta m;

            // Parse trading constraints
            if (product.contains("base_min_size"))
                m.min_qty = std::stod(product["base_min_size"].get<std::string>());
            if (product.contains("base_max_size"))
                m.max_qty = std::stod(product["base_max_size"].get<std::string>());
            if (product.contains("base_increment"))
                m.lot_step = std::stod(product["base_increment"].get<std::string>());
            if (product.contains("quote_increment"))
                m.price_tick = std::stod(product["quote_increment"].get<std::string>());

            state_.meta[product_id] = m;
            found++;
        }

        log_event("coinbase", "metadata_loaded", "n=%zu wanted=%zu", found, wanted.size());

        // Warn about missing products
        for (const auto& w : wanted) {
            if (state_.meta.find(w) == state_.meta.end()) {
                log_event("coinbase", "product_not_found", "%s", w.c_str());
            }
        }
    } catch (const std::exception& e) {
        log_event("coinbase", "products_parse_error", "%s", e.what());
    }
}

void CoinbaseAdapter::load_trading_fees() {
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        log_warn("coinbase", "no_api_keys", "cannot fetch real fees without API credentials");
        return;
    }
    if (!rest_allow()) return;

    if (!ec_key_) {
        log_event("coinbase", "auth_error", "CDP EC key invalid; cannot fetch fees");
        return;
    }
    std::string path = "/api/v3/brokerage/transaction_summary";
    std::string jwt = create_jwt("GET", path);
    if (jwt.empty()) {
        log_event("coinbase", "auth_error", "CDP JWT creation failed");
        return;
    }

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (http_get(url.c_str(), headers, resp, kCoinbaseHttpOpts) != 0 || resp.status != 200) {
        if (resp.status == 401 || resp.status == 403) {
            log_event("coinbase", "auth_error", "fees HTTP %ld: check API key/secret", resp.status);
        } else {
            log_event("coinbase", "fees_failed", "status=%ld body=%s",
                      resp.status, resp.body.substr(0, 200).c_str());
        }
        return;
    }

    try {
        auto j = json::parse(resp.body);
        if (j.contains("fee_tier")) {
            auto& tier = j["fee_tier"];
            if (tier.contains("taker_fee_rate")) {
                double rate = std::stod(tier["taker_fee_rate"].get<std::string>());
                state_.taker_fee_bps = rate * BPS_SCALE;
            }
            if (tier.contains("maker_fee_rate")) {
                double rate = std::stod(tier["maker_fee_rate"].get<std::string>());
                state_.maker_fee_bps = rate * BPS_SCALE;
            }
        }
    } catch (const std::exception& e) {
        log_event("coinbase", "fees_parse_error", "%s", e.what());
    }
    if (state_.taker_fee_bps > 0.0) {
        log_event("coinbase", "fees_loaded", "taker=%.1f maker=%.1f bps (CDP)",
                  state_.taker_fee_bps, state_.maker_fee_bps);
    } else {
        log_warn("coinbase", "zero_fees", "CDP API returned 0 fees");
    }
}

// =============================================================================
// Time Synchronization
// =============================================================================

int64_t CoinbaseAdapter::fetch_server_time_ms() {
    if (!rest_allow()) return 0;

    std::string url = state_.rest_url + "/api/v3/brokerage/time";

    HttpResponse resp;
    uint64_t t0 = timer::wall_ms();
    if (http_get(url.c_str(), {}, resp, kCoinbaseHttpOpts) != 0 || resp.status != 200) {
        return 0;
    }
    uint64_t t1 = timer::wall_ms();

    try {
        auto j = json::parse(resp.body);
        int64_t server_ms = 0;

        if (j.contains("epochMillis")) {
            server_ms = std::stoll(j["epochMillis"].get<std::string>());
        } else if (j.contains("epochSeconds")) {
            server_ms = std::stoll(j["epochSeconds"].get<std::string>()) * 1000;
        }

        if (server_ms > 0) {
            return server_ms + (int64_t)(t1 - t0) / 2;
        }
    } catch (...) {}
    return 0;
}

// =============================================================================
// WebSocket Message Handler (HOT PATH - simdjson DOM)
// =============================================================================

void CoinbaseAdapter::handle_ws_message(std::string_view msg) {
    CoinbaseWsIn::handle_message(*this, msg);
}

// =============================================================================
// REST Trading
// =============================================================================

int CoinbaseAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) {
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string path = "/api/v3/brokerage/accounts";
    std::string jwt = create_jwt("GET", path);
    if (jwt.empty()) return rest_helpers::clear_count_and_fail(n);

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp, kCoinbaseHttpOpts), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j || !j->contains("accounts")) {
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    for (const auto& acc : (*j)["accounts"]) {
        if (count >= max) break;
        if (!acc.contains("currency") || !acc.contains("available_balance")) continue;

        out[count].venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out[count].currency, acc["currency"].get<std::string>());

        if (acc["available_balance"].contains("value")) {
            out[count].free = std::stod(acc["available_balance"]["value"].get<std::string>());
        }
        if (acc.contains("hold") && acc["hold"].contains("value")) {
            out[count].locked = std::stod(acc["hold"]["value"].get<std::string>());
        }
        out[count].total = out[count].free + out[count].locked;
        out[count].ts_local = timer::mono_ns();

        if (out[count].total > 0.0) {
            count++;
        }
    }
    *n = count;
    return 0;
}

// get_balance_impl: Uses default from BaseAdapter (note: removed redundant mutex lock)

int CoinbaseAdapter::place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = generate_nonce();
    const char* side_str = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    auto size_sv = fast_fmt::qty(size);

    // Fast nested JSON body building
    char body_buf[512];
    snprintf(body_buf, sizeof(body_buf),
        R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"market_market_ioc":{"base_size":"%.*s"}}})",
        client_oid.c_str(), product_id.c_str(), side_str,
        (int)size_sv.size(), size_sv.data());
    std::string body_str(body_buf);
    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) return rest_helpers::clear_and_fail(out);

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts), resp, 200)) {
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_and_fail(out);

    if (out) {
        out->venue_id = state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id, (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->size = size;
        out->ts_local = timer::mono_ns();
    }
    return 0;
}

int CoinbaseAdapter::place_limit_impl(const char* sym, const char* side, double size,
                                       double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = generate_nonce();
    const char* side_str = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    auto size_sv = fast_fmt::qty(size);
    auto price_sv = fast_fmt::price(price);

    // Fast nested JSON body building
    char body_buf[512];
    snprintf(body_buf, sizeof(body_buf),
        R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"limit_limit_gtc":{"base_size":"%.*s","limit_price":"%.*s","post_only":false}}})",
        client_oid.c_str(), product_id.c_str(), side_str,
        (int)size_sv.size(), size_sv.data(),
        (int)price_sv.size(), price_sv.data());
    std::string body_str(body_buf);
    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) return rest_helpers::clear_and_fail(out);

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts), resp, 200)) {
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_and_fail(out);

    if (out) {
        out->venue_id = state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id, (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        rest_helpers::safe_strcpy(out->type, "limit");
        rest_helpers::safe_strcpy(out->status, "new");
        out->price = price;
        out->size = size;
        out->ts_local = timer::mono_ns();
    }
    return 0;
}

int CoinbaseAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) return -1;

    std::string path = "/api/v3/brokerage/orders/batch_cancel";

    json body;
    body["order_ids"] = json::array({order_id});
    std::string body_str = body.dump();

    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) return -1;

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts) != 0 || resp.status != 200) {
        return -1;
    }
    return 0;
}

int CoinbaseAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) {
        return rest_helpers::clear_count_and_fail(n);
    }

    std::string path = "/api/v3/brokerage/orders/historical/batch?order_status=PENDING";
    std::string jwt = create_jwt("GET", path);
    if (jwt.empty()) return rest_helpers::clear_count_and_fail(n);

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp, kCoinbaseHttpOpts), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    if (j->contains("orders")) {
        for (const auto& o : (*j)["orders"]) {
            if (count >= max) break;
            out[count].venue_id = state_.venue_id;
            if (o.contains("order_id")) {
                rest_helpers::safe_strcpy(out[count].order_id, o["order_id"].get<std::string>());
            }
            if (o.contains("product_id")) {
                rest_helpers::safe_strcpy(out[count].symbol, o["product_id"].get<std::string>());
            }
            if (o.contains("side")) {
                rest_helpers::safe_strcpy(out[count].side, o["side"].get<std::string>());
            }
            out[count].ts_local = timer::mono_ns();
            count++;
        }
    }
    *n = count;
    return 0;
}

// =============================================================================
// IOC / FOK Orders
// =============================================================================

int CoinbaseAdapter::place_ioc_impl(const char* sym, const char* side, double size,
                                     double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = generate_nonce();
    const char* side_str = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    auto size_sv = fast_fmt::qty(size);
    auto price_sv = fast_fmt::price(price);

    // Fast nested JSON body building (IOC)
    char body_buf[512];
    snprintf(body_buf, sizeof(body_buf),
        R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"limit_limit_ioc":{"base_size":"%.*s","limit_price":"%.*s"}}})",
        client_oid.c_str(), product_id.c_str(), side_str,
        (int)size_sv.size(), size_sv.data(),
        (int)price_sv.size(), price_sv.data());
    std::string body_str(body_buf);
    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts);
    if (!http_helpers::check_http_result(ret, resp, 200)) {
        log_event("coinbase", "place_ioc_failed", "status=%ld", resp.status);
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) {
        log_event("coinbase", "place_ioc_parse_error", "invalid json");
        return rest_helpers::clear_and_fail(out);
    }

    if (out) {
        out->venue_id = state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id, (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;  // Requested size; actual fill may be partial
        out->ts_local = timer::mono_ns();
    }
    log_event("coinbase", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              product_id.c_str(), side, size, price);
    return 0;
}

int CoinbaseAdapter::place_fok_impl(const char* sym, const char* side, double size,
                                     double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string path = "/api/v3/brokerage/orders";
    std::string product_id = symbol_to_venue(sym);
    std::string client_oid = generate_nonce();
    const char* side_str = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    auto size_sv = fast_fmt::qty(size);
    auto price_sv = fast_fmt::price(price);

    // Fast nested JSON body building (FOK)
    char body_buf[512];
    snprintf(body_buf, sizeof(body_buf),
        R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"limit_limit_fok":{"base_size":"%.*s","limit_price":"%.*s"}}})",
        client_oid.c_str(), product_id.c_str(), side_str,
        (int)size_sv.size(), size_sv.data(),
        (int)price_sv.size(), price_sv.data());
    std::string body_str(body_buf);
    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) {
        return rest_helpers::clear_and_fail(out);
    }

    std::string url = state_.rest_url + path;
    std::vector<std::string> headers = {
        "Authorization: Bearer " + jwt,
        "Content-Type: application/json"
    };

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp, kCoinbaseHttpOpts);
    if (!http_helpers::check_http_result(ret, resp, 200)) {
        log_event("coinbase", "place_fok_failed", "status=%ld", resp.status);
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) {
        log_event("coinbase", "place_fok_parse_error", "invalid json");
        return rest_helpers::clear_and_fail(out);
    }

    // Check if FOK was rejected (order cancelled because it couldn't fill completely)
    if (j->contains("error_response")) {
        std::string err_msg;
        if ((*j)["error_response"].contains("message")) {
            err_msg = (*j)["error_response"]["message"].get<std::string>();
        }
        log_event("coinbase", "place_fok_rejected", "sym=%s reason=%s",
                  product_id.c_str(), err_msg.c_str());
        return rest_helpers::clear_and_fail(out);  // FOK rejected - could not fill completely
    }

    if (out) {
        out->venue_id = state_.venue_id;
        if (j->contains("success_response") && (*j)["success_response"].contains("order_id")) {
            rest_helpers::safe_strcpy(out->order_id, (*j)["success_response"]["order_id"].get<std::string>());
        }
        rest_helpers::safe_strcpy(out->symbol, product_id);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;  // FOK fills completely or not at all
        out->ts_local = timer::mono_ns();
    }
    log_event("coinbase", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              product_id.c_str(), side, size, price);
    return 0;
}

// =============================================================================
// Async Orders via REST Queue (non-blocking)
// =============================================================================

async_order_t* CoinbaseAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                        double size, on_async_order_cb cb, void* user) {
    if (!ec_key_) {
        log_event("coinbase", "async_market", "CDP credentials missing");
        return nullptr;
    }

    start_rest_order_worker();

    std::string product_id = symbol_to_venue(symbol);
    double ref_price = 0.0;
    {
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        auto it = state_.books.find(product_id);
        if (it != state_.books.end() && it->second && it->second->is_ready()) {
            const auto& book = it->second->front();
            if (strcmp(side, "buy") == 0 && !book.asks.empty()) {
                ref_price = book.asks.begin()->first;
            } else if (!book.bids.empty()) {
                ref_price = book.bids.begin()->first;
            }
        }
    }

    static std::atomic<uint64_t> s_order_id{1};
    // Use object pool (falls back to heap if exhausted)
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

    std::string client_order_id = generate_nonce();
    PendingAsyncOrder pending;
    pending.order = order;
    pending.callback = cb;
    pending.user = user;
    pending.client_order_id = client_order_id;
    pending.symbol = product_id;
    pending.side = side;
    pending.ref_price = ref_price;
    pending.qty = size;
    pending.deadline_ns = order->submit_time_ns + pending_order_timeout_ns_;

    {
        std::lock_guard<std::mutex> lock(pending_orders_mtx_);
        pending_orders_[client_order_id] = pending;
    }

    RestOrderTask task;
    task.type = RestOrderType::Market;
    task.symbol = product_id;
    task.side = side;
    task.size = size;
    task.client_order_id = client_order_id;
    task.order = order;
    task.callback = cb;
    task.user = user;
    task.ref_price = ref_price;

    {
        std::lock_guard<std::mutex> lock(rest_order_mtx_);
        rest_order_queue_.push_back(std::move(task));
    }
    rest_order_cv_.notify_one();

    log_event("coinbase", "async_submit", "id=%llu sym=%s side=%s qty=%.8f",
              (unsigned long long)order->id, product_id.c_str(), side, size);
    return order;
}

async_order_t* CoinbaseAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                     double size, double price,
                                                     on_async_order_cb cb, void* user) {
    if (!ec_key_) {
        log_event("coinbase", "ioc_async", "CDP credentials missing");
        return nullptr;
    }

    start_rest_order_worker();

    std::string product_id = symbol_to_venue(symbol);

    static std::atomic<uint64_t> s_order_id{1};
    // Use object pool (falls back to heap if exhausted)
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

    std::string client_order_id = generate_nonce();
    PendingAsyncOrder pending;
    pending.order = order;
    pending.callback = cb;
    pending.user = user;
    pending.client_order_id = client_order_id;
    pending.symbol = product_id;
    pending.side = side;
    pending.ref_price = price;
    pending.qty = size;
    pending.deadline_ns = order->submit_time_ns + pending_order_timeout_ns_;

    {
        std::lock_guard<std::mutex> lock(pending_orders_mtx_);
        pending_orders_[client_order_id] = pending;
    }

    RestOrderTask task;
    task.type = RestOrderType::IOC;
    task.symbol = product_id;
    task.side = side;
    task.size = size;
    task.price = price;
    task.client_order_id = client_order_id;
    task.order = order;
    task.callback = cb;
    task.user = user;
    task.ref_price = price;

    {
        std::lock_guard<std::mutex> lock(rest_order_mtx_);
        rest_order_queue_.push_back(std::move(task));
    }
    rest_order_cv_.notify_one();

    log_event("coinbase", "ioc_async_submit", "id=%llu sym=%s side=%s qty=%.8f price=%.8f",
              (unsigned long long)order->id, product_id.c_str(), side, size, price);
    return order;
}

int CoinbaseAdapter::poll_async_order_impl(async_order_t* order) {
    if (!order) return ASYNC_ORDER_ERROR;
    int status = async_order_status_load(order);
    if (status != ASYNC_ORDER_PENDING) return status;

    uint64_t now = timer::mono_ns();
    if (now - order->submit_time_ns <= pending_order_timeout_ns_) {
        return async_order_status_load(order);
    }

    PendingAsyncOrder pending;
    bool found = false;
    {
        std::lock_guard<std::mutex> lock(pending_orders_mtx_);
        for (auto it = pending_orders_.begin(); it != pending_orders_.end(); ++it) {
            if (it->second.order == order) {
                pending = std::move(it->second);
                pending_orders_.erase(it);
                found = true;
                break;
            }
        }
    }

    order->complete_time_ns = now;
    order->error_msg = "Async order timeout";
    async_order_status_update(order, ASYNC_ORDER_TIMEOUT);
    if (found && pending.callback) {
        pending.callback(order, pending.user);
    }
    return async_order_status_load(order);
}

void CoinbaseAdapter::free_async_order_impl(async_order_t* order) {
    if (!order) return;
    {
        std::lock_guard<std::mutex> lock(pending_orders_mtx_);
        for (auto it = pending_orders_.begin(); it != pending_orders_.end(); ++it) {
            if (it->second.order == order) {
                pending_orders_.erase(it);
                break;
            }
        }
    }
    order_pool_.release(order);  // Returns to pool or deletes if heap-allocated
}

void CoinbaseAdapter::update_pending_async_order(const OrderEvent& ev, double leaves_qty) {
    if (ev.client_order_id.empty() && ev.venue_order_id.empty()) return;

    PendingAsyncOrder pending;
    bool finalize = false;
    async_order_status_t final_status = ASYNC_ORDER_PENDING;

    {
        std::lock_guard<std::mutex> lock(pending_orders_mtx_);
        auto it = pending_orders_.find(ev.client_order_id);
        if (it == pending_orders_.end() && !ev.venue_order_id.empty()) {
            for (auto iter = pending_orders_.begin(); iter != pending_orders_.end(); ++iter) {
                if (iter->second.venue_order_id == ev.venue_order_id) {
                    it = iter;
                    break;
                }
            }
        }
        if (it == pending_orders_.end()) return;

        if (!ev.venue_order_id.empty() && it->second.venue_order_id.empty()) {
            it->second.venue_order_id = ev.venue_order_id;
        }

        if (ev.type == OrderEventType::ACKED) {
            return;
        }

        if (ev.type == OrderEventType::PARTIAL) {
            if (it->second.order) {
                it->second.order->fill.venue_id = state_.venue_id;
                rest_helpers::safe_strcpy(it->second.order->fill.symbol, it->second.symbol);
                rest_helpers::safe_strcpy(it->second.order->fill.side, it->second.side);
                if (!ev.venue_order_id.empty()) {
                    rest_helpers::safe_strcpy(it->second.order->fill.order_id, ev.venue_order_id);
                }
                it->second.order->fill.size = ev.filled_qty;
                it->second.order->fill.price = ev.avg_price > 0.0 ? ev.avg_price : it->second.ref_price;
                it->second.order->fill.ts_local = timer::mono_ns();
            }
            return;
        }

        if (ev.type == OrderEventType::FILLED) {
            finalize = true;
            final_status = ASYNC_ORDER_FILLED;
        } else if (ev.type == OrderEventType::CANCELED || ev.type == OrderEventType::REJECTED) {
            finalize = true;
            final_status = ASYNC_ORDER_REJECTED;
        } else {
            return;
        }

        pending = std::move(it->second);
        pending_orders_.erase(it);
    }

    if (!finalize || !pending.order) return;

    pending.order->complete_time_ns = timer::mono_ns();
    async_order_status_update(pending.order, final_status);

    if (final_status == ASYNC_ORDER_FILLED) {
        pending.order->fill.venue_id = state_.venue_id;
        if (!ev.venue_order_id.empty()) {
            rest_helpers::safe_strcpy(pending.order->fill.order_id, ev.venue_order_id);
        } else if (!pending.venue_order_id.empty()) {
            rest_helpers::safe_strcpy(pending.order->fill.order_id, pending.venue_order_id);
        }
        rest_helpers::safe_strcpy(pending.order->fill.symbol, pending.symbol);
        rest_helpers::safe_strcpy(pending.order->fill.side, pending.side);
        pending.order->fill.size = ev.filled_qty > 0.0 ? ev.filled_qty : pending.qty;
        pending.order->fill.price = ev.avg_price > 0.0 ? ev.avg_price : pending.ref_price;
        pending.order->fill.ts_local = timer::mono_ns();
    } else {
        pending.order->error_msg = "Order rejected/canceled";
    }

    if (pending.callback) {
        pending.callback(pending.order, pending.user);
    }
    (void)leaves_qty;
}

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
