#include "kraken_ws_api.h"
#include "parsing/fast_parser.h"
#include "../common/fast_order_json.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "config/params.h"
#include "kraken_constants.h"

#include <algorithm>
#include <chrono>

using namespace simdjson;

// Thread-local simdjson parser for hot path response parsing
static ondemand::parser& get_simdjson_parser() {
    thread_local ondemand::parser parser;
    return parser;
}

// =============================================================================
// FIX #1: Lightweight message classification to avoid re-parsing
// =============================================================================
// Message types for private WS - classified BEFORE parsing
enum class PrivateMsgKind : uint8_t {
    SubscribeAck,    // {"method":"subscribe", "success":...}
    OrderResponse,   // {"method":"add_order"|"cancel_order"|...}
    Executions,      // {"channel":"executions", ...}
    Balances,        // {"channel":"balances", ...}
    Heartbeat,       // {"channel":"heartbeat"} or pong
    Unknown          // Unrecognized - will be logged
};

// Lightweight classifier using string_view::find() - NO PARSING
// Order of checks is optimized for expected message frequency
[[gnu::hot]]
static PrivateMsgKind classify_private_msg(std::string_view msg) noexcept {
    // Most common: executions/balances updates
    if (msg.find("\"channel\":\"executions\"") != std::string_view::npos) {
        return PrivateMsgKind::Executions;
    }
    if (msg.find("\"channel\":\"balances\"") != std::string_view::npos) {
        return PrivateMsgKind::Balances;
    }

    // Second most common: order responses
    if (msg.find("\"method\":") != std::string_view::npos) {
        // Check for subscribe ack first
        if (msg.find("\"method\":\"subscribe\"") != std::string_view::npos) {
            return PrivateMsgKind::SubscribeAck;
        }
        // Order-related methods: add_order, cancel_order, cancel_all, etc.
        if (msg.find("\"method\":\"add_order\"") != std::string_view::npos ||
            msg.find("\"method\":\"cancel_order\"") != std::string_view::npos ||
            msg.find("\"method\":\"cancel_all\"") != std::string_view::npos ||
            msg.find("\"method\":\"amend_order\"") != std::string_view::npos ||
            msg.find("\"method\":\"edit_order\"") != std::string_view::npos ||
            msg.find("\"method\":\"batch_add\"") != std::string_view::npos ||
            msg.find("\"method\":\"batch_cancel\"") != std::string_view::npos ||
            msg.find("\"method\":\"cancel_all_orders_after\"") != std::string_view::npos) {
            return PrivateMsgKind::OrderResponse;
        }
        // Pong response
        if (msg.find("\"method\":\"pong\"") != std::string_view::npos) {
            return PrivateMsgKind::Heartbeat;
        }
    }

    // Heartbeat channel
    if (msg.find("\"channel\":\"heartbeat\"") != std::string_view::npos) {
        return PrivateMsgKind::Heartbeat;
    }

    return PrivateMsgKind::Unknown;
}

#ifdef KRAKEN_DEBUG_PARSE_COUNT
static std::atomic<uint64_t> g_parse_count{0};
static std::atomic<uint64_t> g_msg_count{0};
#endif

static void log_private_schema_summary(std::string_view channel, std::string_view msg) {
    thread_local simdjson::dom::parser dom_parser;
    simdjson::dom::element elem;
    if (dom_parser.parse(msg).get(elem) != simdjson::SUCCESS) {
        log_warn("kraken_ws_api", "private_msg_unparsed",
                 "channel=%.*s raw=%.*s%s",
                 static_cast<int>(channel.size()), channel.data(),
                 static_cast<int>(std::min<size_t>(msg.size(), 320)),
                 msg.data(),
                 msg.size() > 320 ? " <truncated>" : "");
        return;
    }

    simdjson::dom::object obj;
    if (elem.get_object().get(obj) != simdjson::SUCCESS) {
        log_warn("kraken_ws_api", "private_msg_unparsed",
                 "channel=%.*s raw=%.*s%s",
                 static_cast<int>(channel.size()), channel.data(),
                 static_cast<int>(std::min<size_t>(msg.size(), 320)),
                 msg.data(),
                 msg.size() > 320 ? " <truncated>" : "");
        return;
    }

    std::string keys;
    keys.reserve(128);
    for (auto field : obj) {
        if (!keys.empty()) keys.push_back(',');
        std::string_view key = field.key;
        keys.append(key.data(), key.size());
        if (keys.size() > 220) {
            keys.append("...");
            break;
        }
    }

    std::string_view type_sv;
    auto type_elem = obj[adapter::kraken::kJsonFieldType];
    auto type_res = type_elem.get_string();
    if (!type_res.error()) {
        type_sv = type_res.value();
    }

    std::string asset_samples;
    auto data_elem = obj[adapter::kraken::kJsonFieldData];
    simdjson::dom::array data_arr;
    if (data_elem.get_array().get(data_arr) == simdjson::SUCCESS) {
        int sample_count = 0;
        for (auto item : data_arr) {
            if (sample_count >= 3) break;
            simdjson::dom::object item_obj;
            if (item.get_object().get(item_obj) != simdjson::SUCCESS) continue;
            std::string_view asset_sv;
            auto asset_res = item_obj["asset"].get_string();
            if (asset_res.error()) {
                asset_res = item_obj["currency"].get_string();
            }
            if (!asset_res.error()) {
                asset_sv = asset_res.value();
            }
            if (asset_sv.empty()) continue;

            std::string value_str;
            auto balance_res = item_obj["balance"].get_string();
            if (balance_res.error()) balance_res = item_obj["total"].get_string();
            if (balance_res.error()) balance_res = item_obj["qty"].get_string();
            if (!balance_res.error()) {
                value_str.assign(balance_res.value().data(), balance_res.value().size());
            } else {
                auto balance_num = item_obj["balance"].get_double();
                if (balance_num.error()) balance_num = item_obj["total"].get_double();
                if (balance_num.error()) balance_num = item_obj["qty"].get_double();
                if (!balance_num.error()) {
                    value_str = std::to_string(balance_num.value());
                }
            }

            if (!asset_samples.empty()) asset_samples.append("; ");
            asset_samples.append(asset_sv.data(), asset_sv.size());
            if (!value_str.empty()) {
                asset_samples.append("=");
                asset_samples.append(value_str);
            }
            ++sample_count;
        }
    }

    log_warn("kraken_ws_api", "private_msg_unrecognized",
             "channel=%.*s type=%.*s keys=%s assets=%s",
             static_cast<int>(channel.size()), channel.data(),
             static_cast<int>(type_sv.size()), type_sv.data(),
             keys.empty() ? "<none>" : keys.c_str(),
             asset_samples.empty() ? "<none>" : asset_samples.c_str());
}

KrakenWsApi::KrakenWsApi(const std::string& api_key,
                         const std::string& api_secret,
                         const std::string& rest_url)
    : api_key_(api_key)
    , api_secret_(api_secret)
    , rest_url_(rest_url)
    , ws_url_(std::string(adapter::kraken::ws_url(true, false)))
    , transport_(ws_url_)
    , auth_(api_key_, api_secret_, rest_url_)
    , user_stream_()
    , order_entry_(user_stream_)
{
    transport_.set_ping_interval(params::venues::kraken::WS_PING_SEC);
    transport_.set_max_retries(params::venues::kraken::WS_API_MAX_RETRIES);
    transport_.set_callbacks(
        [this](std::string_view msg) { on_message(msg); },
        [this](std::string_view err) { on_error(err); }
    );
    transport_.set_on_connect([this]() { on_ws_connect(); });
    order_entry_.set_transport(&transport_);
    user_stream_.set_error_callback([this](adapter::kraken::ws::ReconcileError code, std::string_view detail) {
        set_reconcile_error(code, detail);
    });
}

KrakenWsApi::~KrakenWsApi() {
    disconnect();
}

void KrakenWsApi::connect() {
    if (connected_.load(std::memory_order_relaxed)) return;

    clear_reconcile_error();
    log_warn("kraken_ws_api", "private_ws_connect", "url=%s", ws_url_.c_str());

    if (!auth_.fetch_ws_token()) {
        std::string detail = auth_.last_error_detail();
        if (detail.empty()) detail = "fetch_ws_token_failed";
        set_reconcile_error(adapter::kraken::ws::ReconcileError::TokenFetchFailed, detail);
        return;
    }

    transport_.connect();
    connected_.store(true, std::memory_order_relaxed);
    authenticated_.store(true, std::memory_order_relaxed);

    auth_.schedule_refresh();

    // Enable Dead Man's Switch by default for safety
    enable_dead_mans_switch(params::venues::kraken::DEAD_MANS_SWITCH_SEC);

    log_event("kraken_ws_api", "connect", "url=%s", ws_url_.c_str());
}

void KrakenWsApi::disconnect() {
    if (!connected_.load(std::memory_order_relaxed)) return;

    auth_.cancel_refresh();
    cancel_after_stop_.store(true, std::memory_order_relaxed);
    cancel_after_cv_.notify_all();
    if (cancel_after_thread_.joinable()) {
        cancel_after_thread_.join();
    }
    cancel_after_running_.store(false, std::memory_order_relaxed);
    cancel_after_timeout_sec_.store(0, std::memory_order_relaxed);

    {
        std::lock_guard<std::mutex> lock(api_mtx_);
        order_entry_.clear_all("Disconnected");
        user_stream_.clear_async_orders();
        user_stream_.reset_snapshots();
    }

    transport_.disconnect();
    connected_.store(false, std::memory_order_relaxed);
    authenticated_.store(false, std::memory_order_relaxed);

    auth_.clear();
    clear_reconcile_error();
}

bool KrakenWsApi::is_connected() const {
    return connected_.load(std::memory_order_relaxed) &&
           authenticated_.load(std::memory_order_relaxed) &&
           transport_.is_running() &&
           auth_.has_valid_token();
}

void KrakenWsApi::set_venue_id(int id) {
    venue_id_ = id;
    transport_.set_venue_id(id);
    user_stream_.set_venue_id(id);
}

void KrakenWsApi::place_ioc_order(const std::string& symbol,
                                  const std::string& side,
                                  double quantity,
                                  double price,
                                  OrderCallback cb) {
    place_ioc_order(symbol, side, quantity, price, nullptr, nullptr, nullptr, std::move(cb));
}

void KrakenWsApi::place_ioc_order(const std::string& symbol,
                                  const std::string& side,
                                  double quantity,
                                  double price,
                                  async_order_t* async_order,
                                  on_async_order_cb async_cb,
                                  void* async_user,
                                  OrderCallback cb) {
    if (!is_connected()) {
        if (cb) cb(false, "{\"error\":\"Not connected\"}");
        return;
    }

    std::lock_guard<std::mutex> lock(api_mtx_);
    auto token = auth_.token_view();
    if (!token) {
        if (cb) cb(false, "{\"error\":\"No valid token\"}");
        return;
    }
    order_entry_.place_ioc_order(symbol, side, quantity, price,
                                 token.view,
                                 async_order, async_cb, async_user,
                                 std::move(cb));
}

void KrakenWsApi::place_market_order(const std::string& symbol,
                                     const std::string& side,
                                     double quantity,
                                     double aggressive_price,
                                     OrderCallback cb) {
    place_market_order(symbol, side, quantity, aggressive_price, nullptr, nullptr, nullptr, std::move(cb));
}

void KrakenWsApi::place_market_order(const std::string& symbol,
                                     const std::string& side,
                                     double quantity,
                                     double aggressive_price,
                                     async_order_t* async_order,
                                     on_async_order_cb async_cb,
                                     void* async_user,
                                     OrderCallback cb) {
    place_ioc_order(symbol, side, quantity, aggressive_price,
                    async_order, async_cb, async_user, std::move(cb));
}

uint64_t KrakenWsApi::orders_sent() const {
    return order_entry_.orders_sent();
}

uint64_t KrakenWsApi::orders_acked() const {
    return order_entry_.orders_acked();
}

uint64_t KrakenWsApi::orders_failed() const {
    return order_entry_.orders_failed();
}

double KrakenWsApi::avg_latency_us() const {
    return order_entry_.avg_latency_us();
}

bool KrakenWsApi::has_valid_token() const {
    return auth_.has_valid_token();
}

int64_t KrakenWsApi::token_expires_in_ms() const {
    return auth_.token_expires_in_ms();
}

bool KrakenWsApi::wait_for_balances_snapshot(int timeout_ms) {
    return user_stream_.wait_for_balances_snapshot(timeout_ms);
}

bool KrakenWsApi::wait_for_executions_snapshot(int timeout_ms) {
    return user_stream_.wait_for_executions_snapshot(timeout_ms);
}

size_t KrakenWsApi::copy_balances(venue_balance_t* out, size_t max) {
    return user_stream_.copy_balances(out, max);
}

size_t KrakenWsApi::copy_open_orders(venue_order_t* out, size_t max) {
    return user_stream_.copy_open_orders(out, max);
}

adapter::kraken::ws::ReconcileError KrakenWsApi::reconcile_error(std::string* detail, uint64_t* ts_ms) const {
    auto code = static_cast<adapter::kraken::ws::ReconcileError>(
        reconcile_error_code_.load(std::memory_order_relaxed));
    if (detail) {
        std::lock_guard<std::mutex> lock(reconcile_error_mtx_);
        *detail = reconcile_error_detail_;
    }
    if (ts_ms) {
        *ts_ms = reconcile_error_ts_ms_.load(std::memory_order_relaxed);
    }
    return code;
}

void KrakenWsApi::clear_reconcile_error() {
    reconcile_error_code_.store(static_cast<int>(adapter::kraken::ws::ReconcileError::None),
                                std::memory_order_relaxed);
    reconcile_error_ts_ms_.store(0, std::memory_order_relaxed);
    std::lock_guard<std::mutex> lock(reconcile_error_mtx_);
    reconcile_error_detail_.clear();
}

void KrakenWsApi::note_snapshot_timeout(std::string_view channel) {
    if (channel.empty()) channel = "unknown";
    set_reconcile_error(adapter::kraken::ws::ReconcileError::TimeoutWaitingSnapshot, channel);
}

void KrakenWsApi::cancel_all_orders() {
    auto token = auth_.token_view();
    if (!token) return;
    std::lock_guard<std::mutex> lock(api_mtx_);
    order_entry_.send_cancel_all(token.view);
}

void KrakenWsApi::cancel_all_orders_after_once(int timeout_sec) {
    if (timeout_sec <= 0) return;
    send_cancel_after(timeout_sec);
}

void KrakenWsApi::on_message(std::string_view msg) {
    // FIX #1: Classify message type FIRST using lightweight string matching
    // This avoids parsing the same message 4 times (was: doc, doc2, doc3, doc4)
    const PrivateMsgKind kind = classify_private_msg(msg);

#ifdef KRAKEN_DEBUG_PARSE_COUNT
    g_msg_count.fetch_add(1, std::memory_order_relaxed);
#endif

    // Skip heartbeats entirely - no parsing needed
    if (kind == PrivateMsgKind::Heartbeat) {
        return;
    }

    // Prepare buffer for simdjson (only once)
    auto& parser = get_simdjson_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);

    // Parse ONCE based on classified message type
    ondemand::document doc;
    if (parser.iterate(buf, msg.size(), msg.size() + SIMDJSON_PADDING).get(doc) != SUCCESS) {
        log_warn("kraken_ws_api", "parse_error", "simdjson error kind=%d", static_cast<int>(kind));
        return;
    }

#ifdef KRAKEN_DEBUG_PARSE_COUNT
    g_parse_count.fetch_add(1, std::memory_order_relaxed);
#endif

    switch (kind) {
        case PrivateMsgKind::SubscribeAck: {
            std::lock_guard<std::mutex> lock(api_mtx_);
            handle_subscribe_ack(doc);
            return;
        }

        case PrivateMsgKind::OrderResponse: {
            std::lock_guard<std::mutex> lock(api_mtx_);
            order_entry_.handle_message(msg, doc);
            return;
        }

        case PrivateMsgKind::Executions: {
            std::lock_guard<std::mutex> lock(api_mtx_);
            if (!user_stream_.handle_message(doc)) {
                set_reconcile_error(adapter::kraken::ws::ReconcileError::SnapshotParseFailed,
                                    "executions_parse_failed");
                log_private_schema_summary("executions", msg);
            }
            return;
        }

        case PrivateMsgKind::Balances: {
            std::lock_guard<std::mutex> lock(api_mtx_);
            if (!user_stream_.handle_message(doc)) {
                set_reconcile_error(adapter::kraken::ws::ReconcileError::SnapshotParseFailed,
                                    "balances_parse_failed");
                log_private_schema_summary("balances", msg);
            }
            return;
        }

        case PrivateMsgKind::Unknown:
        default: {
            // Log unrecognized messages for debugging
            log_warn("kraken_ws_api", "unknown_msg",
                     "len=%zu prefix=%.80s%s",
                     msg.size(), msg.data(),
                     msg.size() > 80 ? "..." : "");
            return;
        }

        case PrivateMsgKind::Heartbeat:
            // Already handled above, but keep for completeness
            return;
    }
}

void KrakenWsApi::on_error(std::string_view err) {
    log_warn("kraken_ws_api", "error", "%.*s", static_cast<int>(err.size()), err.data());
    if (!transport_.is_connected()) {
        std::string_view detail = err.empty() ? "ws_connect_failed" : err;
        set_reconcile_error(adapter::kraken::ws::ReconcileError::WsConnectFailed, detail);
    }
}

void KrakenWsApi::on_ws_connect() {
    if (!is_connected()) return;

    auto token = auth_.token_view();
    if (!token) return;

    std::lock_guard<std::mutex> lock(api_mtx_);
    user_stream_.reset_snapshots();
    executions_subscribed_.store(false, std::memory_order_relaxed);
    balances_subscribed_.store(false, std::memory_order_relaxed);
    log_warn("kraken_ws_api", "private_ws_connected", "url=%s", ws_url_.c_str());

    char buf[params::buffers::FAST_ORDER_JSON_BUFFER];
    const uint64_t exec_req_id = order_entry_.next_request_id();
    executions_req_id_.store(exec_req_id, std::memory_order_relaxed);
    executions_snapshot_expected_.store(true, std::memory_order_relaxed);
    int len = fast_json::build_kraken_subscribe_executions(
        buf,
        exec_req_id,
        token.view,
        false,
        true,
        true
    );
    transport_.send(std::string_view(buf, static_cast<size_t>(len)));
    log_warn("kraken_ws_api", "subscribe_sent",
             "channel=executions snap_trades=%s snap_orders=%s order_status=%s req_id=%llu",
             "false", "true", "true",
             static_cast<unsigned long long>(exec_req_id));

    const uint64_t bal_req_id = order_entry_.next_request_id();
    balances_req_id_.store(bal_req_id, std::memory_order_relaxed);
    balances_snapshot_expected_.store(true, std::memory_order_relaxed);
    len = fast_json::build_kraken_subscribe_balances(buf, bal_req_id, token.view, true);
    transport_.send(std::string_view(buf, static_cast<size_t>(len)));
    log_warn("kraken_ws_api", "subscribe_sent",
             "channel=balances snapshot=true req_id=%llu",
             static_cast<unsigned long long>(bal_req_id));

    int timeout_sec = cancel_after_timeout_sec_.load(std::memory_order_relaxed);
    if (timeout_sec > 0) {
        order_entry_.send_cancel_after(timeout_sec, token.view);
        schedule_cancel_after_refresh();
    }
}

void KrakenWsApi::handle_subscribe_ack(simdjson::ondemand::document& doc) {
    uint64_t req_id = 0;
    (void)doc[adapter::kraken::kJsonFieldReqId].get_uint64().get(req_id);

    bool success = false;
    (void)doc[adapter::kraken::kJsonFieldSuccess].get_bool().get(success);

    std::string_view error_sv;
    (void)doc[adapter::kraken::kJsonFieldError].get_string().get(error_sv);

    std::string_view channel_sv;
    bool snapshot = false;
    bool snapshot_present = false;
    bool snap_orders = false;
    bool snap_orders_present = false;
    bool snap_trades = false;
    bool snap_trades_present = false;

    auto result = doc["result"];
    simdjson::ondemand::object result_obj;
    if (result.get_object().get(result_obj) == simdjson::SUCCESS) {
        (void)result_obj[adapter::kraken::kJsonFieldChannel].get_string().get(channel_sv);
        if (result_obj[adapter::kraken::kJsonFieldSnapshot].get_bool().get(snapshot) == simdjson::SUCCESS) {
            snapshot_present = true;
        }
        if (result_obj["snap_orders"].get_bool().get(snap_orders) == simdjson::SUCCESS) {
            snap_orders_present = true;
        }
        if (result_obj["snap_trades"].get_bool().get(snap_trades) == simdjson::SUCCESS) {
            snap_trades_present = true;
        }
        if (error_sv.empty()) {
            (void)result_obj[adapter::kraken::kJsonFieldError].get_string().get(error_sv);
        }
    }

    if (channel_sv.empty()) {
        auto params = doc[adapter::kraken::kJsonFieldParams];
        simdjson::ondemand::object params_obj;
        if (params.get_object().get(params_obj) == simdjson::SUCCESS) {
            (void)params_obj[adapter::kraken::kJsonFieldChannel].get_string().get(channel_sv);
        }
    }

    if (channel_sv.empty()) {
        if (req_id != 0 && req_id == balances_req_id_.load(std::memory_order_relaxed)) {
            channel_sv = adapter::kraken::kWsChannelBalances;
        } else if (req_id != 0 && req_id == executions_req_id_.load(std::memory_order_relaxed)) {
            channel_sv = adapter::kraken::kWsChannelExecutions;
        }
    }

    if (channel_sv == adapter::kraken::kWsChannelBalances) {
        balances_subscribed_.store(success, std::memory_order_relaxed);
        const bool expected_snapshot = balances_snapshot_expected_.load(std::memory_order_relaxed);
        const bool snapshot_flag = snapshot_present ? snapshot : expected_snapshot;
        log_warn("kraken_ws_api", "balances_subscribe_ack",
                 "success=%s snapshot=%s req_id=%llu error=%.*s",
                 success ? "true" : "false",
                 snapshot_flag ? "true" : "false",
                 static_cast<unsigned long long>(req_id),
                 static_cast<int>(error_sv.size()), error_sv.data());
        if (!success) {
            std::string_view detail = error_sv.empty() ? "balances_subscribe_failed" : error_sv;
            set_reconcile_error(adapter::kraken::ws::ReconcileError::SubscribeFailed, detail);
        } else if (snapshot_present && !snapshot) {
            set_reconcile_error(adapter::kraken::ws::ReconcileError::SnapshotNotSupported,
                                "balances snapshot=false");
        }
        return;
    }

    if (channel_sv == adapter::kraken::kWsChannelExecutions) {
        executions_subscribed_.store(success, std::memory_order_relaxed);
        const bool expected_snapshot = executions_snapshot_expected_.load(std::memory_order_relaxed);
        const bool snapshot_flag = snap_orders_present ? snap_orders : expected_snapshot;
        log_warn("kraken_ws_api", "executions_subscribe_ack",
                 "success=%s snap_orders=%s snap_trades=%s req_id=%llu error=%.*s",
                 success ? "true" : "false",
                 snapshot_flag ? "true" : "false",
                 snap_trades_present && snap_trades ? "true" : "false",
                 static_cast<unsigned long long>(req_id),
                 static_cast<int>(error_sv.size()), error_sv.data());
        if (!success) {
            std::string_view detail = error_sv.empty() ? "executions_subscribe_failed" : error_sv;
            set_reconcile_error(adapter::kraken::ws::ReconcileError::SubscribeFailed, detail);
        } else if (snap_orders_present && !snap_orders) {
            set_reconcile_error(adapter::kraken::ws::ReconcileError::SnapshotNotSupported,
                                "executions snap_orders=false");
        }
        return;
    }

    log_warn("kraken_ws_api", "subscribe_ack",
             "success=%s channel=%.*s req_id=%llu error=%.*s",
             success ? "true" : "false",
             static_cast<int>(channel_sv.size()), channel_sv.data(),
             static_cast<unsigned long long>(req_id),
             static_cast<int>(error_sv.size()), error_sv.data());
    if (!success) {
        std::string_view detail = error_sv.empty() ? "subscribe_failed" : error_sv;
        set_reconcile_error(adapter::kraken::ws::ReconcileError::SubscribeFailed, detail);
    }
}

void KrakenWsApi::set_reconcile_error(adapter::kraken::ws::ReconcileError code, std::string_view detail) {
    if (code == adapter::kraken::ws::ReconcileError::None) return;
    int expected = static_cast<int>(adapter::kraken::ws::ReconcileError::None);
    if (!reconcile_error_code_.compare_exchange_strong(expected, static_cast<int>(code),
                                                       std::memory_order_relaxed)) {
        if (reconcile_error_code_.load(std::memory_order_relaxed) != static_cast<int>(code)) {
            return;
        }
    }
    reconcile_error_ts_ms_.store(timer::wall_ms(), std::memory_order_relaxed);
    std::lock_guard<std::mutex> lock(reconcile_error_mtx_);
    if (detail.empty()) {
        reconcile_error_detail_ = "unspecified";
    } else {
        reconcile_error_detail_.assign(detail.data(), detail.size());
    }
}

// =============================================================================
// Dead Man's Switch - cancel_all_orders_after refresh loop
// https://docs.kraken.com/api/docs/websocket-v2/cancel_after/
// =============================================================================

void KrakenWsApi::enable_dead_mans_switch(int timeout_sec) {
    if (timeout_sec <= 0) {
        disable_dead_mans_switch();
        return;
    }
    cancel_after_timeout_sec_.store(timeout_sec, std::memory_order_relaxed);
    log_event("kraken_ws_api", "dead_mans_switch", "enabled timeout=%ds", timeout_sec);

    if (is_connected()) {
        auto token = auth_.token_view();
        if (token) {
            std::lock_guard<std::mutex> lock(api_mtx_);
            order_entry_.send_cancel_after(timeout_sec, token.view);
            schedule_cancel_after_refresh();
        }
    }
}

void KrakenWsApi::disable_dead_mans_switch() {
    if (cancel_after_timeout_sec_.load(std::memory_order_relaxed) == 0) return;

    cancel_after_timeout_sec_.store(0, std::memory_order_relaxed);
    cancel_after_stop_.store(true, std::memory_order_relaxed);
    cancel_after_cv_.notify_all();
    if (cancel_after_thread_.joinable()) {
        cancel_after_thread_.join();
    }
    cancel_after_running_.store(false, std::memory_order_relaxed);

    if (is_connected()) {
        auto token = auth_.token_view();
        if (token) {
            std::lock_guard<std::mutex> lock(api_mtx_);
            order_entry_.send_cancel_after(0, token.view);
        }
    }
    log_event("kraken_ws_api", "dead_mans_switch", "disabled");
}

void KrakenWsApi::send_cancel_after(int timeout_sec) {
    auto token = auth_.token_view();
    if (!token) return;
    std::lock_guard<std::mutex> lock(api_mtx_);
    order_entry_.send_cancel_after(timeout_sec, token.view);
}

void KrakenWsApi::schedule_cancel_after_refresh() {
    if (cancel_after_timeout_sec_.load(std::memory_order_relaxed) <= 0) return;
    bool expected = false;
    if (!cancel_after_running_.compare_exchange_strong(expected, true, std::memory_order_acq_rel)) {
        return;
    }
    cancel_after_stop_.store(false, std::memory_order_relaxed);
    cancel_after_thread_ = std::thread([this]() { cancel_after_loop(); });
}

void KrakenWsApi::cancel_after_loop() {
    while (!cancel_after_stop_.load(std::memory_order_relaxed)) {
        int timeout_sec = cancel_after_timeout_sec_.load(std::memory_order_relaxed);
        if (timeout_sec <= 0) break;
        int refresh_sec = timeout_sec / params::venues::kraken::CANCEL_AFTER_REFRESH_DIVISOR;
        if (refresh_sec < params::venues::kraken::CANCEL_AFTER_REFRESH_MIN_SEC) {
            refresh_sec = params::venues::kraken::CANCEL_AFTER_REFRESH_MIN_SEC;
        }
        {
            std::unique_lock<std::mutex> lock(cancel_after_mtx_);
            auto delay = std::chrono::seconds(refresh_sec);
            if (cancel_after_cv_.wait_for(lock, delay, [this]() {
                    return cancel_after_stop_.load(std::memory_order_relaxed);
                })) {
                break;
            }
        }
        if (cancel_after_stop_.load(std::memory_order_relaxed)) break;
        if (cancel_after_timeout_sec_.load(std::memory_order_relaxed) <= 0) break;
        send_cancel_after(cancel_after_timeout_sec_.load(std::memory_order_relaxed));
    }
    cancel_after_running_.store(false, std::memory_order_relaxed);
}
