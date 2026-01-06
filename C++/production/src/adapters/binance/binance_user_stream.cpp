// binance_user_stream.cpp - User data stream handling
// Split from binance_adapter.cpp for modularity
// Handles: listen key, user WebSocket, order/balance events

#include "binance_adapter.h"
#include "http/http_client.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "parsing/simdjson_helpers.h"
#include "websocket/ws_constants.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include <chrono>
#include <thread>

using namespace simdjson;

namespace adapter {
namespace {
constexpr size_t kMaxWsMessageBytes = ws::DEFAULT_MAX_MESSAGE_BYTES;
}

// =============================================================================
// User Stream Handler
// =============================================================================
void BinanceAdapter::handle_user_stream(std::string_view event_type, dom::element& data) {
    // Helper lambdas for simdjson DOM access
    auto get_str = [](dom::element& e, const char* key) -> std::string {
        std::string_view sv;
        if (!e[key].get_string().get(sv)) return std::string(sv);
        return {};
    };
    auto get_str_or = [](dom::element& e, const char* key, const char* def) -> std::string {
        std::string_view sv;
        if (!e[key].get_string().get(sv)) return std::string(sv);
        return def;
    };
    auto get_i64 = [](dom::element& e, const char* key) -> int64_t {
        int64_t val = 0;
        (void)e[key].get_int64().get(val);
        return val;
    };
    auto get_u64 = [](dom::element& e, const char* key) -> uint64_t {
        uint64_t val = 0;
        (void)e[key].get_uint64().get(val);
        return val;
    };

    if (event_type == "outboundAccountPosition" && state_.cb_balance) {
        dom::array balances;
        if (!data["B"].get_array().get(balances)) {
            for (dom::element b : balances) {
                venue_balance_t bal{};
                bal.venue_id = state_.venue_id;
                std::string_view currency;
                if (!b["a"].get_string().get(currency))
                    rest_helpers::safe_strcpy(bal.currency, std::string(currency));
                bal.free = fast_json::dom_get_double_str(b, "f");
                bal.locked = fast_json::dom_get_double_str(b, "l");
                bal.total = bal.free + bal.locked;
                bal.ts_local = tsc_cycles();
                state_.cb_balance(&bal, state_.cb_balance_user);
            }
        }
    }
    else if (event_type == "executionReport") {
        if (state_.cb_order) {
            venue_order_t order{};
            order.venue_id = state_.venue_id;
            snprintf(order.order_id, sizeof(order.order_id), "%lld", (long long)get_i64(data, "i"));
            rest_helpers::safe_strcpy(order.client_order_id, get_str(data, "c"));
            rest_helpers::safe_strcpy(order.symbol, get_str(data, "s"));
            rest_helpers::safe_strcpy(order.side, get_str(data, "S"));
            rest_helpers::safe_strcpy(order.type, get_str(data, "o"));
            rest_helpers::safe_strcpy(order.status, get_str(data, "X"));
            order.price = fast_json::dom_get_double_str(data, "p");
            order.size = fast_json::dom_get_double_str(data, "q");
            order.filled = fast_json::dom_get_double_str(data, "z");
            order.ts_local = tsc_cycles();
            state_.cb_order(&order, state_.cb_order_user);
        }

        std::string exec_type_str = get_str(data, "x");
        if (state_.cb_fill && exec_type_str == "TRADE") {
            venue_fill_t fill{};
            fill.venue_id = state_.venue_id;
            snprintf(fill.order_id, sizeof(fill.order_id), "%lld", (long long)get_i64(data, "i"));
            snprintf(fill.trade_id, sizeof(fill.trade_id), "%lld", (long long)get_i64(data, "t"));
            rest_helpers::safe_strcpy(fill.symbol, get_str(data, "s"));
            rest_helpers::safe_strcpy(fill.side, get_str(data, "S"));
            fill.price = fast_json::dom_get_double_str(data, "L");
            fill.size = fast_json::dom_get_double_str(data, "l");
            fill.commission = fast_json::dom_get_double_str(data, "n");
            rest_helpers::safe_strcpy(fill.commission_asset, get_str(data, "N"));
            fill.ts_exchange = get_u64(data, "T") * NS_PER_MS;
            fill.ts_local = tsc_cycles();
            state_.cb_fill(&fill, state_.cb_fill_user);
        }

        // OrderEvent mapping (Binance executionReport):
        // c=clientOrderId i=orderId X=status x=execType z=cumQty Z=cumQuote l=lastQty L=lastPx
        // s=symbol S=side n=commission
        std::string client_id = get_str_or(data, "c", "");
        std::string symbol = get_str_or(data, "s", "");
        std::string side_str = get_str_or(data, "S", "");

        std::string venue_id_str;
        int64_t order_id = 0;
        if (!data["i"].get_int64().get(order_id)) {
            venue_id_str = std::string(fast_fmt::i64(order_id));
        }
        double cum_qty = fast_json::dom_get_double_str(data, "z");
        double cum_quote = fast_json::dom_get_double_str(data, "Z");
        double last_qty = fast_json::dom_get_double_str(data, "l");
        double last_price = fast_json::dom_get_double_str(data, "L");
        double avg_price = (cum_qty > 0.0) ? (cum_quote / cum_qty) : 0.0;
        double orig_qty = fast_json::dom_get_double_str(data, "q");
        double remaining_qty = (orig_qty > 0.0) ? (orig_qty - cum_qty) : 0.0;
        if (remaining_qty < 0.0) remaining_qty = 0.0;
        double commission = fast_json::dom_get_double_str(data, "n");

        std::string status = get_str_or(data, "X", "");
        std::string exec_type = get_str_or(data, "x", "");

        OrderEvent ev{};
        ev.venue_id = state_.venue_id;
        ev.ts_ns_local = mono_ns_fast();
        if (!symbol.empty()) ev.symbol = symbol;
        if (!client_id.empty()) ev.client_order_id = client_id;
        if (!venue_id_str.empty()) ev.venue_order_id = venue_id_str;
        ev.filled_qty = cum_qty;
        ev.remaining_qty = remaining_qty;
        ev.avg_price = avg_price;
        ev.last_fill_qty = last_qty;
        ev.last_fill_price = last_price;
        ev.cumulative_quote = cum_quote;
        ev.commission = commission;
        if (!side_str.empty()) {
            char c = side_str[0];
            ev.side = (c == 'B' || c == 'b') ? 1 : (c == 'S' || c == 's') ? -1 : 0;
        }
        uint64_t event_time = 0;
        if (!data["E"].get_uint64().get(event_time)) {
            ev.ts_ns_exchange = static_cast<int64_t>(event_time) * static_cast<int64_t>(NS_PER_MS);
        }

        bool publish = true;
        if (exec_type == "NEW" || status == "NEW" || status == "PENDING_NEW") {
            ev.type = OrderEventType::ACKED;
        } else if (exec_type == "REJECTED" || status == "REJECTED") {
            ev.type = OrderEventType::REJECTED;
            ev.error_code = -1;
        } else if (exec_type == "CANCELED" || status == "CANCELED" || status == "EXPIRED") {
            ev.type = OrderEventType::CANCELED;
        } else if (exec_type == "TRADE") {
            ev.type = (status == "FILLED") ? OrderEventType::FILLED : OrderEventType::PARTIAL;
        } else if (exec_type == "REPLACED") {
            ev.type = OrderEventType::ACKED;
        } else {
            publish = false;
        }

        if (publish) {
            queue_order_event(ev);
        }
    }
}

// =============================================================================
// Binance User Data Stream (orders + balance)
// =============================================================================
std::string BinanceAdapter::build_user_ws_url(const std::string& listen_key) const {
    std::string url = state_.ws_url;
    size_t scheme_pos = url.find("://");
    size_t path_pos = (scheme_pos == std::string::npos) ? std::string::npos
                                                        : url.find('/', scheme_pos + 3);
    if (path_pos != std::string::npos) {
        url = url.substr(0, path_pos);
    }
    if (url.back() != '/') url += '/';
    url += "ws/";
    url += listen_key;
    return url;
}

bool BinanceAdapter::fetch_listen_key(std::string* out) {
    if (!out || state_.api_key.empty()) return false;
    if (!rest_allow()) return false;
    sleep_backoff();

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    std::string url = state_.rest_url + "/api/v3/userDataStream";
    if (!http_helpers::check_http_result(http_post(url, headers, "", resp), resp)) {
        log_event("binance", "listenKey_failed", "status=%ld", resp.status);
        return false;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    std::string_view key_sv;
    if (doc["listenKey"].get_string().get(key_sv)) return false;
    if (key_sv.empty()) return false;
    *out = std::string(key_sv);
    return true;
}

bool BinanceAdapter::keepalive_listen_key(const std::string& listen_key) {
    if (listen_key.empty() || state_.api_key.empty()) return false;
    if (!rest_allow()) return false;
    sleep_backoff();

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    std::string url = state_.rest_url + "/api/v3/userDataStream?listenKey=" + listen_key;
    if (!http_helpers::check_http_result(http_put(url, headers, "", resp), resp)) {
        log_event("binance", "listenKey_keepalive_failed", "status=%ld", resp.status);
        return false;
    }
    decay_backoff();
    return true;
}

bool BinanceAdapter::close_listen_key(const std::string& listen_key) {
    if (listen_key.empty() || state_.api_key.empty()) return false;
    if (!rest_allow()) return false;
    sleep_backoff();

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    std::string url = state_.rest_url + "/api/v3/userDataStream?listenKey=" + listen_key;
    if (!http_helpers::check_http_result(http_delete(url.c_str(), headers, resp), resp)) {
        log_event("binance", "listenKey_close_failed", "status=%ld", resp.status);
        return false;
    }
    decay_backoff();
    return true;
}

void BinanceAdapter::start_user_ws_keepalive() {
    if (user_ws_keepalive_running_.exchange(true, std::memory_order_relaxed)) return;
    user_ws_keepalive_thread_ = std::thread([this]() {
        while (user_ws_keepalive_running_.load(std::memory_order_relaxed)) {
            for (int i = 0; i < user_ws_keepalive_sec_; ++i) {
                if (!user_ws_keepalive_running_.load(std::memory_order_relaxed)) return;
                std::this_thread::sleep_for(std::chrono::seconds(params::timing::WS_KEEPALIVE_SWEEPER_SEC));
            }
            if (!user_ws_keepalive_running_.load(std::memory_order_relaxed)) break;

            std::string key;
            {
                std::lock_guard<std::mutex> lock(user_ws_mtx_);
                key = user_listen_key_;
            }
            if (!key.empty()) {
                std::lock_guard<std::mutex> lock(rest_mutex_);
                if (!keepalive_listen_key(key)) {
                    log_warn("binance", "listenKey_keepalive", "refresh failed");
                }
            }
        }
    });
}

void BinanceAdapter::stop_user_ws_keepalive() {
    if (!user_ws_keepalive_running_.exchange(false, std::memory_order_relaxed)) return;
    if (user_ws_keepalive_thread_.joinable()) {
        user_ws_keepalive_thread_.join();
    }
}

void BinanceAdapter::start_user_ws() {
    if (user_ws_running_.exchange(true, std::memory_order_relaxed)) return;
    if (!state_.ioc) {
        log_event("binance", "user_ws_skip", "no io_context");
        user_ws_running_.store(false, std::memory_order_relaxed);
        return;
    }
    if (state_.api_key.empty()) {
        log_event("binance", "user_ws_skip", "missing api_key");
        user_ws_running_.store(false, std::memory_order_relaxed);
        return;
    }

    std::string listen_key;
    {
        std::lock_guard<std::mutex> lock(rest_mutex_);
        if (!fetch_listen_key(&listen_key)) {
            log_event("binance", "user_ws_skip", "listenKey fetch failed");
            user_ws_running_.store(false, std::memory_order_relaxed);
            return;
        }
    }

    {
        std::lock_guard<std::mutex> lock(user_ws_mtx_);
        user_listen_key_ = listen_key;
    }

    std::string ws_url = build_user_ws_url(listen_key);
    user_ws_client_ = std::make_shared<WsClientAsync>(
        *state_.ioc,
        ws_url,
        [this](std::string_view msg) { handle_ws_message(msg); },
        [this](std::string_view err) {
            user_ws_connected_.store(false, std::memory_order_relaxed);
            log_event("binance", "user_ws_error", "%.*s", (int)err.size(), err.data());
        }
    );

    user_ws_client_->set_venue_id(state_.venue_id);
    user_ws_client_->set_ping_interval(state_.ws_ping_sec);
    user_ws_client_->set_max_message_bytes(kMaxWsMessageBytes);
    user_ws_client_->set_on_connect([this]() {
        user_ws_connected_.store(true, std::memory_order_relaxed);
        log_event("binance", "user_ws_connected", "ok");
    });
    user_ws_connected_.store(false, std::memory_order_relaxed);
    user_ws_client_->start();
    start_user_ws_keepalive();
    log_event("binance", "user_ws_start", "url=%s", ws_url.c_str());
}

void BinanceAdapter::stop_user_ws() {
    if (!user_ws_running_.exchange(false, std::memory_order_relaxed)) return;

    stop_user_ws_keepalive();

    {
        std::lock_guard<std::mutex> lock(user_ws_mtx_);
        if (user_ws_client_) {
            user_ws_client_->stop();
            user_ws_client_.reset();
        }
    }
    user_ws_connected_.store(false, std::memory_order_relaxed);

    std::string key;
    {
        std::lock_guard<std::mutex> lock(user_ws_mtx_);
        key = user_listen_key_;
        user_listen_key_.clear();
    }
    if (!key.empty()) {
        std::lock_guard<std::mutex> lock(rest_mutex_);
        close_listen_key(key);
    }
}

}  // namespace adapter
