// kucoin_adapter.cpp - KuCoin adapter implementation
// Split files: kucoin_exchange_info.cpp, kucoin_rest_orders.cpp

#include "kucoin_adapter.h"
#include "base_adapter_impl.h"
#include "http/http_client.h"
#include "parsing/fast_parser.h"
#include "http/http_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "core/config/params.h"
#include "./kucoin_ws_input.h"
#include <atomic>

using namespace simdjson;

namespace adapter {

// =============================================================================
// C Interface Trampolines
// =============================================================================
DEFINE_ADAPTER_TRAMPOLINES(KucoinAdapter, kucoin)

// Thread-local DOM parser: Use fast_json::get_dom_parser() from fast_parser.h

// =============================================================================
// Extra State Initialization
// =============================================================================

void KucoinAdapter::configure_ws_client(WsClientAsync& client) {
    client.set_app_ping_builder([]() {
        // Fast ping JSON building
        char buf[params::buffers::TEMP_FORMAT_BUFFER];
        snprintf(buf, sizeof(buf), R"({"id":"%llu","type":"ping"})",
                 (unsigned long long)timer::wall_ms());
        return std::string(buf);
    });
    if (ping_interval_ms_ > 0) {
        int ping_sec = ping_interval_ms_ / params::timing::MS_PER_SEC;
        if (ping_sec > params::venues::kucoin::PING_MARGIN_SEC) {
            ping_sec -= params::venues::kucoin::PING_MARGIN_SEC;
        }
        if (ping_sec <= 0) ping_sec = params::venues::kucoin::PING_MIN_SEC;
        client.set_ping_interval(ping_sec);
    }
}

// =============================================================================
// WS Token Fetching (KuCoin-specific)
// =============================================================================

bool KucoinAdapter::fetch_ws_token() {
    if (!rest_allow()) return false;

    std::string url = state_.rest_url + "/api/v1/bullet-public";
    HttpResponse resp;
    int ret = http_post(url.c_str(), {"Content-Type: application/json"}, "", resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kucoin", "bullet_failed", "status=%ld", resp.status);
        return false;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("kucoin", "bullet_parse_error", "invalid JSON");
        return false;
    }

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) ||
        code_sv != params::venues::kucoin::SUCCESS_CODE) {
        log_event("kucoin", "bullet_error", "%.*s",
                  (int)code_sv.size(), code_sv.data());
        return false;
    }

    simdjson::dom::element data;
    if (doc["data"].get(data)) {
        log_event("kucoin", "bullet_error", "missing data");
        return false;
    }

    std::string_view token_sv;
    if (data["token"].get_string().get(token_sv)) {
        log_event("kucoin", "bullet_error", "missing token");
        return false;
    }
    ws_token_.assign(token_sv.data(), token_sv.size());

    simdjson::dom::array servers;
    if (!data["instanceServers"].get_array().get(servers)) {
        auto it = servers.begin();
        if (it != servers.end()) {
            simdjson::dom::element s0 = *it;
            std::string_view endpoint_sv;
            if (!s0["endpoint"].get_string().get(endpoint_sv)) {
                ws_endpoint_.assign(endpoint_sv.data(), endpoint_sv.size());
            }
            int64_t ping_interval = 0;
            int64_t ping_timeout = 0;
            (void)s0["pingInterval"].get_int64().get(ping_interval);
            (void)s0["pingTimeout"].get_int64().get(ping_timeout);
            if (ping_interval > 0) ping_interval_ms_ = static_cast<int>(ping_interval);
            if (ping_timeout > 0) ping_timeout_ms_ = static_cast<int>(ping_timeout);
        }
    }
    log_event("kucoin", "bullet_ok", "ws_url=%s ping_interval_ms=%d ping_timeout_ms=%d",
              ws_endpoint_.c_str(), ping_interval_ms_, ping_timeout_ms_);
    return true;
}

// =============================================================================
// WebSocket URL & Subscribe Payload
// =============================================================================

std::string KucoinAdapter::build_ws_url(const std::vector<std::string>& /*symbols*/, int /*channels*/) {
    // Must call fetch_ws_token() first
    if (ws_token_.empty() && !fetch_ws_token()) {
        return "";
    }
    uint64_t connect_id = timer::wall_ms();
    char buf[params::buffers::TEMP_FORMAT_BUFFER_SMALL];
    snprintf(buf, sizeof(buf), "%llu", (unsigned long long)connect_id);
    return ws_endpoint_ + "?token=" + ws_token_ + "&connectId=" + buf;
}

std::string KucoinAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    static std::atomic<uint64_t> msg_id{1};
    std::vector<std::string> messages;

    // Helper lambda for fast subscribe message building
    auto build_sub = [&](const char* topic_prefix, const std::string& kc_sym) {
        char buf[params::buffers::TEMP_FORMAT_BUFFER_LARGE];
        snprintf(buf, sizeof(buf),
            R"({"id":"%llu","type":"subscribe","topic":"%s%s","privateChannel":false,"response":true})",
            (unsigned long long)msg_id.fetch_add(1), topic_prefix, kc_sym.c_str());
        messages.push_back(buf);
    };

    int depth_levels_requested = params::venues::kucoin::DEPTH_LEVELS_REQUESTED;
    if (depth_levels_requested > params::buffers::ORDERBOOK_CAPACITY) {
        depth_levels_requested = params::buffers::ORDERBOOK_CAPACITY;
    }
    const std::string depth_topic =
        "/spotMarket/level2Depth" + std::to_string(depth_levels_requested) + ":";

    for (const auto& sym : symbols) {
        std::string kc_sym = symbol_to_venue(sym);

        if (channels & CHANNEL_QUOTES) {
            build_sub("/market/ticker:", kc_sym);
        }
        if (channels & CHANNEL_TRADES) {
            build_sub("/market/match:", kc_sym);
        }
        if (channels & CHANNEL_DEPTH) {
            // Depth levels: params::venues::kucoin::DEPTH_LEVELS_REQUESTED (5)
            build_sub(depth_topic.c_str(), kc_sym);
        }
    }

    if (messages.empty()) return "";
    std::string result;
    for (size_t i = 0; i < messages.size(); ++i) {
        if (i > 0) result += '\n';
        result += messages[i];
    }
    return result;
}

// =============================================================================
// WebSocket Message Handler (HOT PATH - simdjson DOM)
// =============================================================================

void KucoinAdapter::handle_ws_message(std::string_view msg) {
    KucoinWsIn::handle_message(*this, msg);
}

} // namespace adapter

// =============================================================================
// C Factory Function
// =============================================================================

venue_stream_t* kucoin_stream_create(const venue_config_t* cfg) {
    using namespace adapter;

    auto* stream = create_adapter_stream<KucoinAdapter>(cfg, "kucoin");
    WIRE_ADAPTER_INTERFACE(stream, KucoinAdapter, kucoin);

    return stream;
}
