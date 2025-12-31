// kucoin_adapter.cpp - KuCoin adapter implementation
// Split files: kucoin_exchange_info.cpp, kucoin_rest_orders.cpp

#include "kucoin_adapter.h"
#include "base_adapter_impl.h"
#include "http/http_client.h"
#include "parsing/fast_parser.h"
#include "parsing/json_helpers.h"
#include "http/http_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "./kucoin_ws_input.h"
#include <nlohmann/json.hpp>
#include <atomic>

using json = nlohmann::json;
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
        char buf[64];
        snprintf(buf, sizeof(buf), R"({"id":"%llu","type":"ping"})",
                 (unsigned long long)timer::wall_ms());
        return std::string(buf);
    });
    if (ping_interval_ms_ > 0) {
        int ping_sec = ping_interval_ms_ / 1000;
        if (ping_sec > 1) ping_sec -= 1;
        if (ping_sec <= 0) ping_sec = 1;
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
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        log_event("kucoin", "bullet_failed", "status=%ld", resp.status);
        return false;
    }
    decay_backoff();

    auto j = json_helpers::try_parse_logged(resp.body, "kucoin", "bullet");
    if (!j || (*j)["code"].get<std::string>() != "200000") {
        if (j) log_event("kucoin", "bullet_error", "%s", j->dump().c_str());
        return false;
    }

    ws_token_ = (*j)["data"]["token"].get<std::string>();
    auto& servers = (*j)["data"]["instanceServers"];
    if (!servers.empty()) {
        auto& s0 = servers[0];
        if (s0.contains("endpoint")) ws_endpoint_ = s0["endpoint"].get<std::string>();
        if (s0.contains("pingInterval")) ping_interval_ms_ = s0["pingInterval"].get<int>();
        if (s0.contains("pingTimeout")) ping_timeout_ms_ = s0["pingTimeout"].get<int>();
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
    char buf[32];
    snprintf(buf, sizeof(buf), "%llu", (unsigned long long)connect_id);
    return ws_endpoint_ + "?token=" + ws_token_ + "&connectId=" + buf;
}

std::string KucoinAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    static std::atomic<uint64_t> msg_id{1};
    std::vector<std::string> messages;

    // Helper lambda for fast subscribe message building
    auto build_sub = [&](const char* topic_prefix, const std::string& kc_sym) {
        char buf[256];
        snprintf(buf, sizeof(buf),
            R"({"id":"%llu","type":"subscribe","topic":"%s%s","privateChannel":false,"response":true})",
            (unsigned long long)msg_id.fetch_add(1), topic_prefix, kc_sym.c_str());
        messages.push_back(buf);
    };

    for (const auto& sym : symbols) {
        std::string kc_sym = symbol_to_venue(sym);

        if (channels & CHANNEL_QUOTES) {
            build_sub("/market/ticker:", kc_sym);
        }
        if (channels & CHANNEL_TRADES) {
            build_sub("/market/match:", kc_sym);
        }
        if (channels & CHANNEL_DEPTH) {
            build_sub("/spotMarket/level2Depth50:", kc_sym);  // 50 levels instead of 5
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
