// okx_adapter.cpp - OKX V5 adapter implementation
// Split files: okx_rest_orders.cpp

#include "okx_adapter.h"
#include "base_adapter_impl.h"
#include "http/http_client.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "auth/hmac_sha256.h"
#include "http/http_helpers.h"
#include "parsing/simdjson_helpers.h"
#include "Websocket/ws_constants.h"
#include "fee_loader.h"
#include "utilities/time_sync.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "core/config/params.h"
#include "./okx_ws_input.h"
#include <chrono>

using namespace simdjson;

namespace adapter {

DEFINE_ADAPTER_TRAMPOLINES(OkxAdapter, okx)

// Use common auth function
using auth::hmac_sha256_base64;
using auth::hmac_sha256_b64_fast;

void OkxAdapter::configure_ws_client(WsClientAsync& client) {
    client.set_app_ping_payload("ping");
    // OKX limit: 3 requests/sec per IP for WS ops
    client.set_sub_delay_ms(params::network::OKX_SUB_DELAY_MS);
    client.set_max_message_bytes(ws::DEFAULT_MAX_MESSAGE_BYTES);
}

std::string OkxAdapter::iso_timestamp(int64_t ms) {
    int64_t ts_ms = ms;
    if (ts_ms <= 0) {
        ts_ms = static_cast<int64_t>(server_time_ms());
    }
    time_t sec = static_cast<time_t>(ts_ms / params::timing::MS_PER_SEC);
    int milli = static_cast<int>(ts_ms % params::timing::MS_PER_SEC);
    struct tm tm;
    gmtime_r(&sec, &tm);
    char buf[params::buffers::TEMP_FORMAT_BUFFER_SMALL];
    strftime(buf, sizeof(buf), "%Y-%m-%dT%H:%M:%S", &tm);
    snprintf(buf + strlen(buf), sizeof(buf) - strlen(buf), ".%03dZ", milli);
    return buf;
}

std::string OkxAdapter::sign_request(const std::string& timestamp, const std::string& method,
                                      const std::string& path, const std::string& body) {
    std::string prehash = timestamp + method + path + body;
    // Fast HMAC base64: ~130ns (thread-local context reuse)
    return std::string(hmac_sha256_b64_fast(state_.api_secret, prehash));
}

std::vector<std::string> OkxAdapter::auth_headers(const std::string& method,
                                                   const std::string& path, const std::string& body) {
    std::string ts = iso_timestamp();
    std::string sign = sign_request(ts, method, path, body);

    // Use thread-local header builder to minimize allocations
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("OK-ACCESS-KEY", state_.api_key.c_str());
    hb.add("OK-ACCESS-SIGN", sign.c_str());
    hb.add("OK-ACCESS-TIMESTAMP", ts.c_str());
    hb.add("OK-ACCESS-PASSPHRASE", state_.api_passphrase.c_str());
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

static std::string build_json_object_array(const std::vector<std::string>& items, size_t start, size_t end) {
    std::string out;
    size_t total = 2;
    for (size_t i = start; i < end; ++i) total += items[i].size() + 1;
    out.reserve(total);
    out.push_back('[');
    for (size_t i = start; i < end; ++i) {
        if (i > start) out.push_back(',');
        out.append(items[i]);
    }
    out.push_back(']');
    return out;
}

std::string OkxAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    std::vector<std::string> other_args;
    std::vector<std::string> depth_args;

    const char* depth_channel = "books5";

    for (const auto& sym : symbols) {
        std::string okx_sym = symbol_to_venue(sym);
        // bbo-tbt provides 10ms tick-by-tick BBO updates (vs 100ms for tickers)
        if (channels & CHANNEL_QUOTES) {
            char buf[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
            int len = snprintf(buf, sizeof(buf), R"({"channel":"bbo-tbt","instId":"%s"})", okx_sym.c_str());
            other_args.emplace_back(buf, static_cast<size_t>(len));
        }
        if (channels & CHANNEL_TRADES) {
            char buf[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
            int len = snprintf(buf, sizeof(buf), R"({"channel":"trades","instId":"%s"})", okx_sym.c_str());
            other_args.emplace_back(buf, static_cast<size_t>(len));
        }
        if (channels & CHANNEL_DEPTH) {
            char buf[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
            int len = snprintf(buf, sizeof(buf), R"({"channel":"%s","instId":"%s"})", depth_channel, okx_sym.c_str());
            depth_args.emplace_back(buf, static_cast<size_t>(len));
        }
    }
    if (other_args.empty() && depth_args.empty()) return "";

    // OKX limits channels per subscribe message; batch for safety.
    std::string result;
    auto append_batches = [&](const std::vector<std::string>& args, size_t batch_size) {
        if (args.empty() || batch_size == 0) return;
        for (size_t i = 0; i < args.size(); i += batch_size) {
            size_t end = i + batch_size;
            if (end > args.size()) end = args.size();
            std::string args_json = build_json_object_array(args, i, end);
            std::string msg;
            msg.reserve(64 + args_json.size());
            msg += R"({"op":"subscribe","args":)";
            msg += args_json;
            msg += '}';
            if (!result.empty()) result += '\n';
            result += msg;
        }
    };
    append_batches(other_args, params::venues::okx::SUBSCRIBE_BATCH);
    append_batches(depth_args, params::venues::okx::DEPTH_SUBSCRIBE_BATCH);
    return result;
}

void OkxAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;
    sleep_backoff();

    std::string url = state_.rest_url + "/api/v5/public/instruments?instType=SPOT";
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp)) return;
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    std::string_view code_sv;
    if (doc["code"].get_string().get(code_sv) || code_sv != "0") return;

    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) wanted.insert(symbol_to_venue(sym));

    dom::array data_arr;
    if (doc["data"].get_array().get(data_arr)) return;

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (dom::element item : data_arr) {
        std::string_view sym_sv;
        if (item["instId"].get_string().get(sym_sv)) continue;
        std::string sym(sym_sv);

        if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

        CommonState::InstrumentMeta m;
        m.min_qty = fast_json::dom_get_double_str(item, "minSz");
        m.max_qty = fast_json::dom_get_double_str(item, "maxLmtSz");
        m.lot_step = fast_json::dom_get_double_str(item, "lotSz");
        m.price_tick = fast_json::dom_get_double_str(item, "tickSz");
        state_.meta[sym] = m;

        // Initialize prebuilt orders for this symbol (both buy and sell)
        int qty_prec = 0;
        if (m.lot_step > 0.0) {
            double step = m.lot_step;
            while (step < 1.0 && qty_prec < params::buffers::MAX_DECIMAL_PLACES) {
                step *= 10.0;
                qty_prec++;
            }
        }
        symbol_prebuilts_.init_symbol(sym.c_str(), "buy", qty_prec, m.lot_step, 0.0);
        symbol_prebuilts_.init_symbol(sym.c_str(), "sell", qty_prec, m.lot_step, 0.0);
    }
    log_event("okx", "metadata_loaded", "n=%zu prebuilts=%zu",
              state_.meta.size(), symbol_prebuilts_.size());
}

void OkxAdapter::load_trading_fees() {
    if (state_.api_key.empty() || state_.api_secret.empty() || state_.api_passphrase.empty()) {
        log_warn("okx", "no_api_keys", "cannot fetch real fees without API credentials");
        return;
    }
    if (!rest_allow()) return;
    sleep_backoff();

    std::string path = "/api/v5/account/trade-fee?instType=SPOT";
    std::string url = state_.rest_url + path;
    auto headers = auth_headers("GET", path);

    auto result = load_fees_generic(*this, static_cast<int>(VenueId::OKX),
                                    url, headers, fee_parsers::okx_parser);
    decay_backoff();

    if (result.success) {
        state_.maker_fee_bps = result.maker_fee_bps;
        state_.taker_fee_bps = result.taker_fee_bps;
    }
}

int64_t OkxAdapter::fetch_server_time_ms() {
    return fetch_server_time_generic(state_.rest_url, VenueId::OKX);
}

void OkxAdapter::handle_ws_message(std::string_view msg) {
    OkxWsIn::handle_message(*this, msg);
}

void OkxAdapter::on_disconnect() {
    // WS order API disabled.
}

} // namespace adapter

venue_stream_t* okx_stream_create(const venue_config_t* cfg) {
    using namespace adapter;
    TRACE_ONCE("adapter_create", "adapter=okx");
    auto* stream = create_adapter_stream<OkxAdapter>(cfg, "okx");
    WIRE_ADAPTER_INTERFACE(stream, OkxAdapter, okx);

    return stream;
}
