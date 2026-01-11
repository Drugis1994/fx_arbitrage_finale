// okx_adapter.cpp - OKX V5 adapter implementation
// Split files: okx_rest_orders.cpp, okx_async_orders.cpp

#include "okx_adapter.h"
#include "base_adapter_impl.h"
#include "http/http_client.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "auth/hmac_sha256.h"
#include "http/http_helpers.h"
#include "parsing/simdjson_helpers.h"
#include "websocket/ws_constants.h"
#include "fee_loader.h"
#include "utilities/time_sync.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "core/config/params.h"
#include "./okx_ws_input.h"
#include <chrono>
#include <cstring>

using namespace simdjson;
namespace adapter {

DEFINE_ADAPTER_TRAMPOLINES(OkxAdapter, okx)

// Use common auth function
using auth::hmac_sha256_base64;
using auth::hmac_sha256_b64_fast;

void OkxAdapter::configure_ws_client(WsClientAsync& client) {
    client.set_app_ping_builder([this, &client]() -> std::string {
        const uint64_t now = mono_ns_fast();
        last_app_ping_ns_.store(now, std::memory_order_relaxed);

        uint64_t last_pong = last_app_pong_ns_.load(std::memory_order_relaxed);
        if (last_pong == 0) {
            last_app_pong_ns_.store(now, std::memory_order_relaxed);
        } else {
            const uint64_t age_ms = (now - last_pong) / params::timing::NS_PER_MS;
            if (age_ms > static_cast<uint64_t>(params::venues::okx::APP_PONG_TIMEOUT_MS)) {
                log_warn("okx", "pong_timeout", "last_pong_ms=%llu", (unsigned long long)age_ms);
                request_book_resync("okx_pong_timeout");
                last_app_pong_ns_.store(now, std::memory_order_relaxed);
            }
        }

        return "ping";
    });
    // OKX limit: 3 requests/sec per IP for WS ops
    client.set_sub_delay_ms(params::network::OKX_SUB_DELAY_MS);
    client.set_max_message_bytes(ws::DEFAULT_MAX_MESSAGE_BYTES);
}

std::string_view OkxAdapter::iso_timestamp(int64_t ms) {
    thread_local int64_t last_sec = -1;
    thread_local char prefix[params::buffers::TIMESTAMP_BUFFER_SIZE];
    thread_local size_t prefix_len = 0;
    thread_local char buf[params::buffers::TEMP_FORMAT_BUFFER_SMALL];

    int64_t ts_ms = ms;
    if (ts_ms <= 0) {
        ts_ms = static_cast<int64_t>(server_time_ms());
    }
    const int64_t sec = ts_ms / params::timing::MS_PER_SEC;
    const int milli = static_cast<int>(ts_ms % params::timing::MS_PER_SEC);

    if (sec != last_sec) {
        struct tm tm;
        const time_t tsec = static_cast<time_t>(sec);
        gmtime_r(&tsec, &tm);
        prefix_len = strftime(prefix, sizeof(prefix), "%Y-%m-%dT%H:%M:%S", &tm);
        last_sec = sec;
    }

    if (prefix_len >= sizeof(buf)) {
        return {};
    }
    memcpy(buf, prefix, prefix_len);
    int len = snprintf(buf + prefix_len, sizeof(buf) - prefix_len, ".%03dZ", milli);
    if (len <= 0) {
        return {};
    }
    return {buf, prefix_len + static_cast<size_t>(len)};
}

std::string_view OkxAdapter::sign_request(std::string_view timestamp, std::string_view method,
                                          std::string_view path, std::string_view body) {
    thread_local char prehash_buf[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    auto prehash = fast_fmt::build_prehash_okx(prehash_buf, sizeof(prehash_buf),
                                               timestamp, method, path, body);
    // Fast HMAC base64: ~130ns (thread-local context reuse)
    return hmac_sha256_b64_fast(state_.api_secret, prehash);
}

std::vector<std::string> OkxAdapter::auth_headers(std::string_view method,
                                                  std::string_view path, std::string_view body) {
    std::string_view ts = iso_timestamp();
    std::string_view sign = sign_request(ts, method, path, body);

    // Use thread-local header builder to minimize allocations
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("OK-ACCESS-KEY", state_.api_key.c_str());
    hb.add("OK-ACCESS-SIGN", sign);
    hb.add("OK-ACCESS-TIMESTAMP", ts);
    hb.add("OK-ACCESS-PASSPHRASE", state_.api_passphrase.c_str());
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

std::string OkxAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    const int depth_levels = state_.depth_levels > 0 ? state_.depth_levels
                                                     : params::venues::okx::DEPTH_LEVELS;
    const bool allow_l2_tbt = !depth_l2_tbt_disabled_.load(std::memory_order_relaxed);
    const char* depth_channel = nullptr;

    if (symbols.empty()) return "";

    const size_t kMaxArgsPerMsg = params::buffers::OKX_BATCH_SIZE;
    // Reserve a rough upper bound to avoid repeated growth.
    const size_t approx_args = symbols.size() *
        ((channels & CHANNEL_QUOTES) ? 1 : 0) +
        ((channels & CHANNEL_TRADES) ? 1 : 0) +
        ((channels & CHANNEL_DEPTH) ? 1 : 0);
    std::string result;
    result.reserve(approx_args * 64);

    size_t arg_count = 0;
    bool first_arg = true;
    auto start_message = [&]() {
        if (!result.empty()) result.push_back('\n');
        result += R"({"op":"subscribe","args":[)";
        first_arg = true;
    };
    auto end_message = [&]() {
        result += "]}";
    };
    auto add_arg = [&](std::string_view channel, std::string_view inst_id) {
        if (arg_count % kMaxArgsPerMsg == 0) {
            if (arg_count > 0) end_message();
            start_message();
        }
        if (!first_arg) result.push_back(',');
        first_arg = false;
        result += "{\"channel\":\"";
        result.append(channel.data(), channel.size());
        result += "\",\"instId\":\"";
        result.append(inst_id.data(), inst_id.size());
        result += "\"}";
        ++arg_count;
    };

    for (const auto& sym : symbols) {
        std::string okx_sym = symbol_to_venue(sym);
        // bbo-tbt provides 10ms tick-by-tick BBO updates (vs 100ms for tickers)
        if (channels & CHANNEL_QUOTES) add_arg("bbo-tbt", okx_sym);
        if (channels & CHANNEL_TRADES) add_arg("trades", okx_sym);
        if (channels & CHANNEL_DEPTH) {
            if (!depth_channel) {
                if (depth_levels <= params::venues::okx::DEPTH_LEVELS) {
                    depth_channel = "books5";
                } else if (allow_l2_tbt) {
                    depth_channel = (depth_levels <= params::venues::okx::DEPTH_LEVELS_TBT_50)
                                        ? "books50-l2-tbt"
                                        : "books-l2-tbt";
                } else {
                    depth_channel = "books";
                }
            }
            add_arg(depth_channel, okx_sym);
        }
    }
    if (arg_count > 0) {
        end_message();
    }
    return result;
}

void OkxAdapter::record_app_pong() {
    last_app_pong_ns_.store(mono_ns_fast(), std::memory_order_relaxed);
}

void OkxAdapter::handle_subscribe_error(std::string_view channel, std::string_view inst_id) {
    if (channel == "books-l2-tbt" || channel == "books50-l2-tbt") {
        if (!depth_l2_tbt_disabled_.exchange(true, std::memory_order_relaxed)) {
            log_warn("okx", "depth_fallback", "channel=%.*s inst=%.*s",
                     (int)channel.size(), channel.data(),
                     (int)inst_id.size(), inst_id.data());
            if (inst_id.empty()) {
                request_book_resync("okx_depth_fallback");
            } else {
                std::string inst(inst_id);
                request_book_resync("okx_depth_fallback", inst.c_str());
            }
        }
    }
}

int OkxAdapter::order_expire_ms() const {
    if (state_.order_expire_ms > 0) {
        return state_.order_expire_ms;
    }
    return params::venues::okx::ORDER_EXP_TIME_MS;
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

} // namespace adapter

venue_stream_t* okx_stream_create(const venue_config_t* cfg) {
    using namespace adapter;
    auto* stream = create_adapter_stream<OkxAdapter>(cfg, "okx");
    WIRE_ADAPTER_INTERFACE(stream, OkxAdapter, okx);

    // Initialize WebSocket Order API if credentials are present
    auto* adapter = static_cast<OkxAdapter*>(stream->state);
    adapter->init_ws_order_api();

    return stream;
}
