// gateio_adapter.cpp - Gate.io adapter implementation
// Split files: gateio_rest_orders.cpp

#include "gateio_adapter.h"
#include "base_adapter_impl.h"
#include "http/http_client.h"
#include "http/http_helpers.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "core/config/params.h"
#include "./gateio_ws_input.h"
#include <openssl/sha.h>

using namespace simdjson;

namespace adapter {

DEFINE_ADAPTER_TRAMPOLINES(GateioAdapter, gateio)

// Thread-local DOM parser: Use fast_json::get_dom_parser() from fast_parser.h

std::string GateioAdapter::sign_request(const std::string& method, const std::string& path,
                                         const std::string& query, const std::string& body) {
    // Fast timestamp formatting without allocation
    auto ts = fast_fmt::u64(timer::wall_ms() / params::timing::MS_PER_SEC);

    // Hash body with SHA512
    unsigned char body_hash[SHA512_DIGEST_LENGTH];
    SHA512((const unsigned char*)body.data(), body.size(), body_hash);

    // Fast hex conversion using lookup table (avoids snprintf loop)
    auto body_hash_hex = fast_fmt::sha512_to_hex(body_hash);

    // Build sign string
    char sign_buf[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    int len = snprintf(sign_buf, sizeof(sign_buf), "%s\n%s\n%s\n%.*s\n%.*s",
                       method.c_str(), path.c_str(), query.c_str(),
                       (int)body_hash_hex.size(), body_hash_hex.data(),
                       (int)ts.size(), ts.data());
    return auth::hmac_sha512_hex(state_.api_secret, std::string(sign_buf, len));
}

std::vector<std::string> GateioAdapter::auth_headers(const std::string& method, const std::string& path,
                                                      const std::string& query, const std::string& body) {
    auto ts = fast_fmt::u64(timer::wall_ms() / params::timing::MS_PER_SEC);
    std::string sign = sign_request(method, path, query, body);

    // Use thread-local header builder
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("KEY", state_.api_key.c_str());
    hb.add("SIGN", sign.c_str());
    hb.add("Timestamp", ts);
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

static std::string build_json_array(const std::vector<std::string>& items) {
    size_t total = 2;  // []
    for (const auto& item : items) {
        total += item.size() + 3;
    }
    std::string out;
    out.reserve(total);
    out.push_back('[');
    for (size_t i = 0; i < items.size(); ++i) {
        if (i > 0) out.push_back(',');
        out.push_back('"');
        out.append(items[i]);
        out.push_back('"');
    }
    out.push_back(']');
    return out;
}

std::string GateioAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    if (symbols.empty()) return "";

    uint64_t ts = timer::wall_ms() / params::timing::MS_PER_SEC;
    std::string ts_str = std::to_string(ts);

    // Collect all Gate.io symbols
    std::vector<std::string> gt_syms;
    gt_syms.reserve(symbols.size());
    for (const auto& sym : symbols) {
        gt_syms.push_back(symbol_to_venue(sym));
    }

    // Build one message per channel type with ALL symbols batched
    // Gate.io accepts arrays of symbols in the payload
    std::vector<std::string> messages;

    auto build_msg = [&](const char* channel, std::string_view payload) {
        std::string msg;
        msg.reserve(64 + ts_str.size() + payload.size());
        msg += R"({"time":)";
        msg += ts_str;
        msg += R"(,"channel":")";
        msg += channel;
        msg += R"(","event":"subscribe","payload":)";
        msg += payload;
        msg += '}';
        messages.push_back(std::move(msg));
    };

    const std::string all_syms_payload = build_json_array(gt_syms);

    if (channels & CHANNEL_QUOTES) {
        build_msg("spot.book_ticker", all_syms_payload);  // 10ms updates vs 1000ms for spot.tickers
    }

    if (channels & CHANNEL_TRADES) {
        build_msg("spot.trades", all_syms_payload);
    }

    if (channels & CHANNEL_DEPTH) {
        // Depth requires per-symbol payload format: [symbol, depth, interval]
        // Using 20 levels with 20ms updates for deeper liquidity view
        const std::string depth_levels = std::to_string(params::venues::gateio::DEPTH_LEVELS);
        const std::string depth_interval = std::to_string(params::venues::gateio::DEPTH_UPDATE_MS) + "ms";
        for (const auto& gt_sym : gt_syms) {
            std::string payload;
            payload.reserve(gt_sym.size() + depth_levels.size() + depth_interval.size() + 12);
            payload += "[\"";
            payload += gt_sym;
            payload += "\",\"";
            payload += depth_levels;
            payload += "\",\"";
            payload += depth_interval;
            payload += "\"]";
            build_msg("spot.order_book", payload);
        }
    }

    // Return newline-separated messages (base_adapter will split and send each)
    if (messages.empty()) return "";

    std::string result;
    for (size_t i = 0; i < messages.size(); ++i) {
        if (i > 0) result += '\n';
        result += messages[i];
    }

    log_info("gateio", "subscribe", "sending %zu messages for %zu symbols", messages.size(), gt_syms.size());
    return result;
}

void GateioAdapter::load_exchange_info(const std::vector<std::string>&) {
    if (!rest_allow()) return;
    std::string url = state_.rest_url + "/api/v4/spot/currency_pairs";
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp)) return;
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("gateio", "exchangeInfo_parse_error", "invalid JSON");
        return;
    }

    simdjson::dom::array items;
    if (doc.get_array().get(items)) return;

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (simdjson::dom::element item : items) {
        CommonState::InstrumentMeta m;
        m.min_notional = fast_json::dom_get_double_str(item, "min_quote_amount");
        m.min_qty = fast_json::dom_get_double_str(item, "min_base_amount");
        int64_t prec = 0;
        if (!item["amount_precision"].get_int64().get(prec)) {
            m.lot_step = std::pow(10.0, -static_cast<double>(prec));
        }
        std::string_view id_sv;
        if (!item["id"].get_string().get(id_sv)) {
            state_.meta[std::string(id_sv)] = m;
        }
    }
    log_event("gateio", "metadata_loaded", "n=%zu", state_.meta.size());
}

void GateioAdapter::load_trading_fees() {
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        log_warn("gateio", "no_api_keys", "cannot fetch real fees without API credentials");
        return;
    }
    if (!rest_allow()) return;

    std::string path = "/api/v4/wallet/fee";
    auto headers = auth_headers("GET", path, "", "");
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    if (!http_helpers::check_http_logged(http_get(url.c_str(), headers, resp), resp, params::http::STATUS_OK,
                                          "gateio", "fees")) {
        return;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("gateio", "fees_parse_error", "invalid JSON");
        return;
    }

    state_.taker_fee_bps = fast_json::dom_get_double_str(doc, "taker_fee") * BPS_SCALE;
    state_.maker_fee_bps = fast_json::dom_get_double_str(doc, "maker_fee") * BPS_SCALE;
    if (state_.taker_fee_bps > 0.0) {
        log_event("gateio", "fees_loaded", "taker=%.2f maker=%.2f bps (from API)",
                  state_.taker_fee_bps, state_.maker_fee_bps);
    } else {
        log_warn("gateio", "zero_fees", "API returned 0 fees");
    }
}

int64_t GateioAdapter::fetch_server_time_ms() {
    std::string url = state_.rest_url + "/api/v4/spot/time";
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp)) return 0;
    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) return 0;
    int64_t server_time = 0;
    if (doc["server_time"].get_int64().get(server_time)) return 0;
    return server_time * params::timing::MS_PER_SEC;
}

void GateioAdapter::handle_ws_message(std::string_view msg) {
    GateioWsIn::handle_message(*this, msg);
}

} // namespace adapter

venue_stream_t* gateio_stream_create(const venue_config_t* cfg) {
    using namespace adapter;
    auto* stream = create_adapter_stream<GateioAdapter>(cfg, "gateio");
    WIRE_ADAPTER_INTERFACE(stream, GateioAdapter, gateio);
    return stream;
}
