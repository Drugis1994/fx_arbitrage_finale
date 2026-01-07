// bybit_adapter.cpp - Bybit V5 adapter implementation
// Split files: bybit_rest_orders.cpp

#include "bybit_adapter.h"
#include "base_adapter_impl.h"
#include "http/http_client.h"
#include "http/http_helpers.h"
#include "parsing/simdjson_helpers.h"
#include "parsing/fast_parser.h"
#include "fee_loader.h"
#include "utilities/time_sync.h"
#include "parsing/fast_format.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "core/config/params.h"
#include "./bybit_ws_input.h"
using namespace simdjson;

namespace adapter {

DEFINE_ADAPTER_TRAMPOLINES(BybitAdapter, bybit)

// Thread-local parsers: Use fast_json::get_parser() and fast_json::get_dom_parser() from fast_parser.h

void BybitAdapter::init_extra_state(const venue_config_t* /*cfg*/) {
    recv_window_ = params::venues::bybit::RECV_WINDOW_MS;
    // Initialize pre-keyed HMAC signer for fast signing (~130ns vs ~1.7μs)
    if (!state_.api_secret.empty()) {
        hmac_signer_.init(state_.api_secret);
    }
}

void BybitAdapter::configure_ws_client(WsClientAsync& client) {
    client.set_app_ping_payload(R"({"op":"ping"})");
}

std::string BybitAdapter::sign_request(uint64_t timestamp, const std::string& params) {
    // Use stack buffer instead of std::to_string() allocations
    char prehash_buf[params::buffers::SIGN_BUFFER_SIZE];
    auto prehash = fast_fmt::build_prehash(prehash_buf, sizeof(prehash_buf),
                                           timestamp, state_.api_key,
                                           recv_window_, params);
    // Pre-keyed HMAC: ~130ns (vs ~1.7μs for old HMAC())
    return std::string(hmac_signer_.sign_hex(prehash));
}

std::vector<std::string> BybitAdapter::auth_headers(uint64_t timestamp, const std::string& params) {
    // Use thread-local header builder to minimize allocations
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("X-BAPI-API-KEY", state_.api_key.c_str());
    hb.add("X-BAPI-SIGN", sign_request(timestamp, params).c_str());
    hb.add_literal("X-BAPI-SIGN-TYPE: 2");
    hb.add("X-BAPI-TIMESTAMP", fast_fmt::u64(timestamp));
    hb.add("X-BAPI-RECV-WINDOW", fast_fmt::u64(recv_window_));
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

static std::string build_json_array(const std::vector<std::string>& items, size_t start, size_t end) {
    std::string out;
    size_t total = 2;
    for (size_t i = start; i < end; ++i) total += items[i].size() + 3;
    out.reserve(total);
    out.push_back('[');
    for (size_t i = start; i < end; ++i) {
        if (i > start) out.push_back(',');
        out.push_back('"');
        out.append(items[i]);
        out.push_back('"');
    }
    out.push_back(']');
    return out;
}

std::string BybitAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    std::vector<std::string> args;
    int depth_levels_requested = params::venues::bybit::DEPTH_LEVELS_REQUESTED;
    if (depth_levels_requested > params::buffers::ORDERBOOK_CAPACITY) {
        depth_levels_requested = params::buffers::ORDERBOOK_CAPACITY;
    }

    for (const auto& sym : symbols) {
        std::string bb_sym = symbol_to_venue(sym);
        if (channels & CHANNEL_QUOTES) args.push_back("tickers." + bb_sym);
        if (channels & CHANNEL_TRADES) args.push_back("publicTrade." + bb_sym);
        if (channels & CHANNEL_DEPTH) args.push_back("orderbook." + std::to_string(depth_levels_requested) + "." + bb_sym);
    }
    if (args.empty()) return "";

    const size_t kMaxArgsPerMsg = params::buffers::BYBIT_BATCH_SIZE;  // Topics per subscribe message
    std::string result;
    for (size_t i = 0; i < args.size(); i += kMaxArgsPerMsg) {
        size_t end = i + kMaxArgsPerMsg;
        if (end > args.size()) end = args.size();
        std::string args_json = build_json_array(args, i, end);
        std::string sub_msg;
        sub_msg.reserve(32 + args_json.size());
        sub_msg += R"({"op":"subscribe","args":)";
        sub_msg += args_json;
        sub_msg += '}';
        if (!result.empty()) result += '\n';
        result += sub_msg;
    }
    return result;
}

void BybitAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;
    sleep_backoff();

    std::string url = state_.rest_url + "/v5/market/instruments-info?category=spot";
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp, params::http::STATUS_OK,
                                          [this]{ backoff_on_429(); })) {
        return;
    }
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(resp.body);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("bybit", "metadata_parse_error", "invalid JSON");
        return;
    }

    int64_t ret_code = 0;
    (void)doc["retCode"].get_int64().get(ret_code);
    if (ret_code != 0) return;

    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) wanted.insert(symbol_to_venue(sym));

    simdjson::dom::element result;
    if (doc["result"].get(result)) return;
    simdjson::dom::array list;
    if (result["list"].get_array().get(list)) return;

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (simdjson::dom::element item : list) {
        std::string_view sym_sv;
        if (item["symbol"].get_string().get(sym_sv)) continue;
        std::string sym(sym_sv);

        if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

        CommonState::InstrumentMeta m;

        simdjson::dom::element lot_filter;
        if (!item["lotSizeFilter"].get(lot_filter)) {
            m.min_qty = fast_json::dom_get_double_str(lot_filter, "minOrderQty");
            m.max_qty = fast_json::dom_get_double_str(lot_filter, "maxOrderQty");
            m.lot_step = fast_json::dom_get_double_str(lot_filter, "basePrecision");
        }

        simdjson::dom::element price_filter;
        if (!item["priceFilter"].get(price_filter)) {
            m.price_tick = fast_json::dom_get_double_str(price_filter, "tickSize");
        }
        state_.meta[sym] = m;

        // Initialize prebuilt orders for this symbol (both Buy and Sell)
        int qty_prec = 0;
        if (m.lot_step > 0.0) {
            double step = m.lot_step;
            while (step < 1.0 && qty_prec < params::buffers::MAX_DECIMAL_PLACES) {
                step *= 10.0;
                qty_prec++;
            }
        }
        symbol_prebuilts_.init_symbol(sym.c_str(), "Buy", qty_prec, m.lot_step, 0.0);
        symbol_prebuilts_.init_symbol(sym.c_str(), "Sell", qty_prec, m.lot_step, 0.0);
    }
    log_event("bybit", "metadata_loaded", "n=%zu prebuilts=%zu",
              state_.meta.size(), symbol_prebuilts_.size());
}

void BybitAdapter::load_trading_fees() {
    if (state_.api_key.empty()) {
        log_warn("bybit", "no_api_keys", "cannot fetch real fees without API credentials");
        return;
    }
    if (!rest_allow()) return;
    sleep_backoff();

    uint64_t ts = timer::wall_ms();
    std::string params = "category=spot";
    std::string url = state_.rest_url + "/v5/account/fee-rate?" + params;
    auto headers = auth_headers(ts, params);

    auto result = load_fees_generic(*this, static_cast<int>(VenueId::Bybit),
                                    url, headers, fee_parsers::bybit_parser);
    decay_backoff();

    if (result.success) {
        state_.maker_fee_bps = result.maker_fee_bps;
        state_.taker_fee_bps = result.taker_fee_bps;
    }
}

int64_t BybitAdapter::fetch_server_time_ms() {
    return fetch_server_time_generic(state_.rest_url, VenueId::Bybit);
}

void BybitAdapter::handle_ws_message(std::string_view msg) {
    BybitWsIn::handle_message(*this, msg);
}

void BybitAdapter::on_disconnect() {
    // WS order API disabled.
}

} // namespace adapter

venue_stream_t* bybit_stream_create(const venue_config_t* cfg) {
    using namespace adapter;
    auto* stream = create_adapter_stream<BybitAdapter>(cfg, "bybit");
    WIRE_ADAPTER_INTERFACE(stream, BybitAdapter, bybit);

    return stream;
}
