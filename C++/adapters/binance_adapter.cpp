// binance_adapter.cpp - Binance adapter implementation
// Refactored using BaseAdapter CRTP (~600 lines, down from 1669)

#include "binance_adapter.h"
#include "common/base_adapter_impl.h"
#include "common/http_client.h"
#include "common/fast_parser.h"
#include "../core/logger.h"
#include "../core/timer.h"
#include "../trading/risk_controller.h"
#include <nlohmann/json.hpp>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {

// =============================================================================
// C Interface Trampolines
// =============================================================================
DEFINE_ADAPTER_TRAMPOLINES(BinanceAdapter, binance)

// =============================================================================
// Thread-local parsers
// =============================================================================
static ondemand::parser& get_parser() {
    thread_local ondemand::parser parser;
    return parser;
}

static dom::parser& get_dom_parser() {
    thread_local dom::parser parser;
    return parser;
}

// =============================================================================
// simdjson helpers
// =============================================================================
double BinanceAdapter::sj_get_double(ondemand::value& v) {
    auto d = v.get_double();
    if (!d.error()) return d.value_unsafe();
    auto sv = v.get_string();
    if (!sv.error()) {
        double out;
        if (fast_parse::parse_double(sv.value_unsafe(), out)) return out;
    }
    return 0.0;
}

uint64_t BinanceAdapter::sj_get_uint64(ondemand::value& v) {
    auto u = v.get_uint64();
    if (!u.error()) return u.value_unsafe();
    auto sv = v.get_string();
    if (!sv.error()) {
        uint64_t out;
        if (fast_parse::parse_uint64(sv.value_unsafe(), out)) return out;
    }
    return 0;
}

int64_t BinanceAdapter::sj_get_int64(ondemand::value& v) {
    auto i = v.get_int64();
    if (!i.error()) return i.value_unsafe();
    auto sv = v.get_string();
    if (!sv.error()) {
        int64_t out;
        if (fast_parse::parse_int64(sv.value_unsafe(), out)) return out;
    }
    return 0;
}

// =============================================================================
// Extra State Initialization
// =============================================================================
void BinanceAdapter::init_extra_state(const venue_config_t* /*cfg*/) {
    api_header_ = "X-MBX-APIKEY: " + state_.api_key;
}

void BinanceAdapter::configure_ws_client(WsClientAsync& client) {
    // Binance spot limit: 5 incoming messages/sec (includes subscribe frames)
    client.set_sub_delay_ms(250);
}

// =============================================================================
// Signing
// =============================================================================
std::string BinanceAdapter::sign_query(const std::string& query) {
    return auth::hmac_sha256_hex(state_.api_secret, query);
}

// =============================================================================
// WebSocket URL Building
// =============================================================================
// Use /ws endpoint with minimal URL - subscribe via JSON after connect
std::string BinanceAdapter::build_ws_url(const std::vector<std::string>& /*symbols*/, int /*channels*/) {
    std::string url = state_.ws_url;
    // Check if URL already has a non-root path after the host
    size_t scheme_pos = url.find("://");
    size_t path_pos = (scheme_pos == std::string::npos) ? std::string::npos
                                                        : url.find('/', scheme_pos + 3);
    bool has_path = (path_pos != std::string::npos && (path_pos + 1) < url.size());

    // Append /ws for JSON SUBSCRIBE method
    if (!has_path) {
        if (url.back() != '/') url += '/';
        url += "ws";
    }
    return url;
}

std::string BinanceAdapter::build_ws_url_impl(const std::vector<std::string>& /*symbols*/, int /*channels*/) {
    // Not used - kept for compatibility
    return build_ws_url({}, 0);
}

// Build JSON SUBSCRIBE message(s) for all streams
// Binance limits: 200 streams per SUBSCRIBE message, 1024 total per connection
std::string BinanceAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    if (symbols.empty()) return "";

    std::vector<std::string> streams;
    streams.reserve(symbols.size() * 3);  // Max 3 channels per symbol

    for (const auto& sym : symbols) {
        std::string bn_sym = symbol_to_venue(sym);
        for (char& c : bn_sym) c = std::tolower(c);

        if (channels & CHANNEL_QUOTES) {
            streams.push_back(bn_sym + "@bookTicker");
        }
        if (channels & CHANNEL_TRADES) {
            streams.push_back(bn_sym + "@aggTrade");
        }
        if (channels & CHANNEL_DEPTH) {
            streams.push_back(bn_sym + "@depth@100ms");
        }
    }

    fprintf(stderr, "📡 Binance: Subscribing to %zu streams via JSON\n", streams.size());

    // Batch into chunks of 30 streams per SUBSCRIBE message
    // User reports: "Stream truncated" error with >30 streams per SUBSCRIBE
    // See: https://dev.binance.vision/t/stream-being-closed-with-stream-truncated-websocket-error/12187
    const size_t BATCH_SIZE = 30;
    std::string result;
    int msg_id = 1;

    for (size_t i = 0; i < streams.size(); i += BATCH_SIZE) {
        size_t end = std::min(i + BATCH_SIZE, streams.size());
        std::vector<std::string> batch(streams.begin() + i, streams.begin() + end);

        json msg;
        msg["method"] = "SUBSCRIBE";
        msg["params"] = batch;
        msg["id"] = msg_id++;

        if (!result.empty()) result += '\n';
        result += msg.dump();
    }

    fprintf(stderr, "📡 Binance: Split into %d SUBSCRIBE messages\n", msg_id - 1);
    return result;
}

// =============================================================================
// Exchange Info & Fees
// =============================================================================
void BinanceAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;
    sleep_backoff();

    std::string url = state_.rest_url + "/api/v3/exchangeInfo";
    HttpResponse resp;
    if (http_get(url.c_str(), {}, resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        log_event("binance", "exchangeInfo_failed", "status=%ld", resp.status);
        return;
    }
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (!j.contains("symbols")) return;

        std::unordered_set<std::string> wanted;
        for (const auto& sym : symbols) {
            wanted.insert(symbol_to_venue(sym));
        }

        std::lock_guard<std::mutex> lock(state_.meta_mtx);
        for (const auto& sym_info : j["symbols"]) {
            if (!sym_info.contains("symbol")) continue;
            std::string sym = sym_info["symbol"].get<std::string>();
            if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

            CommonState::InstrumentMeta m;
            if (sym_info.contains("filters")) {
                for (const auto& f : sym_info["filters"]) {
                    if (!f.contains("filterType")) continue;
                    std::string ft = f["filterType"].get<std::string>();
                    if (ft == "LOT_SIZE") {
                        m.min_qty = std::stod(f["minQty"].get<std::string>());
                        m.max_qty = std::stod(f["maxQty"].get<std::string>());
                        m.lot_step = std::stod(f["stepSize"].get<std::string>());
                    } else if (ft == "PRICE_FILTER") {
                        m.price_tick = std::stod(f["tickSize"].get<std::string>());
                    } else if (ft == "NOTIONAL" || ft == "MIN_NOTIONAL") {
                        if (f.contains("minNotional"))
                            m.min_notional = std::stod(f["minNotional"].get<std::string>());
                    }
                }
            }
            state_.meta[sym] = m;

            // Push to risk controller
            std::string canonical = symbol_from_venue(sym);
            if (!canonical.empty()) {
                symbol_limits_t lim = {
                    .min_qty = m.min_qty, .max_qty = m.max_qty,
                    .step_size = m.lot_step, .min_notional = m.min_notional,
                    .price_precision = 8, .qty_precision = 8
                };
                risk_set_symbol_limits(canonical.c_str(), &lim);
            }
        }
        log_event("binance", "metadata_loaded", "n=%zu", state_.meta.size());
    } catch (const std::exception& e) {
        log_event("binance", "exchangeInfo_error", "%s", e.what());
    }
}

void BinanceAdapter::load_trading_fees() {
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        fprintf(stderr, "⚠️  BINANCE: No API keys - cannot fetch real fees!\n");
        return;
    }
    if (!rest_allow()) return;
    sleep_backoff();

    uint64_t ts = server_time_ms();
    std::string query = "recvWindow=5000&timestamp=" + std::to_string(ts);
    std::string sig = sign_query(query);
    query += "&signature=" + sig;

    std::string url = state_.rest_url + "/api/v3/account?" + query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    if (http_get(url.c_str(), headers, resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return;
    }
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j.contains("takerCommission"))
            state_.taker_fee_bps = j["takerCommission"].get<double>();
        if (j.contains("makerCommission"))
            state_.maker_fee_bps = j["makerCommission"].get<double>();

        if (state_.taker_fee_bps > 0.0) {
            log_event("binance", "fees_loaded", "taker=%.2f maker=%.2f bps (from API)",
                      state_.taker_fee_bps, state_.maker_fee_bps);
        } else {
            fprintf(stderr, "⚠️  BINANCE: API returned 0 fees!\n");
        }
    } catch (...) {}
}

// =============================================================================
// Time Synchronization
// =============================================================================
int64_t BinanceAdapter::fetch_server_time_ms() {
    std::string url = state_.rest_url + "/api/v3/time";
    HttpResponse resp;
    if (http_get(url.c_str(), {}, resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return 0;
    }
    try {
        auto j = json::parse(resp.body);
        if (j.contains("serverTime")) {
            return j["serverTime"].get<int64_t>();
        }
    } catch (...) {}
    return 0;
}

// =============================================================================
// User Stream Handler
// =============================================================================
void BinanceAdapter::handle_user_stream(std::string_view event_type, const json& data) {
    if (event_type == "outboundAccountPosition" && state_.cb_balance) {
        for (auto& b : data["B"]) {
            venue_balance_t bal{};
            bal.venue_id = state_.venue_id;
            strncpy(bal.currency, b["a"].get<std::string>().c_str(), sizeof(bal.currency) - 1);
            bal.free = std::stod(b["f"].get<std::string>());
            bal.locked = std::stod(b["l"].get<std::string>());
            bal.total = bal.free + bal.locked;
            bal.ts_local = timer::mono_ns();
            state_.cb_balance(&bal, state_.cb_balance_user);
        }
    }
    else if (event_type == "executionReport") {
        if (state_.cb_order) {
            venue_order_t order{};
            order.venue_id = state_.venue_id;
            snprintf(order.order_id, sizeof(order.order_id), "%lld",
                     (long long)data["i"].get<int64_t>());
            strncpy(order.client_order_id, data["c"].get<std::string>().c_str(),
                    sizeof(order.client_order_id) - 1);
            strncpy(order.symbol, data["s"].get<std::string>().c_str(), sizeof(order.symbol) - 1);
            strncpy(order.side, data["S"].get<std::string>().c_str(), sizeof(order.side) - 1);
            strncpy(order.type, data["o"].get<std::string>().c_str(), sizeof(order.type) - 1);
            strncpy(order.status, data["X"].get<std::string>().c_str(), sizeof(order.status) - 1);
            order.price = std::stod(data["p"].get<std::string>());
            order.size = std::stod(data["q"].get<std::string>());
            order.filled = std::stod(data["z"].get<std::string>());
            order.ts_local = timer::mono_ns();
            state_.cb_order(&order, state_.cb_order_user);
        }
        if (state_.cb_fill && data["x"].get<std::string>() == "TRADE") {
            venue_fill_t fill{};
            fill.venue_id = state_.venue_id;
            snprintf(fill.order_id, sizeof(fill.order_id), "%lld",
                     (long long)data["i"].get<int64_t>());
            snprintf(fill.trade_id, sizeof(fill.trade_id), "%lld",
                     (long long)data["t"].get<int64_t>());
            strncpy(fill.symbol, data["s"].get<std::string>().c_str(), sizeof(fill.symbol) - 1);
            strncpy(fill.side, data["S"].get<std::string>().c_str(), sizeof(fill.side) - 1);
            fill.price = std::stod(data["L"].get<std::string>());
            fill.size = std::stod(data["l"].get<std::string>());
            fill.commission = std::stod(data["n"].get<std::string>());
            strncpy(fill.commission_asset, data["N"].get<std::string>().c_str(),
                    sizeof(fill.commission_asset) - 1);
            fill.ts_exchange = data["T"].get<uint64_t>() * 1000000ULL;
            fill.ts_local = timer::mono_ns();
            state_.cb_fill(&fill, state_.cb_fill_user);
        }
    }
}

// =============================================================================
// WebSocket Message Handler (HOT PATH)
// =============================================================================
void BinanceAdapter::handle_ws_message(std::string_view msg) {
    record_activity();

    if (state_.cb_message) {
        std::string msg_copy(msg);
        state_.cb_message(state_.venue_id, msg_copy.c_str(), state_.cb_message_user);
    }

    auto& parser = get_parser();
    padded_string padded(msg.data(), msg.size());
    auto doc_result = parser.iterate(padded);
    if (doc_result.error()) return;
    auto doc = std::move(doc_result).value_unsafe();

    // Check if this is a combined stream format (has "stream" and "data" fields)
    // For JSON SUBSCRIBE, messages come in raw format (no stream wrapper)
    ondemand::object data_obj;
    bool is_combined = false;
    {
        auto stream_check = doc["stream"];
        is_combined = !stream_check.error();
    }

    if (is_combined) {
        // Re-parse for combined stream format
        doc_result = parser.iterate(padded);
        if (doc_result.error()) return;
        doc = std::move(doc_result).value_unsafe();
        auto data_result = doc["data"].get_object();
        if (data_result.error()) return;
        data_obj = data_result.value_unsafe();
    }

    // For raw format, check event type by looking at the first character of message
    // bookTicker: {"u":..., "s":..., "b":..., ...} - starts with "u"
    // events: {"e":"type", ...} - starts with "e"
    // subscription response: {"result":..., "id":...} - starts with "r"
    std::string_view event_type;
    bool is_bookTicker_raw = false;

    if (!is_combined) {
        // Quick check: is this a bookTicker (has "u" as first key after opening brace)?
        // Raw bookTicker format: {"u":..., "s":..., "b":..., "B":..., "a":..., "A":...}
        if (msg.size() > 5 && msg[2] == 'u' && msg[3] == '"') {
            is_bookTicker_raw = true;
        } else {
            // Re-parse to get event type for other messages
            doc_result = parser.iterate(padded);
            if (doc_result.error()) return;
            doc = std::move(doc_result).value_unsafe();
            auto obj_result = doc.get_object();
            if (obj_result.error()) return;
            data_obj = obj_result.value_unsafe();

            auto e_field = data_obj["e"].get_string();
            if (!e_field.error()) event_type = e_field.value_unsafe();
        }
    } else {
        auto e_field = data_obj["e"].get_string();
        if (!e_field.error()) event_type = e_field.value_unsafe();
    }

    // === Trade ===
    if (event_type == "trade" || event_type == "aggTrade") {
        if (state_.cb_trade) {
            venue_trade_t trade{};
            trade.venue_id = state_.venue_id;

            auto sym_val = data_obj["s"].get_string();
            if (sym_val.error()) return;
            std::string_view sym_sv = sym_val.value_unsafe();

            const auto* entry = state_.sym_cache.lookup(sym_sv);
            if (entry) {
                trade.instrument_id = entry->instrument_id;
                std::memcpy(trade.symbol, entry->venue_sym, entry->venue_sym_len + 1);
                std::memcpy(trade.canonical, entry->canonical, entry->canonical_len + 1);
            } else {
                trade.instrument_id = -1;
                fast_parse::copy_to_buffer(sym_sv, trade.symbol, sizeof(trade.symbol));
                std::string canon = symbol_from_venue(std::string(sym_sv));
                strncpy(trade.canonical, canon.c_str(), sizeof(trade.canonical) - 1);
            }

            auto p_val = data_obj["p"];
            auto q_val = data_obj["q"];
            trade.price = sj_get_double(p_val.value_unsafe());
            trade.size = sj_get_double(q_val.value_unsafe());

            auto m_val = data_obj["m"].get_bool();
            trade.is_buy = !m_val.error() ? (m_val.value_unsafe() ? 0 : 1) : -1;

            auto t_val = data_obj["t"];
            if (!t_val.error())
                snprintf(trade.trade_id, sizeof(trade.trade_id), "%lld",
                         (long long)sj_get_int64(t_val.value_unsafe()));

            auto T_val = data_obj["T"];
            trade.ts_exchange = !T_val.error() ? sj_get_uint64(T_val.value_unsafe()) * 1000000ULL : 0;
            trade.ts_local = timer::mono_ns();
            state_.cb_trade(&trade, state_.cb_trade_user);
        }
        return;
    }

    // === Depth Update ===
    if (event_type == "depthUpdate") {
        auto sym_val = data_obj["s"].get_string();
        if (sym_val.error()) return;
        std::string_view sym_sv = sym_val.value_unsafe();

        const auto* entry = state_.sym_cache.lookup(sym_sv);
        int32_t inst_id = entry ? entry->instrument_id : -1;

        auto U_val = data_obj["U"];
        auto u_val = data_obj["u"];
        if (U_val.error() || u_val.error()) return;

        std::string sym(sym_sv);
        uint64_t first_id = sj_get_uint64(U_val.value_unsafe());
        uint64_t final_id = sj_get_uint64(u_val.value_unsafe());

        venue_quote_t quote{};
        bool emit_quote = false;
        size_t n_bids = 0, n_asks = 0;

        {
            std::lock_guard<std::mutex> lock(state_.books_mtx);
            auto& book = state_.books[sym];

            if (book.ready && first_id <= book.last_update_id + 1) {
                auto bids_arr = data_obj["b"].get_array();
                if (!bids_arr.error()) {
                    for (auto lvl : bids_arr.value_unsafe()) {
                        auto arr = lvl.get_array().value_unsafe();
                        auto it = arr.begin();
                        auto px_elem = (*it).value_unsafe(); ++it;
                        auto qty_elem = (*it).value_unsafe();
                        double px = sj_get_double(px_elem);
                        double qty = sj_get_double(qty_elem);
                        if (qty == 0.0) book.bids.erase(px);
                        else book.bids[px] = qty;
                        n_bids++;
                    }
                }
                auto asks_arr = data_obj["a"].get_array();
                if (!asks_arr.error()) {
                    for (auto lvl : asks_arr.value_unsafe()) {
                        auto arr = lvl.get_array().value_unsafe();
                        auto it = arr.begin();
                        auto px_elem = (*it).value_unsafe(); ++it;
                        auto qty_elem = (*it).value_unsafe();
                        double px = sj_get_double(px_elem);
                        double qty = sj_get_double(qty_elem);
                        if (qty == 0.0) book.asks.erase(px);
                        else book.asks[px] = qty;
                        n_asks++;
                    }
                }
                book.last_update_id = final_id;
            }

            if (state_.cb_quote && book.ready && !book.bids.empty() && !book.asks.empty()) {
                quote.venue_id = state_.venue_id;
                quote.instrument_id = inst_id;
                if (entry) {
                    std::memcpy(quote.symbol, entry->venue_sym, entry->venue_sym_len + 1);
                    std::memcpy(quote.canonical, entry->canonical, entry->canonical_len + 1);
                } else {
                    strncpy(quote.symbol, sym.c_str(), sizeof(quote.symbol) - 1);
                    std::string canon = symbol_from_venue(sym);
                    strncpy(quote.canonical, canon.c_str(), sizeof(quote.canonical) - 1);
                }
                quote.bid = book.bids.begin()->first;
                quote.bid_size = book.bids.begin()->second;
                quote.ask = book.asks.begin()->first;
                quote.ask_size = book.asks.begin()->second;
                quote.ts_local = timer::mono_ns();
                fill_quote_indices(quote, entry);
                emit_quote = true;
            }
        }

        if (state_.cb_depth) {
            venue_depth_t depth{};
            depth.venue_id = state_.venue_id;
            depth.instrument_id = inst_id;
            if (entry) {
                std::memcpy(depth.symbol, entry->venue_sym, entry->venue_sym_len + 1);
                std::memcpy(depth.canonical, entry->canonical, entry->canonical_len + 1);
            } else {
                strncpy(depth.symbol, sym.c_str(), sizeof(depth.symbol) - 1);
                std::string canon = symbol_from_venue(sym);
                strncpy(depth.canonical, canon.c_str(), sizeof(depth.canonical) - 1);
            }
            depth.is_snapshot = 0;
            depth.update_id = final_id;
            depth.ts_local = timer::mono_ns();
            depth.n_bids = n_bids;
            depth.n_asks = n_asks;
            state_.cb_depth(&depth, state_.cb_depth_user);
        }
        if (emit_quote) state_.cb_quote(&quote, state_.cb_quote_user);
        return;
    }

    // === Book Ticker ===
    // For raw bookTicker format (detected by "u" as first key), need fresh parse
    bool is_quote = (event_type == "bookTicker") || is_bookTicker_raw;

    if (is_quote && state_.cb_quote) {
        // Re-parse document for bookTicker fields
        doc_result = parser.iterate(padded);
        if (doc_result.error()) return;
        doc = std::move(doc_result).value_unsafe();
        auto obj_result = doc.get_object();
        if (obj_result.error()) return;
        data_obj = obj_result.value_unsafe();
        venue_quote_t quote{};
        quote.venue_id = state_.venue_id;

        auto sym_val = data_obj["s"].get_string();
        if (sym_val.error()) return;
        std::string_view sym_sv = sym_val.value_unsafe();

        const auto* entry = state_.sym_cache.lookup(sym_sv);
        if (entry) {
            quote.instrument_id = entry->instrument_id;
            std::memcpy(quote.symbol, entry->venue_sym, entry->venue_sym_len + 1);
            std::memcpy(quote.canonical, entry->canonical, entry->canonical_len + 1);
        } else {
            quote.instrument_id = -1;
            fast_parse::copy_to_buffer(sym_sv, quote.symbol, sizeof(quote.symbol));
            std::string canon = symbol_from_venue(std::string(sym_sv));
            strncpy(quote.canonical, canon.c_str(), sizeof(quote.canonical) - 1);
        }
        fill_quote_indices(quote, entry);

        auto bid_val = data_obj["b"];
        auto bid_sz_val = data_obj["B"];
        auto ask_val = data_obj["a"];
        auto ask_sz_val = data_obj["A"];

        quote.bid = sj_get_double(bid_val.value_unsafe());
        quote.bid_size = sj_get_double(bid_sz_val.value_unsafe());
        quote.ask = sj_get_double(ask_val.value_unsafe());
        quote.ask_size = sj_get_double(ask_sz_val.value_unsafe());
        quote.ts_local = timer::mono_ns();
        state_.cb_quote(&quote, state_.cb_quote_user);
        return;
    }

    // === User Stream (nlohmann fallback) ===
    if (event_type == "outboundAccountPosition" || event_type == "executionReport") {
        try {
            auto j = json::parse(msg.begin(), msg.end());
            json data = j.contains("data") ? j["data"] : j;
            handle_user_stream(event_type, data);
        } catch (...) {}
    }
}

// =============================================================================
// REST Trading
// =============================================================================
int BinanceAdapter::place_market_rest(const std::string& bn_sym, const char* side,
                                       double qty, venue_fill_t* out) {
    uint64_t ts = server_time_ms();
    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";

    char query[512];
    int qlen = snprintf(query, sizeof(query),
        "symbol=%s&side=%s&type=MARKET&quantity=%.8f&recvWindow=5000&timestamp=%llu",
        bn_sym.c_str(), side_str, qty, (unsigned long long)ts);

    std::string sig = sign_query(std::string(query, qlen));
    qlen += snprintf(query + qlen, sizeof(query) - qlen, "&signature=%s", sig.c_str());

    char url[768];
    snprintf(url, sizeof(url), "%s/api/v3/order?%s", state_.rest_url.c_str(), query);

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    if (http_post(url, headers, "", resp, hft_order_options()) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!doc["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    strncpy(out->symbol, bn_sym.c_str(), sizeof(out->symbol) - 1);
    strncpy(out->side, side, sizeof(out->side) - 1);

    std::string_view exec_qty_sv, cum_quote_sv;
    if (!doc["executedQty"].get_string().get(exec_qty_sv))
        fast_parse::parse_double(exec_qty_sv, out->size);
    if (!doc["cummulativeQuoteQty"].get_string().get(cum_quote_sv)) {
        double cum_quote = 0.0;
        fast_parse::parse_double(cum_quote_sv, cum_quote);
        out->price = (out->size > 0) ? cum_quote / out->size : 0.0;
    }
    out->ts_local = timer::mono_ns();
    return 0;
}

bool BinanceAdapter::parse_ws_fill(const std::string& response, const std::string& bn_sym,
                                    const char* side, venue_fill_t* out) {
    try {
        auto j = json::parse(response);
        if (!j.contains("result")) return false;
        auto& r = j["result"];

        out->venue_id = state_.venue_id;
        if (r.contains("orderId"))
            snprintf(out->order_id, sizeof(out->order_id), "%lld",
                     (long long)r["orderId"].get<int64_t>());
        strncpy(out->symbol, bn_sym.c_str(), sizeof(out->symbol) - 1);
        strncpy(out->side, side, sizeof(out->side) - 1);

        if (r.contains("executedQty"))
            out->size = std::stod(r["executedQty"].get<std::string>());
        if (r.contains("cummulativeQuoteQty") && out->size > 0) {
            double cum_quote = std::stod(r["cummulativeQuoteQty"].get<std::string>());
            out->price = cum_quote / out->size;
        }
        out->ts_local = timer::mono_ns();
        return true;
    } catch (...) {
        return false;
    }
}

int BinanceAdapter::place_market_impl(const char* symbol, const char* side,
                                       double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000)) { emit_error("order rejected: stale feed"); return -1; }
    if (!check_drift(5000)) { emit_error("order rejected: clock drift"); return -1; }
    if (!rest_allow()) { emit_error("order rejected: rate limit"); return -1; }
    sleep_backoff();

    std::string bn_sym = symbol_to_venue(symbol);

    double adj_qty = size, ref_price = 0.0;
    {
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        auto it = state_.books.find(bn_sym);
        if (it != state_.books.end() && it->second.ready) {
            if (strcmp(side, "buy") == 0 && !it->second.asks.empty())
                ref_price = it->second.asks.begin()->first;
            else if (!it->second.bids.empty())
                ref_price = it->second.bids.begin()->first;
        }
    }
    if (!validate_order(bn_sym, size, ref_price, &adj_qty)) {
        emit_error("order rejected: validation failed");
        return -1;
    }

    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";

    // Try WS API first
    if (ws_api_enabled_.load() && ws_api_ && ws_api_->is_connected()) {
        std::string ws_sym = bn_sym;
        for (char& c : ws_sym) c = std::toupper(c);

        std::promise<std::pair<bool, std::string>> promise;
        auto future = promise.get_future();

        ws_api_->place_market_order(ws_sym, side_str, adj_qty,
            [&promise](bool success, const std::string& response) {
                promise.set_value({success, response});
            });

        // 5s timeout: Binance can take 3-10s under high load
        if (future.wait_for(std::chrono::seconds(5)) == std::future_status::ready) {
            auto [success, response] = future.get();
            if (success && parse_ws_fill(response, bn_sym, side, out)) {
                ws_orders_sent_.fetch_add(1);
                log_event("binance", "ws_order_ack", "id=%s", out->order_id);
                return 0;
            }
        }
        ws_orders_fallback_.fetch_add(1);
    }

    // REST fallback
    return place_market_rest(bn_sym, side, adj_qty, out);
}

int BinanceAdapter::place_limit_impl(const char* symbol, const char* side,
                                      double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000)) { emit_error("limit rejected: stale feed"); return -1; }
    if (!check_drift(5000)) { emit_error("limit rejected: clock drift"); return -1; }
    if (!rest_allow()) { emit_error("limit rejected: rate limit"); return -1; }
    sleep_backoff();

    std::string bn_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, price, &adj_qty)) {
        emit_error("limit rejected: validation failed");
        return -1;
    }

    uint64_t ts = server_time_ms();
    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";

    char query[512];
    int qlen = snprintf(query, sizeof(query),
        "symbol=%s&side=%s&type=LIMIT&timeInForce=GTC&quantity=%.8f&price=%.8f&recvWindow=5000&timestamp=%llu",
        bn_sym.c_str(), side_str, adj_qty, price, (unsigned long long)ts);

    std::string sig = sign_query(std::string(query, qlen));
    qlen += snprintf(query + qlen, sizeof(query) - qlen, "&signature=%s", sig.c_str());

    char url[768];
    snprintf(url, sizeof(url), "%s/api/v3/order?%s", state_.rest_url.c_str(), query);

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    if (http_post(url, headers, "", resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!doc["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    strncpy(out->symbol, bn_sym.c_str(), sizeof(out->symbol) - 1);
    strncpy(out->side, side, sizeof(out->side) - 1);
    strncpy(out->type, "limit", sizeof(out->type) - 1);

    std::string_view status_sv;
    if (!doc["status"].get_string().get(status_sv))
        fast_parse::copy_to_buffer(status_sv, out->status, sizeof(out->status));

    out->price = price;
    out->size = adj_qty;
    out->filled = 0;
    out->ts_local = timer::mono_ns();
    return 0;
}

// =============================================================================
// IOC/FOK Order Execution
// =============================================================================
int BinanceAdapter::place_limit_tif_rest(const std::string& bn_sym, const char* side,
                                          double qty, double price, const char* tif,
                                          venue_fill_t* out) {
    uint64_t ts = server_time_ms();
    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";

    char query[512];
    int qlen = snprintf(query, sizeof(query),
        "symbol=%s&side=%s&type=LIMIT&timeInForce=%s&quantity=%.8f&price=%.8f&recvWindow=5000&timestamp=%llu",
        bn_sym.c_str(), side_str, tif, qty, price, (unsigned long long)ts);

    std::string sig = sign_query(std::string(query, qlen));
    qlen += snprintf(query + qlen, sizeof(query) - qlen, "&signature=%s", sig.c_str());

    char url[768];
    snprintf(url, sizeof(url), "%s/api/v3/order?%s", state_.rest_url.c_str(), query);

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    if (http_post(url, headers, "", resp, hft_order_options()) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        log_event("binance", "order_failed", "tif=%s status=%ld body=%s",
                  tif, resp.status, resp.body.substr(0, 200).c_str());
        return -1;
    }
    decay_backoff();

    auto& parser = get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    // Check order status - FOK will be EXPIRED if not fully filled
    std::string_view status_sv;
    if (!doc["status"].get_string().get(status_sv)) {
        if (status_sv == "EXPIRED" || status_sv == "REJECTED") {
            log_event("binance", "order_expired", "tif=%s status=%.*s",
                      tif, (int)status_sv.size(), status_sv.data());
            return -1;  // Order was not filled (FOK failed or IOC got nothing)
        }
    }

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!doc["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    strncpy(out->symbol, bn_sym.c_str(), sizeof(out->symbol) - 1);
    strncpy(out->side, side, sizeof(out->side) - 1);

    std::string_view exec_qty_sv, cum_quote_sv;
    if (!doc["executedQty"].get_string().get(exec_qty_sv))
        fast_parse::parse_double(exec_qty_sv, out->size);
    if (!doc["cummulativeQuoteQty"].get_string().get(cum_quote_sv)) {
        double cum_quote = 0.0;
        fast_parse::parse_double(cum_quote_sv, cum_quote);
        out->price = (out->size > 0) ? cum_quote / out->size : 0.0;
    }
    out->ts_local = timer::mono_ns();

    log_event("binance", "order_filled", "tif=%s qty=%.8f avg_px=%.8f",
              tif, out->size, out->price);
    return 0;
}

int BinanceAdapter::place_ioc_impl(const char* symbol, const char* side,
                                    double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000)) { emit_error("ioc rejected: stale feed"); return -1; }
    if (!check_drift(5000)) { emit_error("ioc rejected: clock drift"); return -1; }
    if (!rest_allow()) { emit_error("ioc rejected: rate limit"); return -1; }
    sleep_backoff();

    std::string bn_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, price, &adj_qty)) {
        emit_error("ioc rejected: validation failed");
        return -1;
    }

    return place_limit_tif_rest(bn_sym, side, adj_qty, price, "IOC", out);
}

int BinanceAdapter::place_fok_impl(const char* symbol, const char* side,
                                    double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000)) { emit_error("fok rejected: stale feed"); return -1; }
    if (!check_drift(5000)) { emit_error("fok rejected: clock drift"); return -1; }
    if (!rest_allow()) { emit_error("fok rejected: rate limit"); return -1; }
    sleep_backoff();

    std::string bn_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, price, &adj_qty)) {
        emit_error("fok rejected: validation failed");
        return -1;
    }

    return place_limit_tif_rest(bn_sym, side, adj_qty, price, "FOK", out);
}

int BinanceAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    std::string query = "timestamp=" + std::to_string(timer::wall_ms());
    std::string sig = sign_query(query);
    query += "&signature=" + sig;

    std::string url = state_.rest_url + "/api/v3/account?" + query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    if (http_get(url.c_str(), headers, resp) != 0 || resp.status != 200) return -1;

    try {
        auto j = json::parse(resp.body);
        size_t count = 0;
        for (auto& b : j["balances"]) {
            if (count >= max) break;
            double free = std::stod(b["free"].get<std::string>());
            double locked = std::stod(b["locked"].get<std::string>());
            if (free > 0.0 || locked > 0.0) {
                out[count].venue_id = state_.venue_id;
                strncpy(out[count].currency, b["asset"].get<std::string>().c_str(),
                        sizeof(out[count].currency) - 1);
                out[count].free = free;
                out[count].locked = locked;
                out[count].total = free + locked;
                out[count].ts_local = timer::mono_ns();
                count++;
            }
        }
        *n = count;
        return 0;
    } catch (...) { return -1; }
}

int BinanceAdapter::get_balance_impl(const char* ccy, double* free, double* locked) {
    venue_balance_t balances[100];
    size_t n = 0;
    if (get_balances_impl(balances, 100, &n) != 0) return -1;
    for (size_t i = 0; i < n; ++i) {
        if (strcmp(balances[i].currency, ccy) == 0) {
            *free = balances[i].free;
            *locked = balances[i].locked;
            return 0;
        }
    }
    *free = 0.0;
    *locked = 0.0;
    return 0;
}

int BinanceAdapter::cancel_order_impl(const char* /*order_id*/) { return -1; }

int BinanceAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    std::string query = "timestamp=" + std::to_string(timer::wall_ms());
    std::string sig = sign_query(query);
    query += "&signature=" + sig;

    std::string url = state_.rest_url + "/api/v3/openOrders?" + query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    if (http_get(url.c_str(), headers, resp) != 0 || resp.status != 200) return -1;

    try {
        auto j = json::parse(resp.body);
        size_t count = 0;
        for (auto& o : j) {
            if (count >= max) break;
            out[count].venue_id = state_.venue_id;
            snprintf(out[count].order_id, sizeof(out[count].order_id), "%lld",
                     (long long)o["orderId"].get<int64_t>());
            strncpy(out[count].symbol, o["symbol"].get<std::string>().c_str(),
                    sizeof(out[count].symbol) - 1);
            strncpy(out[count].side, o["side"].get<std::string>().c_str(),
                    sizeof(out[count].side) - 1);
            strncpy(out[count].status, o["status"].get<std::string>().c_str(),
                    sizeof(out[count].status) - 1);
            out[count].price = std::stod(o["price"].get<std::string>());
            out[count].size = std::stod(o["origQty"].get<std::string>());
            out[count].filled = std::stod(o["executedQty"].get<std::string>());
            out[count].ts_local = timer::mono_ns();
            count++;
        }
        *n = count;
        return 0;
    } catch (...) { return -1; }
}

int BinanceAdapter::subscribe_impl(const char**, size_t, int) { return -1; }
int BinanceAdapter::unsubscribe_impl(const char**, size_t, int) { return -1; }
int BinanceAdapter::subscribe_all_impl(const char*, int) { return -1; }

// =============================================================================
// Async Order Implementation (True non-blocking via WS API)
// =============================================================================

// Context for tracking async order and invoking callback
struct AsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    std::string bn_sym;
    std::string side;
};

async_order_t* BinanceAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                        double size, on_async_order_cb cb, void* user) {
    // Pre-flight checks (synchronous validation)
    if (!ws_api_enabled_.load() || !ws_api_ || !ws_api_->is_connected()) {
        log_event("binance", "async_market", "WS API not available, use sync path");
        return nullptr;
    }

    if (feed_stale(5000)) {
        emit_error("async order rejected: stale feed");
        return nullptr;
    }

    if (!check_drift(5000)) {
        emit_error("async order rejected: clock drift");
        return nullptr;
    }

    std::string bn_sym = symbol_to_venue(symbol);

    // Validate and adjust quantity
    double adj_qty = size;
    double ref_price = 0.0;
    {
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        auto it = state_.books.find(bn_sym);
        if (it != state_.books.end() && it->second.ready) {
            if (strcmp(side, "buy") == 0 && !it->second.asks.empty())
                ref_price = it->second.asks.begin()->first;
            else if (!it->second.bids.empty())
                ref_price = it->second.bids.begin()->first;
        }
    }

    if (!validate_order(bn_sym, size, ref_price, &adj_qty)) {
        emit_error("async order rejected: validation failed");
        return nullptr;
    }

    // Create async order handle
    static std::atomic<uint64_t> s_order_id{1};
    async_order_t* order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    order->status = ASYNC_ORDER_PENDING;
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

    // Create context for callback
    auto* ctx = new AsyncOrderContext{order, cb, user, bn_sym, side};

    // Submit to WS API (non-blocking)
    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";
    std::string ws_sym = bn_sym;
    for (char& c : ws_sym) c = std::toupper(c);

    ws_api_->place_market_order(ws_sym, side_str, adj_qty,
        [this, ctx](bool success, const std::string& response) {
            // This callback runs on IO thread
            ctx->order->complete_time_ns = timer::mono_ns();

            if (success && parse_ws_fill(response, ctx->bn_sym, ctx->side.c_str(), &ctx->order->fill)) {
                ctx->order->status = ASYNC_ORDER_FILLED;
                ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                log_event("binance", "async_fill", "id=%s price=%.8f size=%.8f",
                          ctx->order->fill.order_id, ctx->order->fill.price, ctx->order->fill.size);
            } else {
                ctx->order->status = ASYNC_ORDER_REJECTED;
                ctx->order->error_msg = "WS API order failed or no fill";
                log_event("binance", "async_reject", "response=%s", response.c_str());
            }

            // Invoke user callback if provided
            if (ctx->callback) {
                ctx->callback(ctx->order, ctx->user);
            }

            delete ctx;
        });

    log_event("binance", "async_submit", "id=%llu sym=%s side=%s qty=%.8f",
              (unsigned long long)order->id, bn_sym.c_str(), side, adj_qty);

    return order;
}

async_order_t* BinanceAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                     double size, double price,
                                                     on_async_order_cb cb, void* user) {
    // For now, IOC async falls back to sync path wrapped
    // TODO: Implement true async IOC via WS API when Binance supports it
    log_event("binance", "ioc_async", "NOT IMPLEMENTED - use sync path");
    (void)symbol; (void)side; (void)size; (void)price; (void)cb; (void)user;
    return nullptr;
}

void BinanceAdapter::on_disconnect() {
    if (ws_api_) {
        ws_api_enabled_.store(false);
        ws_api_->disconnect();
        log_event("binance", "ws_api_stats", "sent=%llu fallback=%llu",
                  (unsigned long long)ws_orders_sent_.load(),
                  (unsigned long long)ws_orders_fallback_.load());
    }
}

} // namespace adapter

// =============================================================================
// C Factory Function
// =============================================================================
venue_stream_t* binance_stream_create(const venue_config_t* cfg) {
    using namespace adapter;

    auto* stream = create_adapter_stream<BinanceAdapter>(cfg, "binance");
    WIRE_ADAPTER_INTERFACE(stream, BinanceAdapter, binance);

    // Initialize WS API if credentials present
    auto* adapter = static_cast<BinanceAdapter*>(stream->state);
    auto& state = adapter->get_state();
    if (!state.api_key.empty() && !state.api_secret.empty() && state.ioc) {
        // WS API initialization happens in connect_impl after ioc is ready
    }

    return stream;
}
