// gateio_adapter.cpp - Gate.io adapter implementation (~300 lines, down from 1308)

#include "gateio_adapter.h"
#include "../common/base_adapter_impl.h"
#include "../common/http_client.h"
#include "../common/http_helpers.h"
#include "../common/json_helpers.h"
#include "../common/rest_helpers.h"
#include "../common/fast_parser.h"
#include "../common/fast_format.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "./gateio_in_ws.h"
#include <nlohmann/json.hpp>
#include <openssl/sha.h>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {

DEFINE_ADAPTER_TRAMPOLINES(GateioAdapter, gateio)

// Thread-local DOM parser: Use fast_json::get_dom_parser() from fast_parser.h

std::string GateioAdapter::sign_request(const std::string& method, const std::string& path,
                                         const std::string& query, const std::string& body) {
    // Fast timestamp formatting without allocation
    auto ts = fast_fmt::u64(timer::wall_ms() / 1000);

    // Hash body with SHA512
    unsigned char body_hash[SHA512_DIGEST_LENGTH];
    SHA512((const unsigned char*)body.data(), body.size(), body_hash);

    // Fast hex conversion using lookup table (avoids snprintf loop)
    auto body_hash_hex = fast_fmt::sha512_to_hex(body_hash);

    // Build sign string
    char sign_buf[512];
    int len = snprintf(sign_buf, sizeof(sign_buf), "%s\n%s\n%s\n%.*s\n%.*s",
                       method.c_str(), path.c_str(), query.c_str(),
                       (int)body_hash_hex.size(), body_hash_hex.data(),
                       (int)ts.size(), ts.data());
    return auth::hmac_sha512_hex(state_.api_secret, std::string(sign_buf, len));
}

std::vector<std::string> GateioAdapter::auth_headers(const std::string& method, const std::string& path,
                                                      const std::string& query, const std::string& body) {
    auto ts = fast_fmt::u64(timer::wall_ms() / 1000);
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

std::string GateioAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    if (symbols.empty()) return "";

    uint64_t ts = timer::wall_ms() / 1000;

    // Collect all Gate.io symbols
    std::vector<std::string> gt_syms;
    gt_syms.reserve(symbols.size());
    for (const auto& sym : symbols) {
        gt_syms.push_back(symbol_to_venue(sym));
    }

    // Build one message per channel type with ALL symbols batched
    // Gate.io accepts arrays of symbols in the payload
    std::vector<std::string> messages;

    if (channels & CHANNEL_QUOTES) {
        json msg;
        msg["time"] = ts;
        msg["channel"] = "spot.book_ticker";  // 10ms updates vs 1000ms for spot.tickers
        msg["event"] = "subscribe";
        msg["payload"] = gt_syms;
        messages.push_back(msg.dump());
    }

    if (channels & CHANNEL_TRADES) {
        json msg;
        msg["time"] = ts;
        msg["channel"] = "spot.trades";
        msg["event"] = "subscribe";
        msg["payload"] = gt_syms;
        messages.push_back(msg.dump());
    }

    if (channels & CHANNEL_DEPTH) {
        // Depth requires per-symbol payload format: [symbol, depth, interval]
        // Using 20 levels with 20ms updates for deeper liquidity view
        for (const auto& gt_sym : gt_syms) {
            json msg;
            msg["time"] = ts;
            msg["channel"] = "spot.order_book";
            msg["event"] = "subscribe";
            msg["payload"] = json::array({gt_sym, "20", "100ms"});  // 20 levels, 100ms updates
            messages.push_back(msg.dump());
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
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp, 200)) return;
    decay_backoff();

    auto j = json_helpers::try_parse_logged(resp.body, "gateio", "exchangeInfo");
    if (!j) return;

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (const auto& item : *j) {
        CommonState::InstrumentMeta m;
        if (item.contains("min_quote_amount")) m.min_notional = std::stod(item["min_quote_amount"].get<std::string>());
        if (item.contains("min_base_amount")) m.min_qty = std::stod(item["min_base_amount"].get<std::string>());
        if (item.contains("amount_precision")) m.lot_step = std::pow(10, -item["amount_precision"].get<int>());
        state_.meta[item["id"].get<std::string>()] = m;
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
    if (!http_helpers::check_http_logged(http_get(url.c_str(), headers, resp), resp, 200,
                                          "gateio", "fees")) {
        return;
    }
    decay_backoff();

    auto j = json_helpers::try_parse_logged(resp.body, "gateio", "fees");
    if (!j) return;

    if (j->contains("taker_fee")) {
        state_.taker_fee_bps = std::stod((*j)["taker_fee"].get<std::string>()) * BPS_SCALE;
    }
    if (j->contains("maker_fee")) {
        state_.maker_fee_bps = std::stod((*j)["maker_fee"].get<std::string>()) * BPS_SCALE;
    }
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
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp, 200)) return 0;
    auto result = json_helpers::try_parse(resp.body);
    if (!result) return 0;
    return (*result)["server_time"].get<int64_t>() * 1000;
}

void GateioAdapter::handle_ws_message(std::string_view msg) {
    GateioWsIn::handle_message(*this, msg);
}

int GateioAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);
    std::string path = "/api/v4/spot/accounts";
    auto headers = auth_headers("GET", path);
    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get((state_.rest_url + path).c_str(), headers, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (auto& item : *j) {
        if (count >= max) break;
        double avail = std::stod(item["available"].get<std::string>());
        double locked = std::stod(item["locked"].get<std::string>());
        if (avail > 0.0 || locked > 0.0) {
            out[count].venue_id = state_.venue_id;
            rest_helpers::safe_strcpy(out[count].currency, item["currency"].get<std::string>());
            out[count].free = avail;
            out[count].locked = locked;
            out[count].total = avail + locked;
            out[count].ts_local = timer::mono_ns();
            count++;
        }
    }
    *n = count;
    return 0;
}

// get_balance_impl: Uses default from BaseAdapter (note: removed redundant mutex lock)

int GateioAdapter::place_market_impl(const char* symbol, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!rest_allow()) return rest_helpers::clear_and_fail(out);
    std::string gt_sym = symbol_to_venue(symbol);

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("currency_pair", gt_sym);
    jb.add_string_literal("type", "market");
    jb.add_string_literal("side", side);
    jb.add_string("amount", fast_fmt::qty(size));
    std::string body_str(jb.finish());
    std::string path = "/api/v4/spot/orders";
    auto headers = auth_headers("POST", path, "", body_str);

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post((state_.rest_url + path).c_str(), headers, body_str, resp), resp, 201)) {
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_and_fail(out);

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, (*j)["id"].get<std::string>());
    rest_helpers::safe_strcpy(out->symbol, gt_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->size = size;
    out->ts_local = timer::mono_ns();
    return 0;
}

int GateioAdapter::place_limit_impl(const char* symbol, const char* side, double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!rest_allow()) return rest_helpers::clear_and_fail(out);
    std::string gt_sym = symbol_to_venue(symbol);

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("currency_pair", gt_sym);
    jb.add_string_literal("type", "limit");
    jb.add_string_literal("side", side);
    jb.add_string("amount", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    std::string body_str(jb.finish());
    std::string path = "/api/v4/spot/orders";
    auto headers = auth_headers("POST", path, "", body_str);

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post((state_.rest_url + path).c_str(), headers, body_str, resp), resp, 201)) {
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) return rest_helpers::clear_and_fail(out);

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, (*j)["id"].get<std::string>());
    rest_helpers::safe_strcpy(out->symbol, gt_sym);
    rest_helpers::safe_strcpy(out->side, side);
    rest_helpers::safe_strcpy(out->type, "limit");
    out->price = price;
    out->size = size;
    out->ts_local = timer::mono_ns();
    return 0;
}

int GateioAdapter::place_ioc_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!rest_allow()) return rest_helpers::clear_and_fail(out);
    std::string gt_sym = symbol_to_venue(symbol);

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("currency_pair", gt_sym);
    jb.add_string_literal("type", "limit");
    jb.add_string_literal("side", side);
    jb.add_string("amount", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("time_in_force", "ioc");
    std::string body_str(jb.finish());
    std::string path = "/api/v4/spot/orders";
    auto headers = auth_headers("POST", path, "", body_str);

    HttpResponse resp;
    if (!http_helpers::check_http_logged(http_post((state_.rest_url + path).c_str(), headers, body_str, resp), resp, 201,
                                          "gateio", "place_ioc")) {
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse_logged(resp.body, "gateio", "place_ioc");
    if (!j) return rest_helpers::clear_and_fail(out);

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, (*j)["id"].get<std::string>());
    rest_helpers::safe_strcpy(out->symbol, gt_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->price = price;
    out->size = size;  // Requested size; actual fill may be partial
    out->ts_local = timer::mono_ns();
    log_event("gateio", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              gt_sym.c_str(), side, size, price);
    return 0;
}

int GateioAdapter::place_fok_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!rest_allow()) return rest_helpers::clear_and_fail(out);
    std::string gt_sym = symbol_to_venue(symbol);

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("currency_pair", gt_sym);
    jb.add_string_literal("type", "limit");
    jb.add_string_literal("side", side);
    jb.add_string("amount", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("time_in_force", "fok");
    std::string body_str(jb.finish());
    std::string path = "/api/v4/spot/orders";
    auto headers = auth_headers("POST", path, "", body_str);

    HttpResponse resp;
    int ret = http_post((state_.rest_url + path).c_str(), headers, body_str, resp);
    if (!http_helpers::check_http_result(ret, resp, 201)) {
        // FOK rejected - order could not be completely filled
        log_event("gateio", "place_fok_rejected", "sym=%s status=%ld", gt_sym.c_str(), resp.status);
        return rest_helpers::clear_and_fail(out);
    }

    auto j = json_helpers::try_parse_logged(resp.body, "gateio", "place_fok");
    if (!j) return rest_helpers::clear_and_fail(out);

    // Check if FOK was cancelled due to insufficient liquidity
    if (j->contains("finish_as") && (*j)["finish_as"].get<std::string>() == "fok") {
        log_event("gateio", "place_fok_rejected", "sym=%s reason=insufficient_liquidity", gt_sym.c_str());
        return rest_helpers::clear_and_fail(out);
    }

    out->venue_id = state_.venue_id;
    rest_helpers::safe_strcpy(out->order_id, (*j)["id"].get<std::string>());
    rest_helpers::safe_strcpy(out->symbol, gt_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->price = price;
    out->size = size;  // FOK fills completely or not at all
    out->ts_local = timer::mono_ns();
    log_event("gateio", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              gt_sym.c_str(), side, size, price);
    return 0;
}

int GateioAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    (void)order_id;
    return -1;
}
int GateioAdapter::get_open_orders_impl(venue_order_t*, size_t, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    *n = 0;
    return -1;
}
} // namespace adapter

venue_stream_t* gateio_stream_create(const venue_config_t* cfg) {
    using namespace adapter;
    auto* stream = create_adapter_stream<GateioAdapter>(cfg, "gateio");
    WIRE_ADAPTER_INTERFACE(stream, GateioAdapter, gateio);
    return stream;
}
