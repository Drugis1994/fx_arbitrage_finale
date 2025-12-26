// kucoin_adapter.cpp - KuCoin adapter implementation
// Refactored using BaseAdapter CRTP (~400 lines, down from 1442)

#include "kucoin_adapter.h"
#include "../common/base_adapter_impl.h"
#include "../common/http_client.h"
#include "../common/fast_parser.h"
#include "../common/fast_format.h"
#include "../common/json_helpers.h"
#include "../common/http_helpers.h"
#include "../common/rest_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "registry/symbol_limits_registry.h"
#include "./kucoin_in_ws.h"
#include <nlohmann/json.hpp>
#include <random>
#include <unordered_set>
#include <cmath>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {

// =============================================================================
// C Interface Trampolines
// =============================================================================
DEFINE_ADAPTER_TRAMPOLINES(KucoinAdapter, kucoin)

// Thread-local DOM parser: Use fast_json::get_dom_parser() from fast_parser.h

// =============================================================================
// Helper Functions
// =============================================================================

static std::string generate_uuid() {
    std::random_device rd;
    std::mt19937_64 gen(rd());
    std::uniform_int_distribution<uint64_t> dis;
    char buf[48];
    uint64_t a = dis(gen), b = dis(gen);
    snprintf(buf, sizeof(buf), "%08x-%04x-%04x-%04x-%012llx",
             (uint32_t)(a >> 32), (uint16_t)((a >> 16) & 0xFFFF),
             (uint16_t)(a & 0xFFFF) | 0x4000,
             (uint16_t)((b >> 48) & 0x3FFF) | 0x8000,
             (unsigned long long)(b & 0xFFFFFFFFFFFFULL));
    return buf;
}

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
// Exchange Info & Fees
// =============================================================================

void KucoinAdapter::load_trading_fees() {
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        log_event("kucoin", "fees_skipped", "no API credentials");
        return;
    }
    if (!rest_allow()) return;

    std::string path = "/api/v1/base-fee";
    std::string url = state_.rest_url + path;
    auto headers = auth_headers("GET", path, "");

    HttpResponse resp;
    int ret = http_get(url.c_str(), headers, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        log_event("kucoin", "fees_failed", "status=%ld", resp.status);
        return;
    }
    decay_backoff();

    auto j = json_helpers::try_parse_logged(resp.body, "kucoin", "fees");
    if (!j || (*j)["code"].get<std::string>() != "200000") {
        if (j) log_event("kucoin", "fees_error", "%s", j->dump().c_str());
        return;
    }

    auto& data = (*j)["data"];
    double taker = std::stod(data["takerFeeRate"].get<std::string>());
    double maker = std::stod(data["makerFeeRate"].get<std::string>());
    state_.taker_fee_bps = taker * BPS_SCALE;
    state_.maker_fee_bps = maker * BPS_SCALE;
    log_event("kucoin", "fees_loaded", "taker=%.2f maker=%.2f bps",
              state_.taker_fee_bps, state_.maker_fee_bps);
}

void KucoinAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;

    std::string url = state_.rest_url + "/api/v2/symbols";
    HttpResponse resp;
    int ret = http_get(url.c_str(), {}, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        log_event("kucoin", "exchange_info_failed", "status=%ld", resp.status);
        return;
    }
    decay_backoff();

    auto j = json_helpers::try_parse_logged(resp.body, "kucoin", "symbols");
    if (!j || (*j)["code"].get<std::string>() != "200000" || !j->contains("data")) return;

    // Build lookup set for wanted symbols
    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) {
        wanted.insert(symbol_to_venue(sym));
    }

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (const auto& sym_info : (*j)["data"]) {
        if (!sym_info.contains("symbol")) continue;
        std::string sym = sym_info["symbol"].get<std::string>();
        if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

        CommonState::InstrumentMeta m;

        // KuCoin provides these fields directly
        if (sym_info.contains("baseMinSize")) {
            m.min_qty = std::stod(sym_info["baseMinSize"].get<std::string>());
        }
        if (sym_info.contains("baseMaxSize")) {
            m.max_qty = std::stod(sym_info["baseMaxSize"].get<std::string>());
        }
        if (sym_info.contains("baseIncrement")) {
            m.lot_step = std::stod(sym_info["baseIncrement"].get<std::string>());
        }
        if (sym_info.contains("priceIncrement")) {
            m.price_tick = std::stod(sym_info["priceIncrement"].get<std::string>());
        }
        if (sym_info.contains("quoteMinSize")) {
            m.min_notional = std::stod(sym_info["quoteMinSize"].get<std::string>());
        }

        state_.meta[sym] = m;

        // Push to risk controller
        std::string canonical = symbol_from_venue(sym);
        if (!canonical.empty()) {
            // Calculate precision from tick/step sizes
            int price_prec = 8, qty_prec = 8;
            if (m.price_tick > 0.0) {
                price_prec = (int)(-std::log10(m.price_tick) + 0.5);
                if (price_prec < 0) price_prec = 0;
                if (price_prec > 8) price_prec = 8;
            }
            if (m.lot_step > 0.0) {
                qty_prec = (int)(-std::log10(m.lot_step) + 0.5);
                if (qty_prec < 0) qty_prec = 0;
                if (qty_prec > 8) qty_prec = 8;
            }

            symbol_limits_t lim = {
                .min_qty = m.min_qty, .max_qty = m.max_qty,
                .step_size = m.lot_step, .min_notional = m.min_notional,
                .price_precision = price_prec, .qty_precision = qty_prec
            };
            symbol_limits_register(state_.venue_id, canonical.c_str(), &lim);
        }
    }
    log_event("kucoin", "metadata_loaded", "n=%zu", state_.meta.size());
}

// =============================================================================
// Time Synchronization
// =============================================================================

int64_t KucoinAdapter::fetch_server_time_ms() {
    if (!rest_allow()) return 0;

    std::string url = state_.rest_url + "/api/v1/timestamp";
    HttpResponse resp;

    uint64_t t0 = timer::wall_ms();
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp, 200)) {
        return 0;
    }
    uint64_t t1 = timer::wall_ms();

    auto j = json_helpers::try_parse(resp.body);
    if (j && (*j)["code"].get<std::string>() == "200000" && j->contains("data")) {
        int64_t server_ms = (*j)["data"].get<int64_t>();
        return server_ms + (int64_t)(t1 - t0) / 2;
    }
    return 0;
}

// =============================================================================
// Request Signing
// =============================================================================

std::string KucoinAdapter::sign_request(uint64_t timestamp, const std::string& method,
                                         const std::string& path, const std::string& body) {
    // Fast prehash building
    char prehash_buf[512];
    size_t pos = snprintf(prehash_buf, sizeof(prehash_buf), "%llu", (unsigned long long)timestamp);
    size_t method_len = method.size();
    size_t path_len = path.size();
    size_t body_len = body.size();
    if (pos + method_len + path_len + body_len < sizeof(prehash_buf)) {
        memcpy(prehash_buf + pos, method.data(), method_len);
        pos += method_len;
        memcpy(prehash_buf + pos, path.data(), path_len);
        pos += path_len;
        memcpy(prehash_buf + pos, body.data(), body_len);
        pos += body_len;
        return auth::hmac_sha256_b64(state_.api_secret, std::string(prehash_buf, pos));
    }
    // Fallback for very long bodies
    std::string prehash;
    prehash.reserve(32 + method_len + path_len + body_len);
    prehash.append(prehash_buf, pos);
    prehash.append(method);
    prehash.append(path);
    prehash.append(body);
    return auth::hmac_sha256_b64(state_.api_secret, prehash);
}

std::vector<std::string> KucoinAdapter::auth_headers(const std::string& method,
                                                      const std::string& path,
                                                      const std::string& body) {
    uint64_t timestamp = timer::wall_ms();
    std::string sign = sign_request(timestamp, method, path, body);
    std::string passphrase_enc = auth::hmac_sha256_b64(state_.api_secret, state_.api_passphrase);

    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("KC-API-KEY", state_.api_key.c_str());
    hb.add("KC-API-SIGN", sign.c_str());
    hb.add("KC-API-TIMESTAMP", fast_fmt::u64(timestamp));
    hb.add("KC-API-PASSPHRASE", passphrase_enc.c_str());
    hb.add_literal("KC-API-KEY-VERSION: 2");
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

// =============================================================================
// WebSocket Message Handler (HOT PATH - simdjson DOM)
// =============================================================================

void KucoinAdapter::handle_ws_message(std::string_view msg) {
    KucoinWsIn::handle_message(*this, msg);
}

// =============================================================================
// REST Trading
// =============================================================================

int KucoinAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);

    // Use HF (High-Frequency) account for lower latency
    // See: https://www.kucoin.com/docs/rest/account/account/get-account-list-spot-margin-trade-hf
    std::string path = "/api/v1/accounts?type=trade_hf";
    std::string url = state_.rest_url + path;
    auto headers = auth_headers("GET", path, "");

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j || (*j)["code"].get<std::string>() != "200000") {
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    for (auto& acc : (*j)["data"]) {
        if (count >= max) break;
        std::string acc_type = acc["type"].get<std::string>();
        // Accept both "trade" (legacy) and "trade_hf" (high-frequency) accounts
        if (acc_type != "trade" && acc_type != "trade_hf") continue;

        double avail = std::stod(acc["available"].get<std::string>());
        double holds = std::stod(acc["holds"].get<std::string>());
        if (avail > 0.0 || holds > 0.0) {
            out[count].venue_id = state_.venue_id;
            rest_helpers::safe_strcpy(out[count].currency, acc["currency"].get<std::string>());
            out[count].free = avail;
            out[count].locked = holds;
            out[count].total = avail + holds;
            out[count].ts_local = timer::mono_ns();
            count++;
        }
    }
    *n = count;
    return 0;
}

// get_balance_impl: Uses default from BaseAdapter (note: removed redundant mutex lock)

int KucoinAdapter::place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty() || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string kc_sym = symbol_to_venue(sym);
    // HF (High-Frequency) endpoint for lower latency
    // See: https://www.kucoin.com/docs/rest/spot-trading/spot-hf-trade-pro-account/place-hf-order
    std::string path = "/api/v1/hf/orders";
    std::string client_oid = generate_uuid();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("clientOid", client_oid);
    jb.add_string("symbol", kc_sym);
    jb.add_string_literal("side", (strcmp(side, "buy") == 0) ? "buy" : "sell");
    jb.add_string_literal("type", "market");
    jb.add_string("size", fast_fmt::qty(size));
    std::string body_str(jb.finish());
    auto headers = auth_headers("POST", path, body_str);
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        return rest_helpers::clear_and_fail(out);
    }
    decay_backoff();

    auto j = json_helpers::try_parse(resp.body);
    if (!j || (*j)["code"].get<std::string>() != "200000") {
        return rest_helpers::clear_and_fail(out);
    }
    if (out) {
        out->venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out->order_id, (*j)["data"]["orderId"].get<std::string>());
        rest_helpers::safe_strcpy(out->symbol, kc_sym);
        rest_helpers::safe_strcpy(out->side, side);
        out->size = size;
        out->ts_local = timer::mono_ns();
    }
    return 0;
}

int KucoinAdapter::place_limit_impl(const char* sym, const char* side, double size,
                                     double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty() || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string kc_sym = symbol_to_venue(sym);
    // HF (High-Frequency) endpoint for lower latency
    std::string path = "/api/v1/hf/orders";
    std::string client_oid = generate_uuid();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("clientOid", client_oid);
    jb.add_string("symbol", kc_sym);
    jb.add_string_literal("side", (strcmp(side, "buy") == 0) ? "buy" : "sell");
    jb.add_string_literal("type", "limit");
    jb.add_string("size", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("timeInForce", "GTC");
    std::string body_str(jb.finish());
    auto headers = auth_headers("POST", path, body_str);
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        return rest_helpers::clear_and_fail(out);
    }
    decay_backoff();

    auto j = json_helpers::try_parse(resp.body);
    if (!j || (*j)["code"].get<std::string>() != "200000") {
        return rest_helpers::clear_and_fail(out);
    }
    if (out) {
        out->venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out->order_id, (*j)["data"]["orderId"].get<std::string>());
        rest_helpers::safe_strcpy(out->symbol, kc_sym);
        rest_helpers::safe_strcpy(out->side, side);
        rest_helpers::safe_strcpy(out->type, "limit");
        rest_helpers::safe_strcpy(out->status, "new");
        out->price = price;
        out->size = size;
        out->filled = 0;
        out->ts_local = timer::mono_ns();
    }
    return 0;
}

int KucoinAdapter::place_ioc_impl(const char* sym, const char* side, double size,
                                   double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty() || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string kc_sym = symbol_to_venue(sym);
    // HF (High-Frequency) endpoint for lower latency
    std::string path = "/api/v1/hf/orders";
    std::string client_oid = generate_uuid();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("clientOid", client_oid);
    jb.add_string("symbol", kc_sym);
    jb.add_string_literal("side", (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "buy" : "sell");
    jb.add_string_literal("type", "limit");
    jb.add_string("size", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("timeInForce", "IOC");
    std::string body_str(jb.finish());
    auto headers = auth_headers("POST", path, body_str);
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        log_event("kucoin", "place_ioc_failed", "status=%ld", resp.status);
        return rest_helpers::clear_and_fail(out);
    }
    decay_backoff();

    auto j = json_helpers::try_parse_logged(resp.body, "kucoin", "place_ioc");
    if (!j || (*j)["code"].get<std::string>() != "200000") {
        if (j) {
            std::string msg = j->contains("msg") ? (*j)["msg"].get<std::string>() : "unknown";
            log_event("kucoin", "place_ioc_error", "code=%s msg=%s",
                      (*j)["code"].get<std::string>().c_str(), msg.c_str());
        }
        return rest_helpers::clear_and_fail(out);
    }
    if (out) {
        out->venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out->order_id, (*j)["data"]["orderId"].get<std::string>());
        rest_helpers::safe_strcpy(out->symbol, kc_sym);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;  // Requested size; actual fill may be partial
        out->ts_local = timer::mono_ns();
    }
    log_event("kucoin", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
              kc_sym.c_str(), side, size, price);
    return 0;
}

int KucoinAdapter::place_fok_impl(const char* sym, const char* side, double size,
                                   double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty() || !rest_allow()) return rest_helpers::clear_and_fail(out);

    std::string kc_sym = symbol_to_venue(sym);
    // HF (High-Frequency) endpoint for lower latency
    std::string path = "/api/v1/hf/orders";
    std::string client_oid = generate_uuid();

    // Fast JSON body building
    auto& jb = fast_fmt::get_json_builder();
    jb.reset();
    jb.add_string("clientOid", client_oid);
    jb.add_string("symbol", kc_sym);
    jb.add_string_literal("side", (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "buy" : "sell");
    jb.add_string_literal("type", "limit");
    jb.add_string("size", fast_fmt::qty(size));
    jb.add_string("price", fast_fmt::price(price));
    jb.add_string_literal("timeInForce", "FOK");
    std::string body_str(jb.finish());
    auto headers = auth_headers("POST", path, body_str);
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    int ret = http_post(url.c_str(), headers, body_str, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        log_event("kucoin", "place_fok_failed", "status=%ld", resp.status);
        return rest_helpers::clear_and_fail(out);
    }
    decay_backoff();

    auto j = json_helpers::try_parse_logged(resp.body, "kucoin", "place_fok");
    if (!j || (*j)["code"].get<std::string>() != "200000") {
        if (j) {
            // FOK rejected - order could not be completely filled
            std::string msg = j->contains("msg") ? (*j)["msg"].get<std::string>() : "unknown";
            log_event("kucoin", "place_fok_rejected", "sym=%s code=%s msg=%s",
                      kc_sym.c_str(), (*j)["code"].get<std::string>().c_str(), msg.c_str());
        }
        return rest_helpers::clear_and_fail(out);
    }
    if (out) {
        out->venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out->order_id, (*j)["data"]["orderId"].get<std::string>());
        rest_helpers::safe_strcpy(out->symbol, kc_sym);
        rest_helpers::safe_strcpy(out->side, side);
        out->price = price;
        out->size = size;  // FOK fills completely or not at all
        out->ts_local = timer::mono_ns();
    }
    log_event("kucoin", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
              kc_sym.c_str(), side, size, price);
    return 0;
}

int KucoinAdapter::cancel_order_impl(const char* /*order_id*/) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    return -1;  // Would require DELETE support
}

int KucoinAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return rest_helpers::clear_count_and_fail(n);

    // HF (High-Frequency) endpoint for active orders
    // See: https://www.kucoin.com/docs/rest/spot-trading/spot-hf-trade-pro-account/get-active-hf-orders-list
    std::string path = "/api/v1/hf/orders/active";
    std::string url = state_.rest_url + path;
    auto headers = auth_headers("GET", path, "");

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j || (*j)["code"].get<std::string>() != "200000") {
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    for (auto& o : (*j)["data"]["items"]) {
        if (count >= max) break;
        out[count].venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out[count].order_id, o["id"].get<std::string>());
        rest_helpers::safe_strcpy(out[count].symbol, o["symbol"].get<std::string>());
        rest_helpers::safe_strcpy(out[count].side, o["side"].get<std::string>());
        out[count].price = std::stod(o["price"].get<std::string>());
        out[count].size = std::stod(o["size"].get<std::string>());
        out[count].filled = std::stod(o["dealSize"].get<std::string>());
        out[count].ts_local = timer::mono_ns();
        count++;
    }
    *n = count;
    return 0;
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
