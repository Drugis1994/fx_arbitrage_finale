// okx_adapter.cpp - OKX V5 adapter implementation (~350 lines, down from 1560)

#include "okx_adapter.h"
#include "common/base_adapter_impl.h"
#include "common/http_client.h"
#include "common/fast_parser.h"
#include "../core/logger.h"
#include "../core/timer.h"
#include "../core/units.h"
#include <nlohmann/json.hpp>
#include <openssl/bio.h>
#include <openssl/buffer.h>
#include <openssl/hmac.h>
#include <chrono>
#include <iomanip>
#include <sstream>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {

DEFINE_ADAPTER_TRAMPOLINES(OkxAdapter, okx)

static dom::parser& get_parser() {
    thread_local dom::parser parser;
    return parser;
}

static std::string base64_encode(const unsigned char* data, size_t len) {
    BIO* bio = BIO_new(BIO_s_mem());
    BIO* b64 = BIO_new(BIO_f_base64());
    BIO_set_flags(b64, BIO_FLAGS_BASE64_NO_NL);
    bio = BIO_push(b64, bio);
    BIO_write(bio, data, (int)len);
    BIO_flush(bio);
    BUF_MEM* bptr;
    BIO_get_mem_ptr(bio, &bptr);
    std::string result(bptr->data, bptr->length);
    BIO_free_all(bio);
    return result;
}

static std::string hmac_sha256_b64(const std::string& key, const std::string& data) {
    unsigned char md[EVP_MAX_MD_SIZE];
    unsigned int md_len = 0;
    HMAC(EVP_sha256(), key.data(), (int)key.size(),
         (const unsigned char*)data.data(), data.size(), md, &md_len);
    return base64_encode(md, md_len);
}

void OkxAdapter::init_extra_state(const venue_config_t* /*cfg*/) {
}

void OkxAdapter::configure_ws_client(WsClientAsync& client) {
    client.set_app_ping_payload("ping");
    // OKX limit: 3 requests/sec per IP for WS ops
    client.set_sub_delay_ms(400);
}

static bool parse_okx_error(const std::string& body, std::string& code, std::string& msg) {
    try {
        auto j = json::parse(body);
        if (j.contains("code"))
            code = j["code"].get<std::string>();
        if (j.contains("msg"))
            msg = j["msg"].get<std::string>();
    } catch (...) {
        return false;
    }
    return !code.empty() || !msg.empty();
}

std::string OkxAdapter::iso_timestamp(int64_t ms) {
    int64_t ts_ms = ms;
    if (ts_ms <= 0) {
        ts_ms = static_cast<int64_t>(server_time_ms());
    }
    time_t sec = static_cast<time_t>(ts_ms / 1000);
    int milli = static_cast<int>(ts_ms % 1000);
    struct tm tm;
    gmtime_r(&sec, &tm);
    char buf[32];
    strftime(buf, sizeof(buf), "%Y-%m-%dT%H:%M:%S", &tm);
    snprintf(buf + strlen(buf), sizeof(buf) - strlen(buf), ".%03dZ", milli);
    return buf;
}

std::string OkxAdapter::sign_request(const std::string& timestamp, const std::string& method,
                                      const std::string& path, const std::string& body) {
    std::string prehash = timestamp + method + path + body;
    return hmac_sha256_b64(state_.api_secret, prehash);
}

std::vector<std::string> OkxAdapter::auth_headers(const std::string& method,
                                                   const std::string& path, const std::string& body) {
    std::string ts = iso_timestamp();
    std::string sign = sign_request(ts, method, path, body);
    std::vector<std::string> headers = {
        "OK-ACCESS-KEY: " + state_.api_key,
        "OK-ACCESS-SIGN: " + sign,
        "OK-ACCESS-TIMESTAMP: " + ts,
        "OK-ACCESS-PASSPHRASE: " + state_.api_passphrase,
        "Content-Type: application/json"
    };
    return headers;
}

std::string OkxAdapter::build_ws_url(const std::vector<std::string>&, int) {
    return state_.ws_url;
}

std::string OkxAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    std::vector<json> args;

    for (const auto& sym : symbols) {
        std::string okx_sym = symbol_to_venue(sym);
        // bbo-tbt provides 10ms tick-by-tick BBO updates (vs 100ms for tickers)
        if (channels & CHANNEL_QUOTES) args.push_back({{"channel", "bbo-tbt"}, {"instId", okx_sym}});
        if (channels & CHANNEL_TRADES) args.push_back({{"channel", "trades"}, {"instId", okx_sym}});
        if (channels & CHANNEL_DEPTH) args.push_back({{"channel", "books"}, {"instId", okx_sym}});  // 400 levels instead of 5
    }
    if (args.empty()) return "";

    // OKX limits channels per subscribe message; batch for safety.
    const size_t kMaxArgsPerMsg = 100;
    std::string result;
    for (size_t i = 0; i < args.size(); i += kMaxArgsPerMsg) {
        size_t end = i + kMaxArgsPerMsg;
        if (end > args.size()) end = args.size();
        json msg;
        msg["op"] = "subscribe";
        msg["args"] = std::vector<json>(args.begin() + i, args.begin() + end);
        if (!result.empty()) result += '\n';
        result += msg.dump();
    }
    return result;
}

void OkxAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;
    sleep_backoff();

    std::string url = state_.rest_url + "/api/v5/public/instruments?instType=SPOT";
    HttpResponse resp;
    if (http_get(url.c_str(), {}, resp) != 0 || resp.status != 200) return;
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") return;

        std::unordered_set<std::string> wanted;
        for (const auto& sym : symbols) wanted.insert(symbol_to_venue(sym));

        std::lock_guard<std::mutex> lock(state_.meta_mtx);
        for (const auto& item : j["data"]) {
            std::string sym = item["instId"].get<std::string>();
            if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

            CommonState::InstrumentMeta m;
            if (item.contains("minSz")) m.min_qty = std::stod(item["minSz"].get<std::string>());
            if (item.contains("maxLmtSz")) m.max_qty = std::stod(item["maxLmtSz"].get<std::string>());
            if (item.contains("lotSz")) m.lot_step = std::stod(item["lotSz"].get<std::string>());
            if (item.contains("tickSz")) m.price_tick = std::stod(item["tickSz"].get<std::string>());
            state_.meta[sym] = m;
        }
        log_event("okx", "metadata_loaded", "n=%zu", state_.meta.size());
    } catch (...) {}
}

void OkxAdapter::load_trading_fees() {
    if (state_.api_key.empty() || state_.api_secret.empty() || state_.api_passphrase.empty()) {
        fprintf(stderr, "⚠️  OKX: Missing API credentials (key/secret/passphrase) - cannot fetch real fees!\n");
        return;
    }
    if (!rest_allow()) return;
    sleep_backoff();

    std::string path = "/api/v5/account/trade-fee?instType=SPOT";
    auto headers = auth_headers("GET", path);
    std::string url = state_.rest_url + path;

    HttpResponse resp;
    if (http_get(url.c_str(), headers, resp) != 0 || resp.status != 200) {
        if (resp.status == 401 || resp.status == 403) {
            std::string code;
            std::string msg;
            if (parse_okx_error(resp.body, code, msg)) {
                log_event("okx", "auth_error", "HTTP %d code=%s msg=%s",
                          resp.status, code.c_str(), msg.c_str());
            } else {
                log_event("okx", "auth_error", "HTTP %d: check API key/secret/passphrase + permissions",
                          resp.status);
            }
        } else {
            std::string code;
            std::string msg;
            if (parse_okx_error(resp.body, code, msg)) {
                log_event("okx", "fees_error", "HTTP %d code=%s msg=%s",
                          resp.status, code.c_str(), msg.c_str());
            } else {
                log_event("okx", "fees_error", "HTTP %d: %s",
                          resp.status, resp.body.substr(0, 200).c_str());
            }
        }
        return;
    }
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        std::string code = j["code"].get<std::string>();
        if (code != "0") {
            std::string msg = j.contains("msg") ? j["msg"].get<std::string>() : "unknown";
            log_event("okx", "fees_error", "code=%s msg=%s", code.c_str(), msg.c_str());
            return;
        }
        if (!j["data"].empty()) {
            auto& item = j["data"][0];
            state_.taker_fee_bps = std::abs(std::stod(item["taker"].get<std::string>())) * BPS_SCALE;
            state_.maker_fee_bps = std::abs(std::stod(item["maker"].get<std::string>())) * BPS_SCALE;
        }
        if (state_.taker_fee_bps > 0.0) {
            log_event("okx", "fees_loaded", "taker=%.2f maker=%.2f bps (from API)",
                      state_.taker_fee_bps, state_.maker_fee_bps);
        } else {
            fprintf(stderr, "⚠️  OKX: API returned 0 fees!\n");
        }
    } catch (const std::exception& e) {
        log_event("okx", "fees_error", "parse: %s", e.what());
    }
}

int64_t OkxAdapter::fetch_server_time_ms() {
    std::string url = state_.rest_url + "/api/v5/public/time";
    HttpResponse resp;
    if (http_get(url.c_str(), {}, resp) != 0 || resp.status != 200) return 0;
    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() == "0" && !j["data"].empty())
            return std::stoull(j["data"][0]["ts"].get<std::string>());
    } catch (...) {}
    return 0;
}

void OkxAdapter::handle_ws_message(std::string_view msg) {
    record_activity();

    // OKX app-level ping/pong: Server responds with "pong" to client "ping"
    if (msg == "pong") {
        return;  // Ignore pong responses
    }

    if (state_.cb_message) {
        std::string msg_copy(msg);
        state_.cb_message(state_.venue_id, msg_copy.c_str(), state_.cb_message_user);
    }

    auto& parser = get_parser();
    padded_string padded(msg.data(), msg.size());
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    // Check for event/op (subscription response)
    std::string_view event;
    if (!doc["event"].get_string().get(event)) {
        if (event == "subscribe" || event == "error") return;
    }

    std::string_view channel, inst_id;
    auto arg = doc["arg"];
    if (arg.error()) return;
    if (arg["channel"].get_string().get(channel)) return;
    if (arg["instId"].get_string().get(inst_id)) return;

    const auto* entry = state_.sym_cache.lookup(inst_id);
    int32_t inst_idx = entry ? entry->instrument_id : -1;

    auto data = doc["data"];
    if (data.error()) return;

    // BBO-TBT (10ms tick-by-tick best bid/offer)
    // Format: {"asks": [["price","qty","0","count"]], "bids": [["price","qty","0","count"]], "ts": "..."}
    if (channel == "bbo-tbt" && state_.cb_quote) {
        for (auto item : data.get_array().value()) {
            venue_quote_t quote{};
            quote.venue_id = state_.venue_id;
            quote.instrument_id = inst_idx;
            if (entry) {
                std::memcpy(quote.symbol, entry->venue_sym, entry->venue_sym_len + 1);
                std::memcpy(quote.canonical, entry->canonical, entry->canonical_len + 1);
            } else {
                fast_parse::copy_to_buffer(inst_id, quote.symbol, sizeof(quote.symbol));
                strncpy(quote.canonical, symbol_from_venue(std::string(inst_id)).c_str(), sizeof(quote.canonical) - 1);
            }
            fill_quote_indices(quote, entry);

            // Parse bids array: [["price", "qty", "deprecated", "numOrders"]]
            auto bids_result = item["bids"];
            if (!bids_result.error() && bids_result.is_array()) {
                for (auto lvl : bids_result.get_array().value()) {
                    if (!lvl.is_array()) continue;
                    auto arr = lvl.get_array().value();
                    auto it = arr.begin();
                    if (it != arr.end()) {
                        std::string_view sv;
                        if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.bid);
                        ++it;
                        if (it != arr.end() && !(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.bid_size);
                    }
                    break;  // Only need first (best) level
                }
            }

            // Parse asks array
            auto asks_result = item["asks"];
            if (!asks_result.error() && asks_result.is_array()) {
                for (auto lvl : asks_result.get_array().value()) {
                    if (!lvl.is_array()) continue;
                    auto arr = lvl.get_array().value();
                    auto it = arr.begin();
                    if (it != arr.end()) {
                        std::string_view sv;
                        if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.ask);
                        ++it;
                        if (it != arr.end() && !(*it).get_string().get(sv)) fast_parse::parse_double(sv, quote.ask_size);
                    }
                    break;  // Only need first (best) level
                }
            }

            quote.ts_local = timer::mono_ns();
            state_.cb_quote(&quote, state_.cb_quote_user);
        }
    }
    // Trades
    else if (channel == "trades" && state_.cb_trade) {
        for (auto item : data.get_array().value()) {
            venue_trade_t trade{};
            trade.venue_id = state_.venue_id;
            trade.instrument_id = inst_idx;
            if (entry) {
                std::memcpy(trade.symbol, entry->venue_sym, entry->venue_sym_len + 1);
                std::memcpy(trade.canonical, entry->canonical, entry->canonical_len + 1);
            } else {
                fast_parse::copy_to_buffer(inst_id, trade.symbol, sizeof(trade.symbol));
                strncpy(trade.canonical, symbol_from_venue(std::string(inst_id)).c_str(), sizeof(trade.canonical) - 1);
            }
            std::string_view sv;
            if (!item["px"].get_string().get(sv)) fast_parse::parse_double(sv, trade.price);
            if (!item["sz"].get_string().get(sv)) fast_parse::parse_double(sv, trade.size);
            if (!item["side"].get_string().get(sv)) trade.is_buy = (sv == "buy") ? 1 : 0;
            trade.ts_local = timer::mono_ns();
            state_.cb_trade(&trade, state_.cb_trade_user);
        }
    }
    // Books (400 levels, incremental) - also handles books5 for backwards compatibility
    else if (channel == "books" || channel == "books5") {
        std::string sym(inst_id);
        venue_quote_t quote{};
        bool emit_quote = false;

        // Check action field for incremental updates
        std::string_view action;
        auto action_result = doc["action"];
        if (!action_result.error()) {
            action_result.get_string().get(action);
        }
        bool is_snapshot = (action == "snapshot" || channel == "books5");

        {
            std::lock_guard<std::mutex> lock(state_.books_mtx);
            auto& book = state_.books[sym];

            // Clear book on snapshot
            if (is_snapshot) {
                book.bids.clear();
                book.asks.clear();
            }

            for (auto item : data.get_array().value()) {
                auto bids = item["bids"].get_array();
                if (!bids.error()) {
                    for (auto lvl : bids.value()) {
                        auto arr = lvl.get_array().value();
                        auto it = arr.begin();
                        double px = 0.0, qty = 0.0;
                        std::string_view sv;
                        if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, px); ++it;
                        if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, qty);
                        // Incremental: qty=0 means remove, otherwise update
                        if (qty == 0.0) book.bids.erase(px);
                        else book.bids[px] = qty;
                    }
                }
                auto asks = item["asks"].get_array();
                if (!asks.error()) {
                    for (auto lvl : asks.value()) {
                        auto arr = lvl.get_array().value();
                        auto it = arr.begin();
                        double px = 0.0, qty = 0.0;
                        std::string_view sv;
                        if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, px); ++it;
                        if (!(*it).get_string().get(sv)) fast_parse::parse_double(sv, qty);
                        // Incremental: qty=0 means remove, otherwise update
                        if (qty == 0.0) book.asks.erase(px);
                        else book.asks[px] = qty;
                    }
                }
            }

            if (is_snapshot) book.ready = true;

            if (state_.cb_quote && book.ready && !book.bids.empty() && !book.asks.empty()) {
                quote.venue_id = state_.venue_id;
                quote.instrument_id = inst_idx;
                if (entry) {
                    std::memcpy(quote.symbol, entry->venue_sym, entry->venue_sym_len + 1);
                    std::memcpy(quote.canonical, entry->canonical, entry->canonical_len + 1);
                } else {
                    strncpy(quote.symbol, sym.c_str(), sizeof(quote.symbol) - 1);
                    strncpy(quote.canonical, symbol_from_venue(sym).c_str(), sizeof(quote.canonical) - 1);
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
        if (emit_quote) state_.cb_quote(&quote, state_.cb_quote_user);
    }
}

int OkxAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return -1;
    std::string path = "/api/v5/account/balance";
    auto headers = auth_headers("GET", path);
    HttpResponse resp;
    if (http_get((state_.rest_url + path).c_str(), headers, resp) != 0 || resp.status != 200) return -1;
    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") return -1;
        size_t count = 0;
        for (auto& acc : j["data"]) {
            for (auto& d : acc["details"]) {
                if (count >= max) break;
                double free = std::stod(d["availBal"].get<std::string>());
                double frozen = std::stod(d["frozenBal"].get<std::string>());
                if (free > 0.0 || frozen > 0.0) {
                    out[count].venue_id = state_.venue_id;
                    strncpy(out[count].currency, d["ccy"].get<std::string>().c_str(), sizeof(out[count].currency) - 1);
                    out[count].free = free;
                    out[count].locked = frozen;
                    out[count].total = free + frozen;
                    out[count].ts_local = timer::mono_ns();
                    count++;
                }
            }
        }
        *n = count;
        return 0;
    } catch (...) { return -1; }
}

int OkxAdapter::get_balance_impl(const char* ccy, double* free, double* locked) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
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
    *free = *locked = 0.0;
    return 0;
}

// Parse WS API fill response
bool OkxAdapter::parse_ws_fill(const std::string& response, const std::string& okx_sym,
                                const char* side, venue_fill_t* out) {
    try {
        auto j = json::parse(response);
        // OKX WS response: {"id":"...", "op":"order", "code":"0", "data":[{"ordId":"...", ...}]}
        if (!j.contains("code") || j["code"].get<std::string>() != "0") return false;
        if (!j.contains("data") || j["data"].empty()) return false;

        auto& data = j["data"][0];
        out->venue_id = state_.venue_id;
        if (data.contains("ordId")) {
            strncpy(out->order_id, data["ordId"].get<std::string>().c_str(), sizeof(out->order_id) - 1);
        }
        strncpy(out->symbol, okx_sym.c_str(), sizeof(out->symbol) - 1);
        strncpy(out->side, side, sizeof(out->side) - 1);
        if (data.contains("sz")) {
            out->size = std::stod(data["sz"].get<std::string>());
        }
        if (data.contains("avgPx") && !data["avgPx"].get<std::string>().empty()) {
            out->price = std::stod(data["avgPx"].get<std::string>());
        }
        out->ts_local = timer::mono_ns();
        return true;
    } catch (...) {
        return false;
    }
}

// REST fallback for market orders
int OkxAdapter::place_market_rest(const std::string& okx_sym, const char* side, double qty, venue_fill_t* out) {
    json body;
    body["instId"] = okx_sym;
    body["tdMode"] = "cash";
    body["side"] = side;
    body["ordType"] = "market";
    body["sz"] = std::to_string(qty);

    std::string body_str = body.dump();
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200)
        return -1;
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") return -1;
        out->venue_id = state_.venue_id;
        strncpy(out->order_id, j["data"][0]["ordId"].get<std::string>().c_str(), sizeof(out->order_id) - 1);
        strncpy(out->symbol, okx_sym.c_str(), sizeof(out->symbol) - 1);
        strncpy(out->side, side, sizeof(out->side) - 1);
        out->size = qty;
        out->ts_local = timer::mono_ns();
        return 0;
    } catch (...) { return -1; }
}

int OkxAdapter::place_market_impl(const char* symbol, const char* side, double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000) || !check_drift(5000) || !rest_allow()) return -1;
    sleep_backoff();

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, 0.0, &adj_qty)) return -1;

    // Try WebSocket API first for lower latency
    if (ws_api_enabled_.load() && ws_api_ && ws_api_->is_connected()) {
        std::promise<std::pair<bool, std::string>> promise;
        auto future = promise.get_future();

        ws_api_->place_market_order(okx_sym, side, adj_qty,
            [&promise](bool success, const std::string& response) {
                promise.set_value({success, response});
            });

        // Wait up to 5 seconds for WS response
        if (future.wait_for(std::chrono::seconds(5)) == std::future_status::ready) {
            auto [success, response] = future.get();
            if (success && parse_ws_fill(response, okx_sym, side, out)) {
                ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                log_event("okx", "ws_order_ack", "id=%s", out->order_id);
                return 0;
            }
        }
        // WS failed or timed out, fall back to REST
        ws_orders_fallback_.fetch_add(1, std::memory_order_relaxed);
        log_event("okx", "ws_order_fallback", "falling back to REST");
    }

    // REST fallback
    return place_market_rest(okx_sym, side, adj_qty, out);
}

int OkxAdapter::place_limit_impl(const char* symbol, const char* side, double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000) || !check_drift(5000) || !rest_allow()) return -1;
    sleep_backoff();

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, price, &adj_qty)) return -1;

    json body;
    body["instId"] = okx_sym;
    body["tdMode"] = "cash";
    body["side"] = side;
    body["ordType"] = "limit";
    body["sz"] = std::to_string(adj_qty);
    body["px"] = std::to_string(price);

    std::string body_str = body.dump();
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200)
        return -1;
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") return -1;
        out->venue_id = state_.venue_id;
        strncpy(out->order_id, j["data"][0]["ordId"].get<std::string>().c_str(), sizeof(out->order_id) - 1);
        strncpy(out->symbol, okx_sym.c_str(), sizeof(out->symbol) - 1);
        strncpy(out->side, side, sizeof(out->side) - 1);
        strncpy(out->type, "limit", sizeof(out->type) - 1);
        out->price = price;
        out->size = adj_qty;
        out->ts_local = timer::mono_ns();
        return 0;
    } catch (...) { return -1; }
}

int OkxAdapter::place_ioc_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000) || !check_drift(5000) || !rest_allow()) return -1;
    sleep_backoff();

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, price, &adj_qty)) return -1;

    json body;
    body["instId"] = okx_sym;
    body["tdMode"] = "cash";
    body["side"] = side;
    body["ordType"] = "ioc";  // IOC order type
    body["sz"] = std::to_string(adj_qty);
    body["px"] = std::to_string(price);

    std::string body_str = body.dump();
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200) {
        log_event("okx", "place_ioc_failed", "status=%ld", resp.status);
        return -1;
    }
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") {
            std::string msg = j.contains("msg") ? j["msg"].get<std::string>() : "unknown";
            log_event("okx", "place_ioc_error", "code=%s msg=%s",
                      j["code"].get<std::string>().c_str(), msg.c_str());
            return -1;
        }
        out->venue_id = state_.venue_id;
        strncpy(out->order_id, j["data"][0]["ordId"].get<std::string>().c_str(), sizeof(out->order_id) - 1);
        strncpy(out->symbol, okx_sym.c_str(), sizeof(out->symbol) - 1);
        strncpy(out->side, side, sizeof(out->side) - 1);
        out->price = price;
        out->size = adj_qty;  // Requested size; actual fill may be partial
        out->ts_local = timer::mono_ns();
        log_event("okx", "place_ioc", "sym=%s side=%s size=%.8f price=%.8f",
                  okx_sym.c_str(), side, adj_qty, price);
        return 0;
    } catch (...) { return -1; }
}

int OkxAdapter::place_fok_impl(const char* symbol, const char* side, double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (feed_stale(5000) || !check_drift(5000) || !rest_allow()) return -1;
    sleep_backoff();

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, price, &adj_qty)) return -1;

    json body;
    body["instId"] = okx_sym;
    body["tdMode"] = "cash";
    body["side"] = side;
    body["ordType"] = "fok";  // FOK order type
    body["sz"] = std::to_string(adj_qty);
    body["px"] = std::to_string(price);

    std::string body_str = body.dump();
    std::string path = "/api/v5/trade/order";
    auto headers = auth_headers("POST", path, body_str);

    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0 || resp.status != 200) {
        log_event("okx", "place_fok_failed", "status=%ld", resp.status);
        return -1;
    }
    decay_backoff();

    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") {
            // FOK rejected - order could not be completely filled
            std::string msg = j.contains("msg") ? j["msg"].get<std::string>() : "unknown";
            log_event("okx", "place_fok_rejected", "sym=%s code=%s msg=%s",
                      okx_sym.c_str(), j["code"].get<std::string>().c_str(), msg.c_str());
            return -1;
        }
        out->venue_id = state_.venue_id;
        strncpy(out->order_id, j["data"][0]["ordId"].get<std::string>().c_str(), sizeof(out->order_id) - 1);
        strncpy(out->symbol, okx_sym.c_str(), sizeof(out->symbol) - 1);
        strncpy(out->side, side, sizeof(out->side) - 1);
        out->price = price;
        out->size = adj_qty;  // FOK fills completely or not at all
        out->ts_local = timer::mono_ns();
        log_event("okx", "place_fok", "sym=%s side=%s size=%.8f price=%.8f",
                  okx_sym.c_str(), side, adj_qty, price);
        return 0;
    } catch (...) { return -1; }
}

int OkxAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return -1;
    json body; body["ordId"] = order_id;
    std::string body_str = body.dump();
    std::string path = "/api/v5/trade/cancel-order";
    auto headers = auth_headers("POST", path, body_str);
    HttpResponse resp;
    if (http_post((state_.rest_url + path).c_str(), headers, body_str, resp) != 0) return -1;
    try { return json::parse(resp.body)["code"].get<std::string>() == "0" ? 0 : -1; }
    catch (...) { return -1; }
}

int OkxAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (state_.api_key.empty()) return -1;
    std::string path = "/api/v5/trade/orders-pending?instType=SPOT";
    auto headers = auth_headers("GET", path);
    HttpResponse resp;
    if (http_get((state_.rest_url + path).c_str(), headers, resp) != 0) return -1;
    try {
        auto j = json::parse(resp.body);
        if (j["code"].get<std::string>() != "0") return -1;
        size_t count = 0;
        for (auto& o : j["data"]) {
            if (count >= max) break;
            out[count].venue_id = state_.venue_id;
            strncpy(out[count].order_id, o["ordId"].get<std::string>().c_str(), sizeof(out[count].order_id) - 1);
            strncpy(out[count].symbol, o["instId"].get<std::string>().c_str(), sizeof(out[count].symbol) - 1);
            strncpy(out[count].side, o["side"].get<std::string>().c_str(), sizeof(out[count].side) - 1);
            out[count].price = std::stod(o["px"].get<std::string>());
            out[count].size = std::stod(o["sz"].get<std::string>());
            out[count].filled = std::stod(o["accFillSz"].get<std::string>());
            out[count].ts_local = timer::mono_ns();
            count++;
        }
        *n = count;
        return 0;
    } catch (...) { return -1; }
}

int OkxAdapter::subscribe_impl(const char**, size_t, int) { return -1; }
int OkxAdapter::unsubscribe_impl(const char**, size_t, int) { return -1; }
int OkxAdapter::subscribe_all_impl(const char*, int) { return -1; }

// =============================================================================
// Async Order Implementation (True non-blocking via WS API)
// =============================================================================

struct OkxAsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    std::string okx_sym;
    std::string side;
};

async_order_t* OkxAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                    double size, on_async_order_cb cb, void* user) {
    if (!ws_api_enabled_.load() || !ws_api_ || !ws_api_->is_connected()) {
        log_event("okx", "async_market", "WS API not available");
        return nullptr;
    }

    if (feed_stale(5000)) {
        emit_error("async order rejected: stale feed");
        return nullptr;
    }

    std::string okx_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(okx_sym, size, 0.0, &adj_qty)) {
        emit_error("async order rejected: validation failed");
        return nullptr;
    }

    static std::atomic<uint64_t> s_order_id{1};
    async_order_t* order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    order->status = ASYNC_ORDER_PENDING;
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

    auto* ctx = new OkxAsyncOrderContext{order, cb, user, okx_sym, side};

    ws_api_->place_market_order(okx_sym, side, adj_qty,
        [this, ctx](bool success, const std::string& response) {
            ctx->order->complete_time_ns = timer::mono_ns();

            if (success && parse_ws_fill(response, ctx->okx_sym, ctx->side.c_str(), &ctx->order->fill)) {
                ctx->order->status = ASYNC_ORDER_FILLED;
                ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
            } else {
                ctx->order->status = ASYNC_ORDER_REJECTED;
                ctx->order->error_msg = "OKX WS order failed";
            }

            if (ctx->callback) {
                ctx->callback(ctx->order, ctx->user);
            }
            delete ctx;
        });

    return order;
}

async_order_t* OkxAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                 double size, double price,
                                                 on_async_order_cb cb, void* user) {
    log_event("okx", "ioc_async", "NOT IMPLEMENTED");
    (void)symbol; (void)side; (void)size; (void)price; (void)cb; (void)user;
    return nullptr;
}

void OkxAdapter::init_ws_order_api() {
    if (!state_.api_key.empty() && !state_.api_secret.empty() &&
        !state_.api_passphrase.empty() && state_.ioc) {
        fprintf(stderr, "OKX: Initializing WebSocket Order API...\n");
        ws_api_ = std::make_unique<OkxWsApi>(
            *state_.ioc,
            state_.api_key,
            state_.api_secret,
            state_.api_passphrase
        );
        ws_api_->connect();
        ws_api_enabled_.store(true, std::memory_order_relaxed);
    }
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
