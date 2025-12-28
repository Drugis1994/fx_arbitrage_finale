// binance_adapter.cpp - Binance adapter implementation
// Refactored using BaseAdapter CRTP (~600 lines, down from 1669)

#include "binance_adapter.h"
#include "../common/base_adapter_impl.h"
#include "../common/http_client.h"
#include "../common/fast_parser.h"
#include "../common/fast_format.h"
#include "../common/http_helpers.h"
#include "../common/rest_helpers.h"
#include "../common/lock_free_pool.h"
#include "../common/simdjson_helpers.h"
#include "../common/ws_constants.h"
#include "utils/logger.h"
#include "utils/order_payload_log.h"
#include "utils/timer.h"
#include "registry/symbol_limits_registry.h"
#include <nlohmann/json.hpp>
#include <chrono>
#include <thread>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {
namespace {
constexpr size_t kMaxWsMessageBytes = ws::DEFAULT_MAX_MESSAGE_BYTES;
}

size_t BinanceAdapter::depth_snapshot_limit() const {
    size_t limit = state_.depth_levels > 0 ? static_cast<size_t>(state_.depth_levels) : 50;
    switch (limit) {
        case 5:
        case 10:
        case 20:
        case 50:
        case 100:
        case 500:
        case 1000:
        case 5000:
            return limit;
        default:
            return 50;
    }
}

void BinanceAdapter::fetch_book_snapshot(const std::string& bn_sym) {
    if (bn_sym.empty()) return;
    if (!rest_allow()) return;
    sleep_backoff();

    size_t limit = depth_snapshot_limit();
    std::string url = state_.rest_url + "/api/v3/depth?symbol=" + bn_sym +
                      "&limit=" + std::to_string(limit);

    HttpResponse resp;
    int ret = http_get(url.c_str(), {}, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        return;
    }
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("binance", "depth_snapshot_parse_error", "JSON parse failed");
        return;
    }

    uint64_t last_id = 0;
    if (doc["lastUpdateId"].get_uint64().get(last_id)) return;

    dom::array bids_arr, asks_arr;
    if (doc["bids"].get_array().get(bids_arr)) return;
    if (doc["asks"].get_array().get(asks_arr)) return;

    // Parse and apply to book
    size_t n_bids = 0, n_asks = 0;
    bool snap_ready = false;

    {
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        auto& book = state_.get_or_create_book(bn_sym);
        auto& back = book.begin_write();
        back.bids.clear();
        back.asks.clear();

#if USE_SLOT_ORDERBOOK
        // Slot-based: get tick info and convert prices to ticks
        // Use canonical symbol for tick lookup
        const auto* entry = state_.sym_cache.lookup(bn_sym);
        const char* canonical = entry ? entry->canonical : bn_sym.c_str();
        tick::TickInfo info = tick::get_info(canonical);
        if (!info.supported) {
            // Try venue symbol format
            info = tick::get_info(bn_sym.c_str());
        }
        if (info.supported) {
            back.set_tick_info(info);
            book.set_tick_info(info);
        }

        for (dom::element lvl : bids_arr) {
            dom::array lvl_arr;
            if (lvl.get_array().get(lvl_arr) || lvl_arr.size() < 2) continue;
            double px = 0.0, qty = 0.0;
            std::string_view px_sv, qty_sv;
            if (!lvl_arr.at(0).get_string().get(px_sv)) fast_parse::parse_double(px_sv, px);
            if (!lvl_arr.at(1).get_string().get(qty_sv)) fast_parse::parse_double(qty_sv, qty);
            if (qty > 0.0 && info.supported) {
                int64_t tick_val = tick::bid_to_tick(px, info.tick_recip);
                back.set_bid(tick_val, qty);
                n_bids++;
            }
        }

        for (dom::element lvl : asks_arr) {
            dom::array lvl_arr;
            if (lvl.get_array().get(lvl_arr) || lvl_arr.size() < 2) continue;
            double px = 0.0, qty = 0.0;
            std::string_view px_sv, qty_sv;
            if (!lvl_arr.at(0).get_string().get(px_sv)) fast_parse::parse_double(px_sv, px);
            if (!lvl_arr.at(1).get_string().get(qty_sv)) fast_parse::parse_double(qty_sv, qty);
            if (qty > 0.0 && info.supported) {
                int64_t tick_val = tick::ask_to_tick(px, info.tick_recip);
                back.set_ask(tick_val, qty);
                n_asks++;
            }
        }
#else
        // flat_map: direct price insertion
        for (dom::element lvl : bids_arr) {
            dom::array lvl_arr;
            if (lvl.get_array().get(lvl_arr) || lvl_arr.size() < 2) continue;
            double px = 0.0, qty = 0.0;
            std::string_view px_sv, qty_sv;
            if (!lvl_arr.at(0).get_string().get(px_sv)) fast_parse::parse_double(px_sv, px);
            if (!lvl_arr.at(1).get_string().get(qty_sv)) fast_parse::parse_double(qty_sv, qty);
            if (qty > 0.0) {
                back.bids[px] = qty;
                n_bids++;
            }
        }

        for (dom::element lvl : asks_arr) {
            dom::array lvl_arr;
            if (lvl.get_array().get(lvl_arr) || lvl_arr.size() < 2) continue;
            double px = 0.0, qty = 0.0;
            std::string_view px_sv, qty_sv;
            if (!lvl_arr.at(0).get_string().get(px_sv)) fast_parse::parse_double(px_sv, px);
            if (!lvl_arr.at(1).get_string().get(qty_sv)) fast_parse::parse_double(qty_sv, qty);
            if (qty > 0.0) {
                back.asks[px] = qty;
                n_asks++;
            }
        }
#endif

        snap_ready = n_bids > 0 && n_asks > 0;
        back.update_id = last_id;
        back.ready = snap_ready;
        book.end_write();
    }

    if (state_.cb_depth && snap_ready) {
        venue_depth_t depth{};
        const auto* entry = state_.sym_cache.lookup(bn_sym);
        init_depth(depth, bn_sym, entry);
        depth.is_snapshot = 1;
        depth.update_id = last_id;
        depth.n_bids = n_bids;
        depth.n_asks = n_asks;
        depth.ts_local = timer::mono_ns();
        state_.cb_depth(&depth, state_.cb_depth_user);
    }
}

void BinanceAdapter::schedule_book_snapshot(const std::string& bn_sym) {
    if (bn_sym.empty()) return;
    {
        std::lock_guard<std::mutex> lock(book_snap_mtx_);
        if (book_snap_shutdown_.load(std::memory_order_relaxed)) {
            return;
        }
        if (book_snap_inflight_.count(bn_sym)) {
            return;
        }
        book_snap_inflight_.insert(bn_sym);
    }

    std::thread worker([this, bn_sym]() {
        try {
            fetch_book_snapshot(bn_sym);
        } catch (const std::exception& e) {
            log_event("binance", "book_snapshot_err", "symbol=%s err=%s", bn_sym.c_str(), e.what());
        } catch (...) {
            log_event("binance", "book_snapshot_err", "symbol=%s err=unknown", bn_sym.c_str());
        }
        std::lock_guard<std::mutex> lock(book_snap_mtx_);
        book_snap_inflight_.erase(bn_sym);
    });

    {
        std::lock_guard<std::mutex> lock(book_snap_mtx_);
        if (book_snap_shutdown_.load(std::memory_order_relaxed)) {
            if (worker.joinable()) {
                worker.join();
            }
            return;
        }
        book_snap_threads_.emplace_back(std::move(worker));
    }
}

// =============================================================================
// C Interface Trampolines
// =============================================================================
DEFINE_ADAPTER_TRAMPOLINES(BinanceAdapter, binance)

// Thread-local parsers: Use fast_json::get_parser() and fast_json::get_dom_parser() from fast_parser.h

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

    // Initialize Ed25519 signer if key provided (faster than HMAC-SHA256)
    if (!state_.ed25519_private_key.empty()) {
        ed25519_signer_ = std::make_unique<auth::Ed25519Signer>(state_.ed25519_private_key);
        if (ed25519_signer_->is_valid()) {
            fprintf(stderr, "✓ binance: Ed25519 signing enabled\n");
        } else {
            log_warn("binance", "ed25519_init", "Invalid Ed25519 key, falling back to HMAC-SHA256");
            ed25519_signer_.reset();
        }
    }

    // Initialize FIX order executor if use_fix is enabled
#if USE_BINANCE_FIX
    if (state_.use_fix) {
        if (state_.ed25519_private_key.empty()) {
            log_error("binance", "fix_init", "FIX requires Ed25519 key - use_fix disabled");
            use_fix_.store(false);
        } else {
            fix_executor_ = std::make_unique<binance_fix::BinanceFixOrderExecutor>();
            if (fix_executor_->init(state_.api_key, state_.ed25519_private_key, false, "BNFIX01")) {
                if (fix_executor_->connect()) {
                    use_fix_.store(true);
                    fix_executor_->set_fees(state_.taker_fee_bps, state_.maker_fee_bps);
                    fprintf(stderr, "✓ binance: FIX order execution enabled\n");
                } else {
                    log_error("binance", "fix_connect", "FIX connection failed - falling back to REST/WS");
                    fix_executor_.reset();
                    use_fix_.store(false);
                }
            } else {
                log_error("binance", "fix_init", "FIX init failed - falling back to REST/WS");
                fix_executor_.reset();
                use_fix_.store(false);
            }
        }
    }
#endif
}

void BinanceAdapter::configure_ws_client(WsClientAsync& client) {
    // Binance spot limit: 5 incoming messages/sec (includes subscribe frames)
    client.set_sub_delay_ms(250);
    client.set_max_message_bytes(kMaxWsMessageBytes);

    if (!ws_api_ && !state_.api_key.empty() && !state_.api_secret.empty() && state_.ioc) {
        ws_api_ = std::make_unique<BinanceWsApi>(
            *state_.ioc,
            state_.api_key,
            state_.api_secret,
            state_.ed25519_private_key
        );
        ws_api_->connect();
        ws_api_enabled_.store(true, std::memory_order_relaxed);
        log_event("binance", "ws_api_init", "ws-api order channel enabled");
    }
}

int BinanceAdapter::connect_impl(const char** symbols, size_t n_symbols, int channels) {
    int rc = BaseAdapter<BinanceAdapter>::connect_impl(symbols, n_symbols, channels);
    if (rc != 0) return rc;

    if ((channels & CHANNEL_ORDERS) == 0) {
        log_event("binance", "user_ws_skip", "CHANNEL_ORDERS not set");
        return rc;
    }
    if (state_.api_key.empty()) {
        log_event("binance", "user_ws_skip", "missing api_key");
        return rc;
    }

    start_user_ws();
    return rc;
}

// =============================================================================
// Signing (Ed25519 preferred, HMAC-SHA256 fallback)
// =============================================================================
std::string BinanceAdapter::sign_query(const std::string& query) {
    // Use Ed25519 if available (faster and more secure)
    if (ed25519_signer_ && ed25519_signer_->is_valid()) {
        return ed25519_signer_->sign(query);
    }
    // Fallback to HMAC-SHA256
    return auth::hmac_sha256_hex(state_.api_secret, query);
}

// =============================================================================
// WebSocket URL Building
// =============================================================================
// Use /ws endpoint with minimal URL - subscribe via JSON after connect
std::string BinanceAdapter::build_ws_url(const std::vector<std::string>& /*symbols*/, int /*channels*/) {
    std::string url = state_.ws_url;
    log_debug("binance", "build_ws_url", "state_.ws_url = '%s'", url.c_str());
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

    log_info("binance", "subscribe", "subscribing to %zu streams via JSON", streams.size());

    // Batch into chunks of streams per SUBSCRIBE message
    // Binance docs allow up to 200+ per message, but "Stream truncated" errors reported at high counts
    // See: https://dev.binance.vision/t/stream-being-closed-with-stream-truncated-websocket-error/12187
    // Conservative increase from 30 to 50 for better throughput while avoiding edge cases
    const size_t BATCH_SIZE = 50;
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

    log_info("binance", "subscribe", "split into %d SUBSCRIBE messages", msg_id - 1);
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
    int ret = http_get(url.c_str(), {}, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        log_event("binance", "exchangeInfo_failed", "status=%ld", resp.status);
        return;
    }
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("binance", "exchangeInfo_parse_error", "JSON parse failed");
        return;
    }

    dom::array symbols_arr;
    if (doc["symbols"].get_array().get(symbols_arr)) return;

    std::unordered_set<std::string> wanted;
    for (const auto& sym : symbols) {
        wanted.insert(symbol_to_venue(sym));
    }

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (dom::element sym_info : symbols_arr) {
        std::string_view sym_sv;
        if (sym_info["symbol"].get_string().get(sym_sv)) continue;
        std::string sym(sym_sv);
        if (!wanted.empty() && wanted.find(sym) == wanted.end()) continue;

        CommonState::InstrumentMeta m;
        dom::array filters;
        if (!sym_info["filters"].get_array().get(filters)) {
            for (dom::element f : filters) {
                std::string_view ft_sv;
                if (f["filterType"].get_string().get(ft_sv)) continue;
                if (ft_sv == "LOT_SIZE") {
                    m.min_qty = fast_json::dom_get_double_str(f, "minQty");
                    m.max_qty = fast_json::dom_get_double_str(f, "maxQty");
                    m.lot_step = fast_json::dom_get_double_str(f, "stepSize");
                } else if (ft_sv == "PRICE_FILTER") {
                    m.price_tick = fast_json::dom_get_double_str(f, "tickSize");
                } else if (ft_sv == "NOTIONAL" || ft_sv == "MIN_NOTIONAL") {
                    m.min_notional = fast_json::dom_get_double_str(f, "minNotional");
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
            symbol_limits_register(state_.venue_id, canonical.c_str(), &lim);
        }
    }
    log_event("binance", "metadata_loaded", "n=%zu", state_.meta.size());
}

void BinanceAdapter::load_trading_fees() {
    // Need api_key AND either HMAC secret or Ed25519 key for signing
    bool can_sign = !state_.api_secret.empty() || (ed25519_signer_ && ed25519_signer_->is_valid());
    if (state_.api_key.empty() || !can_sign) {
        log_warn("binance", "no_api_keys", "cannot fetch real fees without API credentials");
        return;
    }
    if (!rest_allow()) return;
    sleep_backoff();

    uint64_t ts = server_time_ms();
    char query_buf[128];
    snprintf(query_buf, sizeof(query_buf), "recvWindow=5000&timestamp=%llu", (unsigned long long)ts);
    std::string query = query_buf;
    std::string sig = sign_query(query);
    query += "&signature=" + sig;

    std::string url = state_.rest_url + "/api/v3/account?" + query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    int ret = http_get(url.c_str(), headers, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        return;
    }
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return;

    double taker = 0, maker = 0;
    (void)doc["takerCommission"].get_double().get(taker);
    (void)doc["makerCommission"].get_double().get(maker);
    state_.taker_fee_bps = taker;
    state_.maker_fee_bps = maker;

    if (state_.taker_fee_bps > 0.0) {
        log_event("binance", "fees_loaded", "taker=%.2f maker=%.2f bps (from API)",
                  state_.taker_fee_bps, state_.maker_fee_bps);
    } else {
        log_warn("binance", "zero_fees", "API returned 0 fees");
    }
}

// =============================================================================
// Time Synchronization
// =============================================================================
int64_t BinanceAdapter::fetch_server_time_ms() {
    std::string url = state_.rest_url + "/api/v3/time";
    HttpResponse resp;
    int ret = http_get(url.c_str(), {}, resp);
    if (!http_helpers::check_http_result(ret, resp, 200, [this]{ backoff_on_429(); })) {
        return 0;
    }

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return 0;

    int64_t server_time = 0;
    if (!doc["serverTime"].get_int64().get(server_time)) return server_time;
    return 0;
}

// =============================================================================
// User Stream Handler
// =============================================================================
void BinanceAdapter::handle_user_stream(std::string_view event_type, dom::element& data) {
    // Helper lambdas for simdjson DOM access
    auto get_str = [](dom::element& e, const char* key) -> std::string {
        std::string_view sv;
        if (!e[key].get_string().get(sv)) return std::string(sv);
        return {};
    };
    auto get_str_or = [](dom::element& e, const char* key, const char* def) -> std::string {
        std::string_view sv;
        if (!e[key].get_string().get(sv)) return std::string(sv);
        return def;
    };
    auto get_i64 = [](dom::element& e, const char* key) -> int64_t {
        int64_t val = 0;
        (void)e[key].get_int64().get(val);
        return val;
    };
    auto get_u64 = [](dom::element& e, const char* key) -> uint64_t {
        uint64_t val = 0;
        (void)e[key].get_uint64().get(val);
        return val;
    };

    if (event_type == "outboundAccountPosition" && state_.cb_balance) {
        dom::array balances;
        if (!data["B"].get_array().get(balances)) {
            for (dom::element b : balances) {
                venue_balance_t bal{};
                bal.venue_id = state_.venue_id;
                std::string_view currency;
                if (!b["a"].get_string().get(currency))
                    rest_helpers::safe_strcpy(bal.currency, std::string(currency));
                bal.free = fast_json::dom_get_double_str(b, "f");
                bal.locked = fast_json::dom_get_double_str(b, "l");
                bal.total = bal.free + bal.locked;
                bal.ts_local = timer::mono_ns();
                state_.cb_balance(&bal, state_.cb_balance_user);
            }
        }
    }
    else if (event_type == "executionReport") {
        if (state_.cb_order) {
            venue_order_t order{};
            order.venue_id = state_.venue_id;
            snprintf(order.order_id, sizeof(order.order_id), "%lld", (long long)get_i64(data, "i"));
            rest_helpers::safe_strcpy(order.client_order_id, get_str(data, "c"));
            rest_helpers::safe_strcpy(order.symbol, get_str(data, "s"));
            rest_helpers::safe_strcpy(order.side, get_str(data, "S"));
            rest_helpers::safe_strcpy(order.type, get_str(data, "o"));
            rest_helpers::safe_strcpy(order.status, get_str(data, "X"));
            order.price = fast_json::dom_get_double_str(data, "p");
            order.size = fast_json::dom_get_double_str(data, "q");
            order.filled = fast_json::dom_get_double_str(data, "z");
            order.ts_local = timer::mono_ns();
            state_.cb_order(&order, state_.cb_order_user);
        }

        std::string exec_type_str = get_str(data, "x");
        if (state_.cb_fill && exec_type_str == "TRADE") {
            venue_fill_t fill{};
            fill.venue_id = state_.venue_id;
            snprintf(fill.order_id, sizeof(fill.order_id), "%lld", (long long)get_i64(data, "i"));
            snprintf(fill.trade_id, sizeof(fill.trade_id), "%lld", (long long)get_i64(data, "t"));
            rest_helpers::safe_strcpy(fill.symbol, get_str(data, "s"));
            rest_helpers::safe_strcpy(fill.side, get_str(data, "S"));
            fill.price = fast_json::dom_get_double_str(data, "L");
            fill.size = fast_json::dom_get_double_str(data, "l");
            fill.commission = fast_json::dom_get_double_str(data, "n");
            rest_helpers::safe_strcpy(fill.commission_asset, get_str(data, "N"));
            fill.ts_exchange = get_u64(data, "T") * 1000000ULL;
            fill.ts_local = timer::mono_ns();
            state_.cb_fill(&fill, state_.cb_fill_user);
        }

        // OrderEvent mapping (Binance executionReport):
        // c=clientOrderId i=orderId X=status x=execType z=cumQty Z=cumQuote l=lastQty L=lastPx
        // s=symbol S=side n=commission
        std::string client_id = get_str_or(data, "c", "");
        std::string symbol = get_str_or(data, "s", "");
        std::string side_str = get_str_or(data, "S", "");

        std::string venue_id_str;
        int64_t order_id = 0;
        if (!data["i"].get_int64().get(order_id)) {
            venue_id_str = std::string(fast_fmt::i64(order_id));
        }
        double cum_qty = fast_json::dom_get_double_str(data, "z");
        double cum_quote = fast_json::dom_get_double_str(data, "Z");
        double last_qty = fast_json::dom_get_double_str(data, "l");
        double last_price = fast_json::dom_get_double_str(data, "L");
        double avg_price = (cum_qty > 0.0) ? (cum_quote / cum_qty) : 0.0;
        double orig_qty = fast_json::dom_get_double_str(data, "q");
        double remaining_qty = (orig_qty > 0.0) ? (orig_qty - cum_qty) : 0.0;
        if (remaining_qty < 0.0) remaining_qty = 0.0;
        double commission = fast_json::dom_get_double_str(data, "n");

        std::string status = get_str_or(data, "X", "");
        std::string exec_type = get_str_or(data, "x", "");

        OrderEvent ev{};
        ev.venue_id = state_.venue_id;
        ev.ts_ns_local = timer::mono_ns();
        if (!symbol.empty()) ev.symbol = symbol;
        if (!client_id.empty()) ev.client_order_id = client_id;
        if (!venue_id_str.empty()) ev.venue_order_id = venue_id_str;
        ev.filled_qty = cum_qty;
        ev.remaining_qty = remaining_qty;
        ev.avg_price = avg_price;
        ev.last_fill_qty = last_qty;
        ev.last_fill_price = last_price;
        ev.cumulative_quote = cum_quote;
        ev.commission = commission;
        if (!side_str.empty()) {
            char c = side_str[0];
            ev.side = (c == 'B' || c == 'b') ? 1 : (c == 'S' || c == 's') ? -1 : 0;
        }
        uint64_t event_time = 0;
        if (!data["E"].get_uint64().get(event_time)) {
            ev.ts_ns_exchange = static_cast<int64_t>(event_time) * 1000000LL;
        }

        bool publish = true;
        if (exec_type == "NEW" || status == "NEW" || status == "PENDING_NEW") {
            ev.type = OrderEventType::ACKED;
        } else if (exec_type == "REJECTED" || status == "REJECTED") {
            ev.type = OrderEventType::REJECTED;
            ev.error_code = -1;
        } else if (exec_type == "CANCELED" || status == "CANCELED" || status == "EXPIRED") {
            ev.type = OrderEventType::CANCELED;
        } else if (exec_type == "TRADE") {
            ev.type = (status == "FILLED") ? OrderEventType::FILLED : OrderEventType::PARTIAL;
        } else if (exec_type == "REPLACED") {
            ev.type = OrderEventType::ACKED;
        } else {
            publish = false;
        }

        if (publish) {
            queue_order_event(ev);
        }
    }
}

// =============================================================================
// Binance User Data Stream (orders + balance)
// =============================================================================
std::string BinanceAdapter::build_user_ws_url(const std::string& listen_key) const {
    std::string url = state_.ws_url;
    size_t scheme_pos = url.find("://");
    size_t path_pos = (scheme_pos == std::string::npos) ? std::string::npos
                                                        : url.find('/', scheme_pos + 3);
    if (path_pos != std::string::npos) {
        url = url.substr(0, path_pos);
    }
    if (url.back() != '/') url += '/';
    url += "ws/";
    url += listen_key;
    return url;
}

bool BinanceAdapter::fetch_listen_key(std::string* out) {
    if (!out || state_.api_key.empty()) return false;
    if (!rest_allow()) return false;
    sleep_backoff();

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    std::string url = state_.rest_url + "/api/v3/userDataStream";
    if (!http_helpers::check_http_result(http_post(url, headers, "", resp), resp, 200)) {
        log_event("binance", "listenKey_failed", "status=%ld", resp.status);
        return false;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    std::string_view key_sv;
    if (doc["listenKey"].get_string().get(key_sv)) return false;
    if (key_sv.empty()) return false;
    *out = std::string(key_sv);
    return true;
}

bool BinanceAdapter::keepalive_listen_key(const std::string& listen_key) {
    if (listen_key.empty() || state_.api_key.empty()) return false;
    if (!rest_allow()) return false;
    sleep_backoff();

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    std::string url = state_.rest_url + "/api/v3/userDataStream?listenKey=" + listen_key;
    if (!http_helpers::check_http_result(http_put(url, headers, "", resp), resp, 200)) {
        log_event("binance", "listenKey_keepalive_failed", "status=%ld", resp.status);
        return false;
    }
    decay_backoff();
    return true;
}

bool BinanceAdapter::close_listen_key(const std::string& listen_key) {
    if (listen_key.empty() || state_.api_key.empty()) return false;
    if (!rest_allow()) return false;
    sleep_backoff();

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    std::string url = state_.rest_url + "/api/v3/userDataStream?listenKey=" + listen_key;
    if (!http_helpers::check_http_result(http_delete(url.c_str(), headers, resp), resp, 200)) {
        log_event("binance", "listenKey_close_failed", "status=%ld", resp.status);
        return false;
    }
    decay_backoff();
    return true;
}

void BinanceAdapter::start_user_ws_keepalive() {
    if (user_ws_keepalive_running_.exchange(true, std::memory_order_relaxed)) return;
    user_ws_keepalive_thread_ = std::thread([this]() {
        while (user_ws_keepalive_running_.load(std::memory_order_relaxed)) {
            for (int i = 0; i < user_ws_keepalive_sec_; ++i) {
                if (!user_ws_keepalive_running_.load(std::memory_order_relaxed)) return;
                std::this_thread::sleep_for(std::chrono::seconds(1));
            }
            if (!user_ws_keepalive_running_.load(std::memory_order_relaxed)) break;

            std::string key;
            {
                std::lock_guard<std::mutex> lock(user_ws_mtx_);
                key = user_listen_key_;
            }
            if (!key.empty()) {
                std::lock_guard<std::mutex> lock(rest_mutex_);
                if (!keepalive_listen_key(key)) {
                    log_warn("binance", "listenKey_keepalive", "refresh failed");
                }
            }
        }
    });
}

void BinanceAdapter::stop_user_ws_keepalive() {
    if (!user_ws_keepalive_running_.exchange(false, std::memory_order_relaxed)) return;
    if (user_ws_keepalive_thread_.joinable()) {
        user_ws_keepalive_thread_.join();
    }
}

void BinanceAdapter::start_user_ws() {
    if (user_ws_running_.exchange(true, std::memory_order_relaxed)) return;
    if (!state_.ioc) {
        log_event("binance", "user_ws_skip", "no io_context");
        user_ws_running_.store(false, std::memory_order_relaxed);
        return;
    }
    if (state_.api_key.empty()) {
        log_event("binance", "user_ws_skip", "missing api_key");
        user_ws_running_.store(false, std::memory_order_relaxed);
        return;
    }

    std::string listen_key;
    {
        std::lock_guard<std::mutex> lock(rest_mutex_);
        if (!fetch_listen_key(&listen_key)) {
            log_event("binance", "user_ws_skip", "listenKey fetch failed");
            user_ws_running_.store(false, std::memory_order_relaxed);
            return;
        }
    }

    {
        std::lock_guard<std::mutex> lock(user_ws_mtx_);
        user_listen_key_ = listen_key;
    }

    std::string ws_url = build_user_ws_url(listen_key);
    user_ws_client_ = std::make_shared<WsClientAsync>(
        *state_.ioc,
        ws_url,
        [this](std::string_view msg) { handle_ws_message(msg); },
        [this](std::string_view err) {
            user_ws_connected_.store(false, std::memory_order_relaxed);
            log_event("binance", "user_ws_error", "%.*s", (int)err.size(), err.data());
        }
    );

    user_ws_client_->set_ping_interval(state_.ws_ping_sec);
    user_ws_client_->set_max_message_bytes(kMaxWsMessageBytes);
    user_ws_client_->set_on_connect([this]() {
        user_ws_connected_.store(true, std::memory_order_relaxed);
        log_event("binance", "user_ws_connected", "ok");
    });
    user_ws_connected_.store(false, std::memory_order_relaxed);
    user_ws_client_->start();
    start_user_ws_keepalive();
    log_event("binance", "user_ws_start", "url=%s", ws_url.c_str());
}

void BinanceAdapter::stop_user_ws() {
    if (!user_ws_running_.exchange(false, std::memory_order_relaxed)) return;

    stop_user_ws_keepalive();

    {
        std::lock_guard<std::mutex> lock(user_ws_mtx_);
        if (user_ws_client_) {
            user_ws_client_->stop();
            user_ws_client_.reset();
        }
    }
    user_ws_connected_.store(false, std::memory_order_relaxed);

    std::string key;
    {
        std::lock_guard<std::mutex> lock(user_ws_mtx_);
        key = user_listen_key_;
        user_listen_key_.clear();
    }
    if (!key.empty()) {
        std::lock_guard<std::mutex> lock(rest_mutex_);
        close_listen_key(key);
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

    // Zero-allocation: reuse thread-local pre-padded buffer
    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf_ptr = ws_buf.prepare(msg);
    size_t buf_cap = ws_buf.capacity();
    auto doc_result = parser.iterate(buf_ptr, msg.size(), buf_cap);
    if (doc_result.error()) return;
    auto doc = std::move(doc_result).value_unsafe();

    // Subscription ack/error (JSON SUBSCRIBE responses)
    {
        auto result_field = doc["result"];
        auto id_field = doc["id"];
        auto error_field = doc["error"];
        if (!id_field.error() || !result_field.error() || !error_field.error()) {
            long long id = -1;
            auto id_val = id_field.get_int64();
            if (!id_val.error()) id = id_val.value_unsafe();

            if (!error_field.error()) {
                int code = 0;
                std::string_view msg_sv;
                auto err_obj = error_field.get_object();
                if (!err_obj.error()) {
                    auto code_field = err_obj.value_unsafe()["code"];
                    auto msg_field = err_obj.value_unsafe()["msg"];
                    auto code_val = code_field.get_int64();
                    if (!code_val.error()) code = (int)code_val.value_unsafe();
                    (void)msg_field.get_string().get(msg_sv);  // Best-effort msg extraction
                }
                log_event("binance", "sub_error", "id=%lld code=%d msg=%.*s",
                          id, code, (int)msg_sv.size(), msg_sv.data());
                return;
            }

            if (!result_field.error()) {
                if (result_field.is_null()) {
                    log_event("binance", "sub_ack", "id=%lld result=null", id);
                } else {
                    std::string_view res_sv;
                    if (!result_field.get_string().get(res_sv)) {
                        log_event("binance", "sub_ack", "id=%lld result=%.*s",
                                  id, (int)res_sv.size(), res_sv.data());
                    } else {
                        log_event("binance", "sub_ack", "id=%lld result=non-null", id);
                    }
                }
                return;
            }
        }
    }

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
        doc_result = parser.iterate(buf_ptr, msg.size(), buf_cap);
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
            doc_result = parser.iterate(buf_ptr, msg.size(), buf_cap);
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
    if (event_type == "trade" || event_type == "aggTrade") [[likely]] {
        if (state_.cb_trade) [[likely]] {
            venue_trade_t trade{};

            auto sym_val = data_obj["s"].get_string();
            if (sym_val.error()) return;
            std::string_view sym_sv = sym_val.value_unsafe();

            const auto* entry = state_.sym_cache.lookup(sym_sv);
            init_trade(trade, sym_sv, entry);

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
    if (event_type == "depthUpdate") [[likely]] {
        auto sym_val = data_obj["s"].get_string();
        if (sym_val.error()) return;
        std::string_view sym_sv = sym_val.value_unsafe();

        const auto* entry = state_.sym_cache.lookup(sym_sv);

        auto U_val = data_obj["U"];
        auto u_val = data_obj["u"];
        if (U_val.error() || u_val.error()) return;

        std::string sym(sym_sv);
        uint64_t first_id = sj_get_uint64(U_val.value_unsafe());
        uint64_t final_id = sj_get_uint64(u_val.value_unsafe());

        venue_quote_t quote{};
        bool emit_quote = false;
        size_t n_bids = 0, n_asks = 0;
        bool need_snapshot = false;

        {
            std::lock_guard<std::mutex> lock(state_.books_mtx);
            auto& book = state_.get_or_create_book(sym);

            // Read current state (lock-free read from front buffer)
            const auto& front = book.front();
            if (!front.ready) {
                need_snapshot = true;
            } else if (final_id < front.update_id + 1) {
                // Stale update; ignore
                return;
            } else if (first_id > front.update_id + 1) [[unlikely]] {
                // Gap detected - resync via REST snapshot
                book.clear();
                need_snapshot = true;
            } else [[likely]] {
                // Apply incremental update using double-buffer write
                auto& back = book.begin_write();
                auto bids_arr = data_obj["b"].get_array();
                if (!bids_arr.error()) {
                    for (auto lvl : bids_arr.value_unsafe()) {
                        auto arr = lvl.get_array().value_unsafe();
                        auto it = arr.begin();
                        auto px_elem = (*it).value_unsafe(); ++it;
                        auto qty_elem = (*it).value_unsafe();
                        double px = sj_get_double(px_elem);
                        double qty = sj_get_double(qty_elem);
                        if (qty == 0.0) back.bids.erase(px);
                        else back.bids[px] = qty;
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
                        if (qty == 0.0) back.asks.erase(px);
                        else back.asks[px] = qty;
                        n_asks++;
                    }
                }
                back.update_id = final_id;
                book.end_write();

                // Read updated book for quote emission
                const auto& updated = book.front();
                if (state_.cb_quote && updated.ready && !updated.bids.empty() && !updated.asks.empty()) {
                    init_quote(quote, sym, entry);
                    // Use flat_book accessors (bids are sorted ascending, best at rbegin)
                    quote.bid = flat_book::best_bid_price(updated.bids);
                    quote.bid_size = flat_book::best_bid_size(updated.bids);
                    quote.ask = flat_book::best_ask_price(updated.asks);
                    quote.ask_size = flat_book::best_ask_size(updated.asks);
                    quote.ts_local = timer::mono_ns();
                    emit_quote = true;
                }
            }
        }

        if (need_snapshot) {
            schedule_book_snapshot(sym);
            return;
        }

        if (state_.cb_depth) {
            venue_depth_t depth{};
            init_depth(depth, sym, entry);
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

    if (is_quote && state_.cb_quote) [[likely]] {
        // Re-parse document for bookTicker fields
        doc_result = parser.iterate(buf_ptr, msg.size(), buf_cap);
        if (doc_result.error()) return;
        doc = std::move(doc_result).value_unsafe();
        auto obj_result = doc.get_object();
        if (obj_result.error()) return;
        data_obj = obj_result.value_unsafe();
        venue_quote_t quote{};

        auto sym_val = data_obj["s"].get_string();
        if (sym_val.error()) return;
        std::string_view sym_sv = sym_val.value_unsafe();

        const auto* entry = state_.sym_cache.lookup(sym_sv);
        init_quote(quote, sym_sv, entry);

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

    // === User Stream (simdjson DOM) ===
    if (event_type == "outboundAccountPosition" || event_type == "executionReport") {
        auto& parser = fast_json::get_dom_parser();
        auto& ws_buf = fast_json::get_ws_buffer();
        const char* buf_ptr = ws_buf.prepare(msg);
        dom::element doc;
        if (parser.parse(buf_ptr, msg.size(), false).get(doc)) return;

        // Handle "data" wrapper if present
        dom::element data;
        if (doc["data"].get(data)) {
            data = doc;  // No wrapper, use doc directly
        }
        handle_user_stream(event_type, data);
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
    if (order_payload_log::enabled()) {
        std::string redacted = order_payload_log::redact_query_params(std::string_view(query, qlen),
                                                                      {"signature"});
        std::string payload = std::string("/api/v3/order?") + redacted;
        order_payload_log::log("binance", "rest", payload, "market");
    }

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    if (http_post(url, headers, "", resp, hft_order_options()) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!doc["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    rest_helpers::safe_strcpy(out->symbol, bn_sym);
    rest_helpers::safe_strcpy(out->side, side);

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
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(response);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return false;

    dom::element result;
    if (doc["result"].get(result)) return false;

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!result["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    rest_helpers::safe_strcpy(out->symbol, bn_sym);
    rest_helpers::safe_strcpy(out->side, side);

    std::string_view exec_qty_sv;
    if (!result["executedQty"].get_string().get(exec_qty_sv))
        fast_parse::parse_double(exec_qty_sv, out->size);
    std::string_view cum_quote_sv;
    if (!result["cummulativeQuoteQty"].get_string().get(cum_quote_sv) && out->size > 0) {
        double cum_quote = 0.0;
        fast_parse::parse_double(cum_quote_sv, cum_quote);
        out->price = cum_quote / out->size;
    }
    out->ts_local = timer::mono_ns();
    return true;
}

int BinanceAdapter::place_market_impl(const char* symbol, const char* side,
                                       double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("market") != 0) return -1;

    std::string bn_sym = symbol_to_venue(symbol);
    double ref_price = get_book_reference_price(bn_sym, side);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, ref_price, &adj_qty)) [[unlikely]] {
        emit_error("order rejected: validation failed");
        return -1;
    }

    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";

    // Try FIX first (lowest latency)
#if USE_BINANCE_FIX
    if (use_fix_.load() && fix_executor_ && fix_executor_->is_connected()) {
        std::string fix_sym = bn_sym;
        for (char& c : fix_sym) c = std::toupper(c);

        int rc = fix_executor_->place_market_order(fix_sym, side, adj_qty, out);
        if (rc == 0) {
            out->venue_id = state_.venue_id;
            strncpy(out->symbol, bn_sym.c_str(), sizeof(out->symbol) - 1);
            strncpy(out->side, side, sizeof(out->side) - 1);
            out->ts_local = timer::mono_ns();
            log_event("binance", "fix_order_ack", "qty=%.8f px=%.8f", out->size, out->price);
            return 0;
        }
        // FIX failed, fall through to WS API
        log_warn("binance", "fix_order_fail", "FIX order failed (rc=%d), trying WS API", rc);
    }
#endif

    // Try WS API second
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
        state_.ws_orders_fallback.fetch_add(1, std::memory_order_relaxed);
    }

    // REST fallback
    return place_market_rest(bn_sym, side, adj_qty, out);
}

int BinanceAdapter::place_limit_impl(const char* symbol, const char* side,
                                      double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("limit") != 0) return -1;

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
    if (order_payload_log::enabled()) {
        std::string redacted = order_payload_log::redact_query_params(std::string_view(query, qlen),
                                                                      {"signature"});
        std::string payload = std::string("/api/v3/order?") + redacted;
        order_payload_log::log("binance", "rest", payload, "limit");
    }

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    if (http_post(url, headers, "", resp) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return -1;

    out->venue_id = state_.venue_id;
    int64_t order_id = 0;
    if (!doc["orderId"].get_int64().get(order_id))
        snprintf(out->order_id, sizeof(out->order_id), "%lld", (long long)order_id);
    rest_helpers::safe_strcpy(out->symbol, bn_sym);
    rest_helpers::safe_strcpy(out->side, side);
    rest_helpers::safe_strcpy(out->type, "limit");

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
    if (order_payload_log::enabled()) {
        std::string redacted = order_payload_log::redact_query_params(std::string_view(query, qlen),
                                                                      {"signature"});
        std::string payload = std::string("/api/v3/order?") + redacted;
        order_payload_log::log("binance", "rest", payload, tif);
    }

    std::vector<std::string> headers = {api_header_};
    HttpResponse resp;
    if (http_post(url, headers, "", resp, hft_order_options()) != 0 || resp.status != 200) {
        if (resp.status == 429) backoff_on_429();
        log_event("binance", "order_failed", "tif=%s status=%ld body=%s",
                  tif, resp.status, resp.body.substr(0, 200).c_str());
        return -1;
    }
    decay_backoff();

    auto& parser = fast_json::get_dom_parser();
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
    rest_helpers::safe_strcpy(out->symbol, bn_sym);
    rest_helpers::safe_strcpy(out->side, side);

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
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("ioc") != 0) return -1;

    std::string bn_sym = symbol_to_venue(symbol);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, price, &adj_qty)) {
        emit_error("ioc rejected: validation failed");
        return -1;
    }

    // Try FIX first (lowest latency)
#if USE_BINANCE_FIX
    if (use_fix_.load() && fix_executor_ && fix_executor_->is_connected()) {
        std::string fix_sym = bn_sym;
        for (char& c : fix_sym) c = std::toupper(c);

        int rc = fix_executor_->place_ioc_order(fix_sym, side, adj_qty, price, out);
        if (rc == 0) {
            out->venue_id = state_.venue_id;
            strncpy(out->symbol, bn_sym.c_str(), sizeof(out->symbol) - 1);
            strncpy(out->side, side, sizeof(out->side) - 1);
            out->ts_local = timer::mono_ns();
            log_event("binance", "fix_ioc_ack", "qty=%.8f px=%.8f", out->size, out->price);
            return 0;
        }
        log_warn("binance", "fix_ioc_fail", "FIX IOC failed (rc=%d), trying REST", rc);
    }
#endif

    return place_limit_tif_rest(bn_sym, side, adj_qty, price, "IOC", out);
}

int BinanceAdapter::place_fok_impl(const char* symbol, const char* side,
                                    double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);
    if (check_order_preconditions("fok") != 0) return -1;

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
    char query_buf[64];
    snprintf(query_buf, sizeof(query_buf), "timestamp=%llu", (unsigned long long)timer::wall_ms());
    std::string query = query_buf;
    std::string sig = sign_query(query);
    query += "&signature=" + sig;

    std::string url = state_.rest_url + "/api/v3/account?" + query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return rest_helpers::clear_count_and_fail(n);

    dom::array balances_arr;
    if (doc["balances"].get_array().get(balances_arr)) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (dom::element b : balances_arr) {
        if (count >= max) break;
        double free = fast_json::dom_get_double_str(b, "free");
        double locked = fast_json::dom_get_double_str(b, "locked");
        if (free > 0.0 || locked > 0.0) {
            out[count].venue_id = state_.venue_id;
            std::string_view asset_sv;
            if (!b["asset"].get_string().get(asset_sv)) {
                rest_helpers::safe_strcpy(out[count].currency, std::string(asset_sv));
            }
            out[count].free = free;
            out[count].locked = locked;
            out[count].total = free + locked;
            out[count].ts_local = timer::mono_ns();
            count++;
        }
    }
    *n = count;
    return 0;
}

// get_balance_impl: Uses default from BaseAdapter

int BinanceAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!order_id || !*order_id) return -1;
    if (state_.api_key.empty() || state_.api_secret.empty()) return -1;
    if (!rest_allow()) return -1;
    sleep_backoff();

    std::string raw(order_id);
    std::string symbol;
    std::string oid;
    size_t sep = raw.find('|');
    if (sep != std::string::npos) {
        symbol = raw.substr(0, sep);
        oid = raw.substr(sep + 1);
    } else {
        oid = raw;
    }

    if (symbol.empty()) {
        log_warn("binance", "cancel_missing_symbol", "order_id=%s", raw.c_str());
        return -1;
    }

    // Convert canonical symbol (e.g., BTC/USDT) to venue symbol if needed
    if (symbol.find('/') != std::string::npos) {
        symbol = symbol_to_venue(symbol);
    }

    uint64_t ts = server_time_ms();
    char query[512];
    int qlen = snprintf(query, sizeof(query),
        "symbol=%s&orderId=%s&recvWindow=5000&timestamp=%llu",
        symbol.c_str(), oid.c_str(), (unsigned long long)ts);
    std::string sig = sign_query(std::string(query, qlen));
    qlen += snprintf(query + qlen, sizeof(query) - qlen, "&signature=%s", sig.c_str());

    std::string url = state_.rest_url + "/api/v3/order?" + std::string(query, qlen);
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_delete(url.c_str(), headers, resp), resp, 200)) {
        return -1;
    }
    return 0;
}

int BinanceAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    char query_buf[64];
    snprintf(query_buf, sizeof(query_buf), "timestamp=%llu", (unsigned long long)timer::wall_ms());
    std::string query = query_buf;
    std::string sig = sign_query(query);
    query += "&signature=" + sig;

    std::string url = state_.rest_url + "/api/v3/openOrders?" + query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), headers, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) return rest_helpers::clear_count_and_fail(n);

    dom::array orders_arr;
    if (doc.get_array().get(orders_arr)) return rest_helpers::clear_count_and_fail(n);

    size_t count = 0;
    for (dom::element o : orders_arr) {
        if (count >= max) break;
        out[count].venue_id = state_.venue_id;

        int64_t order_id = 0;
        o["orderId"].get_int64().get(order_id);
        snprintf(out[count].order_id, sizeof(out[count].order_id), "%lld", (long long)order_id);

        std::string_view sv;
        if (!o["symbol"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].symbol, std::string(sv));
        if (!o["side"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].side, std::string(sv));
        if (!o["status"].get_string().get(sv)) rest_helpers::safe_strcpy(out[count].status, std::string(sv));

        out[count].price = fast_json::dom_get_double_str(o, "price");
        out[count].size = fast_json::dom_get_double_str(o, "origQty");
        out[count].filled = fast_json::dom_get_double_str(o, "executedQty");
        out[count].ts_local = timer::mono_ns();
        count++;
    }
    *n = count;
    return 0;
}

// =============================================================================
// Async Order Implementation (True non-blocking via WS API)
// =============================================================================

// Context for tracking async order and invoking callback
// Uses fixed-size buffers to enable lock-free pooling (no std::string allocation)
struct AsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    char bn_sym[32];   // Fixed buffer (Binance symbols max ~20 chars)
    char side[8];      // "buy" or "sell"
    bool from_pool;    // Track if allocated from pool (for release)
};

// DRY: Use consolidated lock-free pool template (replaces ~35 lines of manual pool code)
static LockFreePool<AsyncOrderContext, 32> g_async_order_pool;

async_order_t* BinanceAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                        double size, on_async_order_cb cb, void* user) {
    // Pre-flight checks (synchronous validation)
#if USE_BINANCE_FIX
    bool have_fix = use_fix_.load() && fix_executor_ && fix_executor_->is_connected();
#else
    bool have_fix = false;
#endif
    bool have_ws = ws_api_enabled_.load() && ws_api_ && ws_api_->is_connected();

    if (!have_fix && !have_ws) {
        log_event("binance", "async_market", "No async API available, use sync path");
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
    double ref_price = get_book_reference_price(bn_sym, side);
    double adj_qty = size;
    if (!validate_order(bn_sym, size, ref_price, &adj_qty)) {
        emit_error("async order rejected: validation failed");
        return nullptr;
    }

    // Create async order handle (from pool or heap)
    static std::atomic<uint64_t> s_order_id{1};
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

#if USE_BINANCE_FIX
    // Try FIX first (lowest latency)
    if (have_fix) {
        std::string fix_sym = bn_sym;
        for (char& c : fix_sym) c = std::toupper(c);

        async_order_t* fix_order = fix_executor_->place_market_order_async(
            fix_sym, side, adj_qty, cb, user);

        if (fix_order) {
            fix_order->venue_id = state_.venue_id;
            log_event("binance", "fix_async_submit", "sym=%s side=%s qty=%.8f",
                      bn_sym.c_str(), side, adj_qty);
            return fix_order;
        }
        log_warn("binance", "fix_async_fail", "FIX async failed, trying WS API");
    }
#endif

    // Fall back to WS API
    if (!have_ws) {
        return nullptr;
    }

    // Create context for callback (pool-allocated to avoid hot path heap allocation)
    auto [ctx, from_pool] = g_async_order_pool.acquire();
    ctx->order = order;
    ctx->callback = cb;
    ctx->user = user;
    ctx->from_pool = from_pool;
    strncpy(ctx->bn_sym, bn_sym.c_str(), sizeof(ctx->bn_sym) - 1);
    ctx->bn_sym[sizeof(ctx->bn_sym) - 1] = '\0';
    strncpy(ctx->side, side, sizeof(ctx->side) - 1);
    ctx->side[sizeof(ctx->side) - 1] = '\0';

    // Submit to WS API (non-blocking)
    const char* side_str = (strcmp(side, "buy") == 0) ? "BUY" : "SELL";
    std::string ws_sym = bn_sym;
    for (char& c : ws_sym) c = std::toupper(c);

    ws_api_->place_market_order(ws_sym, side_str, adj_qty,
        [this, ctx](bool success, const std::string& response) {
            // This callback runs on IO thread
            ctx->order->complete_time_ns = timer::mono_ns();

            if (success && parse_ws_fill(response, ctx->bn_sym, ctx->side, &ctx->order->fill)) {
                async_order_status_update(ctx->order, ASYNC_ORDER_FILLED);
                ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                log_event("binance", "async_fill", "id=%s price=%.8f size=%.8f",
                          ctx->order->fill.order_id, ctx->order->fill.price, ctx->order->fill.size);
            } else {
                ctx->order->error_msg = "WS API order failed or no fill";
                async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                log_event("binance", "async_reject", "response=%s", response.c_str());
            }

            // Invoke user callback if provided
            if (ctx->callback) {
                ctx->callback(ctx->order, ctx->user);
            }

            g_async_order_pool.release(ctx, ctx->from_pool);
        });

    log_event("binance", "async_submit", "id=%llu sym=%s side=%s qty=%.8f",
              (unsigned long long)order->id, bn_sym.c_str(), side, adj_qty);

    return order;
}

async_order_t* BinanceAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                     double size, double price,
                                                     on_async_order_cb cb, void* user) {
#if USE_BINANCE_FIX
    // Try FIX if available (supports async IOC)
    if (use_fix_.load() && fix_executor_ && fix_executor_->is_connected()) {
        std::string bn_sym = symbol_to_venue(symbol);
        std::string fix_sym = bn_sym;
        for (char& c : fix_sym) c = std::toupper(c);

        async_order_t* fix_order = fix_executor_->place_ioc_order_async(
            fix_sym, side, size, price, cb, user);

        if (fix_order) {
            fix_order->venue_id = state_.venue_id;
            log_event("binance", "fix_ioc_async_submit", "sym=%s side=%s qty=%.8f px=%.8f",
                      bn_sym.c_str(), side, size, price);
            return fix_order;
        }
    }
#endif

    // WS API doesn't support IOC async, fall back to sync
    log_event("binance", "ioc_async", "No async IOC available - use sync path");
    (void)cb; (void)user;
    return nullptr;
}

void BinanceAdapter::on_disconnect() {
    book_snap_shutdown_.store(true, std::memory_order_relaxed);
    std::vector<std::thread> threads;
    {
        std::lock_guard<std::mutex> lock(book_snap_mtx_);
        threads.swap(book_snap_threads_);
        book_snap_inflight_.clear();
    }
    for (auto& t : threads) {
        if (t.joinable()) {
            t.join();
        }
    }

    if (ws_api_) {
        ws_api_enabled_.store(false);
        ws_api_->disconnect();
        log_event("binance", "ws_api_stats", "sent=%llu fallback=%llu",
                  (unsigned long long)ws_orders_sent_.load(),
                  (unsigned long long)state_.ws_orders_fallback.load());
        ws_api_.reset();
    }

    stop_user_ws();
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
