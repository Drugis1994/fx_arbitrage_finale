// binance_adapter.cpp - Binance adapter implementation
// Refactored using BaseAdapter CRTP (~600 lines, down from 1669)

#include "binance_adapter.h"
#include "base_adapter_impl.h"
#include "http/http_client.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "utilities/lock_free_pool.h"
#include "parsing/simdjson_helpers.h"
#include "Websocket/ws_constants.h"
#include "utils/logger.h"
#include "utils/order_payload_log.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "registry/symbol_limits_registry.h"
#include "core/config/params.h"
#include <chrono>
#include <cstdlib>
#include <cstring>
#include <thread>

using namespace simdjson;

namespace adapter {
namespace {
constexpr size_t kMaxWsMessageBytes = ws::DEFAULT_MAX_MESSAGE_BYTES;
}

// Book Snapshots: See binance_book_snapshot.cpp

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

    // Initialize ultra-fast HMAC signer with IPAD/OPAD pre-computation
    if (!state_.api_secret.empty()) {
        hmac_signer_.init(state_.api_secret);
        hmac_signer_.warmup();  // Pre-heat caches for first order
        auth::warmup_hmac_ultra(state_.api_secret);  // Warm thread-local signers too
    }

    // FIX execution disabled (OrderSocketExecutor is the only execution path).
}

void BinanceAdapter::configure_ws_client(WsClientAsync& client) {
    // Binance spot limit: 5 incoming messages/sec (includes subscribe frames)
    client.set_sub_delay_ms(params::network::BINANCE_SUB_DELAY_MS);
    client.set_max_message_bytes(kMaxWsMessageBytes);

    const char* dbg = std::getenv("BINANCE_WS_DEBUG");
    if (dbg && *dbg && std::strcmp(dbg, "0") != 0) {
        int frames = 3;
        if (const char* env_frames = std::getenv("BINANCE_WS_DEBUG_FRAMES")) {
            int parsed = std::atoi(env_frames);
            if (parsed > 0) frames = parsed;
        }
        ws_debug_enabled_ = true;
        client.set_debug_subscribe(true);
        client.set_debug_frames(frames);
        fprintf(stderr, "binance ws_debug: enabled frames=%d\n", frames);
    }

    // WS order API disabled (OrderSocketExecutor is the only execution path).
}

int BinanceAdapter::connect_impl(const char** symbols, size_t n_symbols, int channels) {
    int rc = BaseAdapter<BinanceAdapter>::connect_impl(symbols, n_symbols, channels);
    if (rc != 0) return rc;

    depth_delta_buffers_.reset();
    depth_delta_buffers_size_ = n_symbols;
    if (n_symbols > 0) {
        depth_delta_buffers_ = std::make_unique<orderbook::DepthDeltaBuffer[]>(n_symbols);
        for (size_t i = 0; i < n_symbols; ++i) {
            depth_delta_buffers_[i].reset();
        }
    }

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
    // Use Ed25519 if available (fastest)
    if (ed25519_signer_ && ed25519_signer_->is_valid()) {
        return ed25519_signer_->sign(query);
    }
    // Use ultra-fast HMAC with IPAD/OPAD pre-computation (~70ns)
    if (hmac_signer_.is_valid()) {
        return std::string(hmac_signer_.sign_hex(query));
    }
    // Fallback to thread-local ultra-fast path
    return std::string(auth::hmac_sha256_hex_ultra(state_.api_secret, query));
}

// Zero-allocation signing for prebuilt orders (hot path)
// Returns string_view to thread-local buffer - ZERO ALLOCATION
std::string_view BinanceAdapter::sign_query_view(std::string_view query) {
    // Use ultra-fast HMAC with IPAD/OPAD pre-computation (~70ns)
    if (hmac_signer_.is_valid()) {
        return hmac_signer_.sign_hex(query);
    }
    // Fallback to thread-local ultra-fast path
    return auth::hmac_sha256_hex_ultra(state_.api_secret, query);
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

// Build JSON SUBSCRIBE message(s) for all streams
// Binance limits: 200 streams per SUBSCRIBE message, 1024 total per connection
std::string BinanceAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    if (symbols.empty()) return "";

    std::vector<std::string> other_streams;
    std::vector<std::string> depth_streams;
    other_streams.reserve(symbols.size() * params::buffers::STREAMS_PER_SYMBOL_MAX);
    depth_streams.reserve(symbols.size());

    for (const auto& sym : symbols) {
        std::string bn_sym = symbol_to_venue(sym);
        for (char& c : bn_sym) c = std::tolower(c);

        if (channels & CHANNEL_QUOTES) {
            other_streams.push_back(bn_sym + "@bookTicker");
        }
        if (channels & CHANNEL_TRADES) {
            other_streams.push_back(bn_sym + "@aggTrade");
        }
        if (channels & CHANNEL_DEPTH) {
            // Depth update interval: params::venues::binance::DEPTH_UPDATE_MS
            depth_streams.push_back(bn_sym + "@depth@" + std::to_string(params::venues::binance::DEPTH_UPDATE_MS) + "ms");
        }
    }

    log_info("binance", "subscribe", "subscribing to %zu streams (depth=%zu) via JSON",
             other_streams.size() + depth_streams.size(), depth_streams.size());

    std::string result;
    int msg_id = 1;

    auto append_batches = [&](const std::vector<std::string>& list, size_t batch_size) {
        if (list.empty() || batch_size == 0) return;
        for (size_t i = 0; i < list.size(); i += batch_size) {
            size_t end = std::min(i + batch_size, list.size());
            std::string params_json = build_json_array(list, i, end);
            std::string msg;
            msg.reserve(64 + params_json.size());
            msg += R"({"method":"SUBSCRIBE","params":)";
            msg += params_json;
            msg += R"(,"id":)";
            msg += std::to_string(msg_id++);
            msg += '}';
            if (!result.empty()) result += '\n';
            result += msg;
        }
    };

    append_batches(other_streams, params::venues::binance::SUBSCRIBE_BATCH);
    append_batches(depth_streams, params::venues::binance::DEPTH_SUBSCRIBE_BATCH);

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
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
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
                .price_precision = params::buffers::DEFAULT_PRICE_PRECISION,
                .qty_precision = params::buffers::DEFAULT_QTY_PRECISION
            };
            symbol_limits_register(state_.venue_id, canonical.c_str(), &lim);
        }

        // Initialize prebuilt orders for this symbol (both BUY and SELL)
        // Calculate qty_precision from lot_step (e.g., 0.00001 -> 5)
        int qty_prec = 0;
        if (m.lot_step > 0.0) {
            double step = m.lot_step;
            while (step < 1.0 && qty_prec < params::buffers::MAX_DECIMAL_PLACES) {
                step *= 10.0;
                qty_prec++;
            }
        }
        symbol_prebuilts_.init_symbol(sym.c_str(), "BUY", qty_prec, m.lot_step, m.min_notional);
        symbol_prebuilts_.init_symbol(sym.c_str(), "SELL", qty_prec, m.lot_step, m.min_notional);
    }
    log_event("binance", "metadata_loaded", "n=%zu prebuilts=%zu",
              state_.meta.size(), symbol_prebuilts_.size());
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
    char query_buf[params::buffers::TEMP_FORMAT_BUFFER_MEDIUM];
    snprintf(query_buf, sizeof(query_buf), "recvWindow=%d&timestamp=%llu",
             params::venues::binance::RECV_WINDOW_MS, (unsigned long long)ts);
    std::string query = query_buf;
    std::string sig = sign_query(query);
    query += "&signature=" + sig;

    std::string url = state_.rest_url + "/api/v3/account?" + query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    int ret = http_get(url.c_str(), headers, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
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
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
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

// User Stream: See binance_user_stream.cpp

// =============================================================================
// WebSocket Message Handler (HOT PATH)
// =============================================================================
void BinanceAdapter::handle_ws_message(std::string_view msg) {
    record_activity();
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        TRACE_ONCE("ws_handle_message", "adapter=binance");
    }
    const uint64_t now_cycles = tsc_cycles();

    emit_ws_message(msg);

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
                if constexpr (params::apps::ENABLE_HOT_LOGGING) {
                    log_event("binance", "sub_error", "id=%lld code=%d msg=%.*s",
                              id, code, (int)msg_sv.size(), msg_sv.data());
                }
                if (ws_debug_enabled_) {
                    log_event("binance", "sub_error_debug", "id=%lld code=%d msg=%.*s",
                              id, code, (int)msg_sv.size(), msg_sv.data());
                }
                return;
            }

            if (!result_field.error()) {
                if constexpr (params::apps::ENABLE_HOT_LOGGING) {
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
                }
                if (ws_debug_enabled_ && !sub_ack_logged_) {
                    sub_ack_logged_ = true;
                    if (result_field.is_null()) {
                        log_event("binance", "sub_ack_debug", "id=%lld result=null", id);
                    } else {
                        std::string_view res_sv;
                        if (!result_field.get_string().get(res_sv)) {
                            log_event("binance", "sub_ack_debug", "id=%lld result=%.*s",
                                      id, (int)res_sv.size(), res_sv.data());
                        } else {
                            log_event("binance", "sub_ack_debug", "id=%lld result=non-null", id);
                        }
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

    if (ws_debug_enabled_ && !first_data_logged_) {
        std::string_view data_type = event_type;
        if (data_type.empty()) {
            data_type = is_bookTicker_raw ? std::string_view("bookTicker_raw")
                                          : std::string_view("unknown");
        }
        log_event("binance", "ws_first_data", "type=%.*s combined=%d raw_bookTicker=%d",
                  (int)data_type.size(), data_type.data(),
                  is_combined ? 1 : 0, is_bookTicker_raw ? 1 : 0);
        first_data_logged_ = true;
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

            trade.ts_local_cycles = now_cycles;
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
        orderbook::DepthDeltaBuffer* delta_buf = nullptr;

        // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
        hft::HftOrderBook* book_ptr = nullptr;
        if (entry) [[likely]] {
            book_ptr = state_.get_book_fast(entry->instrument_id);
            delta_buf = depth_delta_buffer(entry->instrument_id);
        }
        if (!book_ptr) [[unlikely]] {
            return;
        }
        auto& book = *book_ptr;

        {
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
            }

            if (need_snapshot) {
                if (!delta_buf || delta_buf->overflowed()) {
                    book.clear();
                    schedule_book_snapshot(sym);
                    return;
                }

                orderbook::DepthDelta delta{};
                delta.seq_start = first_id;
                delta.seq_end = final_id;

                auto bids_arr = data_obj["b"].get_array();
                if (!bids_arr.error()) {
                    for (auto lvl : bids_arr.value_unsafe()) {
                        if (delta.n_bids >= params::buffers::DEPTH_DELTA_MAX_LEVELS) {
                            delta_buf->mark_overflow();
                            book.clear();
                            schedule_book_snapshot(sym);
                            return;
                        }
                        auto arr = lvl.get_array().value_unsafe();
                        auto it = arr.begin();
                        auto px_elem = (*it).value_unsafe(); ++it;
                        auto qty_elem = (*it).value_unsafe();
                        double px = sj_get_double(px_elem);
                        double qty = sj_get_double(qty_elem);
                        delta.bids[delta.n_bids++] = {px, qty};
                    }
                }
                auto asks_arr = data_obj["a"].get_array();
                if (!asks_arr.error()) {
                    for (auto lvl : asks_arr.value_unsafe()) {
                        if (delta.n_asks >= params::buffers::DEPTH_DELTA_MAX_LEVELS) {
                            delta_buf->mark_overflow();
                            book.clear();
                            schedule_book_snapshot(sym);
                            return;
                        }
                        auto arr = lvl.get_array().value_unsafe();
                        auto it = arr.begin();
                        auto px_elem = (*it).value_unsafe(); ++it;
                        auto qty_elem = (*it).value_unsafe();
                        double px = sj_get_double(px_elem);
                        double qty = sj_get_double(qty_elem);
                        delta.asks[delta.n_asks++] = {px, qty};
                    }
                }

                if (!delta_buf->push(delta)) {
                    book.clear();
                    schedule_book_snapshot(sym);
                    return;
                }
                schedule_book_snapshot(sym);
                return;
            }

            // Apply incremental update using double-buffer write (AoS truth, SoA scratch)
            hft::ob::ScratchBook scratch;
            scratch.reset();

            auto bids_arr = data_obj["b"].get_array();
            if (!bids_arr.error()) {
                for (auto lvl : bids_arr.value_unsafe()) {
                    auto arr = lvl.get_array().value_unsafe();
                    auto it = arr.begin();
                    auto px_elem = (*it).value_unsafe(); ++it;
                    auto qty_elem = (*it).value_unsafe();
                    double px = sj_get_double(px_elem);
                    double qty = sj_get_double(qty_elem);
                    if (!scratch.bids.push(px, qty)) {
                        book.clear();
                        schedule_book_snapshot(sym);
                        return;
                    }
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
                    if (!scratch.asks.push(px, qty)) {
                        book.clear();
                        schedule_book_snapshot(sym);
                        return;
                    }
                }
            }

            n_bids = scratch.bids.count;
            n_asks = scratch.asks.count;

            auto& back = book.begin_write();
            back.apply_delta(scratch);
            back.update_id = final_id;
            book.end_write();
            book.mark_delta(final_id, now_cycles);

            // Read updated book for quote emission
            const auto& updated = book.front();
            if (state_.cb_quote && updated.ready && !updated.bids_empty() && !updated.asks_empty()) {
                init_quote(quote, sym, entry);
                quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                // AoS: use FullBook accessors directly
                quote.bid = updated.best_bid();
                quote.bid_size = updated.best_bid_size();
                quote.ask = updated.best_ask();
                quote.ask_size = updated.best_ask_size();
                quote.ts_local_cycles = now_cycles;
                if (quote.bid > 0.0 && quote.ask > 0.0) {
                    emit_quote = true;
                }
            }
        }

        if (state_.cb_depth) {
            venue_depth_t depth{};
            init_depth(depth, sym, entry);
            depth.is_snapshot = 0;
            depth.update_id = final_id;
            depth.seq_start = first_id;
            depth.seq_end = final_id;
            depth.ts_local_cycles = now_cycles;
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
        quote.source = VENUE_QUOTE_SOURCE_WS;

        auto bid_val = data_obj["b"];
        auto bid_sz_val = data_obj["B"];
        auto ask_val = data_obj["a"];
        auto ask_sz_val = data_obj["A"];

        quote.bid = sj_get_double(bid_val.value_unsafe());
        quote.bid_size = sj_get_double(bid_sz_val.value_unsafe());
        quote.ask = sj_get_double(ask_val.value_unsafe());
        quote.ask_size = sj_get_double(ask_sz_val.value_unsafe());
        if (quote.bid <= 0.0 || quote.ask <= 0.0) return;
        quote.ts_local_cycles = now_cycles;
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

// REST Trading, Async Orders: See binance_rest_orders.cpp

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

    stop_user_ws();
}

} // namespace adapter

// =============================================================================
// C Factory Function
// =============================================================================
venue_stream_t* binance_stream_create(const venue_config_t* cfg) {
    using namespace adapter;

    TRACE_ONCE("adapter_create", "adapter=binance");
    auto* stream = create_adapter_stream<BinanceAdapter>(cfg, "binance");
    WIRE_ADAPTER_INTERFACE(stream, BinanceAdapter, binance);

    // WS order API is disabled; no initialization required.

    return stream;
}
