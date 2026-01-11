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
#include "websocket/ws_constants.h"
#include "utils/logger.h"
#include "utils/order_payload_log.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "registry/symbol_limits_registry.h"
#include "core/config/params.h"
#include <nlohmann/json.hpp>
#include <array>
#include <chrono>
#include <cctype>
#include <thread>
#include <utility>

using json = nlohmann::json;
using namespace simdjson;

namespace adapter {
namespace {
constexpr size_t kMaxWsMessageBytes = ws::DEFAULT_MAX_MESSAGE_BYTES;
constexpr size_t kMaxHttpBodyLogBytes = 160;
constexpr size_t kSignedQueryPad = 128;
constexpr char kHexMap[] = "0123456789ABCDEF";

enum class WsEventKind : uint8_t {
    kUnknown = 0,
    kTrade,
    kAggTrade,
    kDepthUpdate,
    kBookTicker,
    kUserAccount,
    kUserExec
};

inline bool is_unreserved_or_sep(unsigned char c) noexcept {
    if ((c >= 'A' && c <= 'Z') ||
        (c >= 'a' && c <= 'z') ||
        (c >= '0' && c <= '9')) {
        return true;
    }
    return c == '-' || c == '_' || c == '.' || c == '~' || c == '&' || c == '=';
}

size_t percent_encode_into(std::string_view in, char* out, size_t out_cap) {
    size_t out_len = 0;
    for (unsigned char c : in) {
        if (is_unreserved_or_sep(c)) {
            if (out_len + 1 > out_cap) return 0;
            out[out_len++] = static_cast<char>(c);
        } else {
            if (out_len + 3 > out_cap) return 0;
            out[out_len++] = '%';
            out[out_len++] = kHexMap[(c >> 4) & 0xF];
            out[out_len++] = kHexMap[c & 0xF];
        }
    }
    return out_len;
}

WsEventKind classify_event(std::string_view sv) noexcept {
    switch (sv.size()) {
        case 5:
            if (sv == "trade") return WsEventKind::kTrade;
            break;
        case 7:
            if (sv == "aggTrade") return WsEventKind::kAggTrade;
            break;
        case 10:
            if (sv == "bookTicker") return WsEventKind::kBookTicker;
            break;
        case 11:
            if (sv == "depthUpdate") return WsEventKind::kDepthUpdate;
            break;
        case 22:
            if (sv == "executionReport") return WsEventKind::kUserExec;
            break;
        case 24:
            if (sv == "outboundAccountPosition") return WsEventKind::kUserAccount;
            break;
        default:
            break;
    }
    return WsEventKind::kUnknown;
}

bool stream_symbol_upper(std::string_view stream, char* out, size_t out_cap, std::string_view& out_sv) {
    size_t end = stream.find('@');
    if (end == std::string_view::npos) end = stream.size();
    if (end == 0 || end + 1 > out_cap) return false;
    for (size_t i = 0; i < end; ++i) {
        unsigned char c = static_cast<unsigned char>(stream[i]);
        out[i] = static_cast<char>(std::toupper(c));
    }
    out[end] = '\0';
    out_sv = std::string_view(out, end);
    return true;
}

std::string http_body_prefix(const std::string& body) {
    if (body.empty()) return {};
    size_t len = body.size();
    if (len > kMaxHttpBodyLogBytes) len = kMaxHttpBodyLogBytes;
    std::string prefix = body.substr(0, len);
    for (char& c : prefix) {
        if (c == '\n' || c == '\r' || c == '\t') c = ' ';
    }
    return prefix;
}

void log_http_failure(const char* event, int curl_ret, const HttpResponse& resp) {
    if (curl_ret != 0) {
        log_warn("binance", event, "curl_ret=%d", curl_ret);
        return;
    }
    if (resp.status != params::http::STATUS_OK) {
        std::string prefix = http_body_prefix(resp.body);
        if (!prefix.empty()) {
            log_warn("binance", event, "status=%ld body_prefix=%s", resp.status, prefix.c_str());
        } else {
            log_warn("binance", event, "status=%ld", resp.status);
        }
    }
}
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

bool BinanceAdapter::sj_try_get_double(ondemand::value& v, double& out) {
    auto d = v.get_double();
    if (!d.error()) {
        out = d.value_unsafe();
        return true;
    }
    auto sv = v.get_string();
    if (!sv.error()) {
        return fast_parse::parse_double(sv.value_unsafe(), out);
    }
    return false;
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

bool BinanceAdapter::sj_try_get_uint64(ondemand::value& v, uint64_t& out) {
    auto u = v.get_uint64();
    if (!u.error()) {
        out = u.value_unsafe();
        return true;
    }
    auto sv = v.get_string();
    if (!sv.error()) {
        return fast_parse::parse_uint64(sv.value_unsafe(), out);
    }
    return false;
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

bool BinanceAdapter::sj_try_get_int64(ondemand::value& v, int64_t& out) {
    auto i = v.get_int64();
    if (!i.error()) {
        out = i.value_unsafe();
        return true;
    }
    auto sv = v.get_string();
    if (!sv.error()) {
        return fast_parse::parse_int64(sv.value_unsafe(), out);
    }
    return false;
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
    client.set_sub_delay_ms(params::network::BINANCE_SUB_DELAY_MS);
    client.set_max_message_bytes(kMaxWsMessageBytes);

    if (!ws_api_ && !state_.api_key.empty() && !state_.api_secret.empty() && state_.ioc) {
        ws_api_ = std::make_unique<BinanceWsApi>(
            *state_.ioc,
            state_.api_key,
            state_.api_secret,
            state_.ed25519_private_key
        );
        ws_api_->set_venue_id(state_.venue_id);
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
    std::string encoded;
    encoded.resize(query.size() * 3);
    size_t enc_len = percent_encode_into(query, encoded.data(), encoded.size());
    if (enc_len == 0) return {};
    encoded.resize(enc_len);
    return sign_query_encoded(encoded);
}

std::string BinanceAdapter::sign_query_encoded(std::string_view encoded) {
    // Use Ed25519 if available (fastest)
    if (ed25519_signer_ && ed25519_signer_->is_valid()) {
        return ed25519_signer_->sign(std::string(encoded));
    }
    // Use ultra-fast HMAC with IPAD/OPAD pre-computation (~70ns)
    if (hmac_signer_.is_valid()) {
        return std::string(hmac_signer_.sign_hex(encoded));
    }
    // Fallback to thread-local ultra-fast path
    return std::string(auth::hmac_sha256_hex_ultra(state_.api_secret, encoded));
}

// Zero-allocation signing for prebuilt orders (hot path)
// Returns string_view to thread-local buffer - ZERO ALLOCATION
std::string_view BinanceAdapter::sign_query_view(std::string_view query) {
    thread_local std::array<char, params::buffers::QUERY_BUFFER_SIZE * 3 + kSignedQueryPad> buf{};
    size_t enc_len = percent_encode_into(query, buf.data(), buf.size());
    if (enc_len == 0) return {};
    return sign_query_view_encoded(std::string_view(buf.data(), enc_len));
}

std::string_view BinanceAdapter::sign_query_view_encoded(std::string_view encoded) {
    // Use ultra-fast HMAC with IPAD/OPAD pre-computation (~70ns)
    if (hmac_signer_.is_valid()) {
        return hmac_signer_.sign_hex(encoded);
    }
    // Fallback to thread-local ultra-fast path
    return auth::hmac_sha256_hex_ultra(state_.api_secret, encoded);
}

std::string BinanceAdapter::build_signed_query(std::string_view raw_query) {
    std::string encoded;
    encoded.resize(raw_query.size() * 3);
    size_t enc_len = percent_encode_into(raw_query, encoded.data(), encoded.size());
    if (enc_len == 0) return {};
    encoded.resize(enc_len);
    std::string sig = sign_query_encoded(encoded);
    encoded += "&signature=";
    encoded += sig;
    return encoded;
}

std::string_view BinanceAdapter::build_signed_query_view(std::string_view raw_query) {
    thread_local std::array<char, params::buffers::QUERY_BUFFER_SIZE * 3 + kSignedQueryPad> buf{};
    size_t enc_len = percent_encode_into(raw_query, buf.data(), buf.size());
    if (enc_len == 0) return {};
    std::string_view encoded(buf.data(), enc_len);
    std::string_view sig = sign_query_view_encoded(encoded);

    static constexpr char kSigPrefix[] = "&signature=";
    size_t total_len = enc_len + (sizeof(kSigPrefix) - 1) + sig.size();
    if (total_len > buf.size()) return {};

    std::memcpy(buf.data() + enc_len, kSigPrefix, sizeof(kSigPrefix) - 1);
    std::memcpy(buf.data() + enc_len + (sizeof(kSigPrefix) - 1), sig.data(), sig.size());
    return std::string_view(buf.data(), total_len);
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
    streams.reserve(symbols.size() * params::buffers::STREAMS_PER_SYMBOL_MAX);

    int requested_depth = state_.depth_levels > 0 ? state_.depth_levels
                                                  : params::venues::binance::WS_DEPTH_LEVELS;
    int ws_depth_levels = (requested_depth == 5 || requested_depth == 10 || requested_depth == 20)
                              ? requested_depth
                              : 0;  // 0 = use diff depth stream
    if (ws_depth_levels > 0 && symbols.size() > 1) {
        log_warn("binance", "depth_levels", "partial depth unsupported for multi-symbol; using diff depth");
        ws_depth_levels = 0;
    }
    if (ws_depth_levels > 0 && symbols.size() == 1) {
        single_partial_depth_symbol_ = symbol_to_venue(symbols.front());
    } else {
        single_partial_depth_symbol_.clear();
    }

    for (const auto& sym : symbols) {
        std::string bn_sym = symbol_to_venue(sym);
        for (char& c : bn_sym) c = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));

        if (channels & CHANNEL_QUOTES) {
            streams.push_back(bn_sym + "@bookTicker");
        }
        if (channels & CHANNEL_TRADES) {
            streams.push_back(bn_sym + "@aggTrade");
        }
        if (channels & CHANNEL_DEPTH) {
            // Prefer partial-depth snapshot stream when depth_levels is supported (5/10/20).
            if (ws_depth_levels > 0) {
                streams.push_back(bn_sym + "@depth" + std::to_string(ws_depth_levels) + "@" +
                                  std::to_string(params::venues::binance::DEPTH_UPDATE_MS) + "ms");
            } else {
                // Diff depth stream (requires REST snapshot + sequence tracking).
                streams.push_back(bn_sym + "@depth@" + std::to_string(params::venues::binance::DEPTH_UPDATE_MS) + "ms");
            }
        }
    }

    log_info("binance", "subscribe", "subscribing to %zu streams via JSON", streams.size());

    // Batch into chunks of streams per SUBSCRIBE message
    // Binance docs allow up to 200+ per message, but "Stream truncated" errors reported at high counts
    // See: https://dev.binance.vision/t/stream-being-closed-with-stream-truncated-websocket-error/12187
    // Conservative batch size defined in params.h
    const size_t BATCH_SIZE = params::buffers::BINANCE_BATCH_SIZE;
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
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_http_failure("exchangeInfo_failed", ret, resp);
        return;
    }
    decay_backoff();

    // Parse with a dedicated simdjson DOM parser (exchangeInfo can be large).
    padded_string padded(resp.body);
    dom::parser parser;
    dom::element doc;
    if (auto err = parser.parse(padded).get(doc); err) {
        log_event("binance", "exchangeInfo_parse_error", "JSON parse failed: %s",
                  simdjson::error_message(err));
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
    std::string signed_query = build_signed_query(query_buf);

    std::string url = state_.rest_url + "/api/v3/account?" + signed_query;
    std::vector<std::string> headers = {api_header_};

    HttpResponse resp;
    int ret = http_get(url.c_str(), headers, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_http_failure("fees_failed", ret, resp);
        return;
    }
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_warn("binance", "fees_parse_error", "JSON parse failed");
        return;
    }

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
        log_http_failure("time_sync_failed", ret, resp);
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
    std::string_view stream_sv;
    {
        auto stream_check = doc["stream"];
        is_combined = !stream_check.error();
    }

    if (is_combined) {
        // Re-parse for combined stream format
        doc_result = parser.iterate(buf_ptr, msg.size(), buf_cap);
        if (doc_result.error()) return;
        doc = std::move(doc_result).value_unsafe();
        auto stream_val = doc["stream"].get_string();
        if (!stream_val.error()) stream_sv = stream_val.value_unsafe();
        auto data_result = doc["data"].get_object();
        if (data_result.error()) return;
        data_obj = data_result.value_unsafe();
    }

    // For raw format, check event type by looking at the first character of message
    // bookTicker: {"u":..., "s":..., "b":..., ...} - starts with "u"
    // events: {"e":"type", ...} - starts with "e"
    // subscription response: {"result":..., "id":...} - starts with "r"
    WsEventKind event_kind = WsEventKind::kUnknown;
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
            if (!e_field.error()) {
                event_kind = classify_event(e_field.value_unsafe());
            }
        }
    } else {
        auto e_field = data_obj["e"].get_string();
        if (!e_field.error()) {
            event_kind = classify_event(e_field.value_unsafe());
        }
    }

    // Partial depth streams may omit "e"; treat presence of lastUpdateId as depth update.
    if (event_kind == WsEventKind::kUnknown && !is_bookTicker_raw) {
        auto last_id_probe = data_obj["lastUpdateId"];
        if (!last_id_probe.error()) {
            event_kind = WsEventKind::kDepthUpdate;
        }
    }

    // === Trade ===
    if (event_kind == WsEventKind::kTrade || event_kind == WsEventKind::kAggTrade) [[likely]] {
        if (state_.cb_trade) [[likely]] {
            venue_trade_t trade{};

            auto sym_val = data_obj["s"].get_string();
            if (sym_val.error()) return;
            std::string_view sym_sv = sym_val.value_unsafe();

            const auto* entry = state_.sym_cache.lookup(sym_sv);
            init_trade(trade, sym_sv, entry);

            auto p_val = data_obj["p"];
            auto q_val = data_obj["q"];
            if (!sj_try_get_double(p_val.value_unsafe(), trade.price)) return;
            if (!sj_try_get_double(q_val.value_unsafe(), trade.size)) return;

            auto m_val = data_obj["m"].get_bool();
            trade.is_buy = !m_val.error() ? (m_val.value_unsafe() ? 0 : 1) : -1;

            auto t_val = data_obj["t"];
            if (!t_val.error())
                snprintf(trade.trade_id, sizeof(trade.trade_id), "%lld",
                         (long long)sj_get_int64(t_val.value_unsafe()));

            auto T_val = data_obj["T"];
            if (!T_val.error()) {
                uint64_t ts_exch = 0;
                if (sj_try_get_uint64(T_val.value_unsafe(), ts_exch)) {
                    trade.ts_exchange = ts_exch * NS_PER_MS;
                }
            }
            trade.ts_local = tsc_cycles();
            state_.cb_trade(&trade, state_.cb_trade_user);
        }
        return;
    }

    // === Depth Update ===
    if (event_kind == WsEventKind::kDepthUpdate) [[likely]] {
        std::string_view sym_sv;
        char sym_buf[params::buffers::SYMBOL_MAX_LENGTH + 1];
        auto sym_val = data_obj["s"].get_string();
        if (!sym_val.error()) {
            sym_sv = sym_val.value_unsafe();
        } else if (is_combined && !stream_sv.empty()) {
            if (!stream_symbol_upper(stream_sv, sym_buf, sizeof(sym_buf), sym_sv)) return;
        } else if (!single_partial_depth_symbol_.empty()) {
            sym_sv = single_partial_depth_symbol_;
        } else {
            return;
        }

        const auto* entry = state_.sym_cache.lookup(sym_sv);

        auto U_val = data_obj["U"];
        auto u_val = data_obj["u"];
        auto last_id_val = data_obj["lastUpdateId"];
        bool is_diff = !U_val.error() && !u_val.error();
        bool is_partial_snapshot = !is_diff && !last_id_val.error();
        if (!is_diff && !is_partial_snapshot) return;

        std::string sym(sym_sv);
        uint64_t first_id = 0;
        uint64_t final_id = 0;
        uint64_t last_id = 0;
        if (is_diff) {
            if (!sj_try_get_uint64(U_val.value_unsafe(), first_id)) return;
            if (!sj_try_get_uint64(u_val.value_unsafe(), final_id)) return;
        } else {
            if (!sj_try_get_uint64(last_id_val.value_unsafe(), last_id)) return;
        }

        venue_quote_t quote{};
        bool emit_quote = false;
        size_t n_bids = 0, n_asks = 0;
        bool need_snapshot = false;

        // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
        hft::HftOrderBook* book_ptr = nullptr;
        if (entry) [[likely]] {
            book_ptr = state_.get_book_fast(entry->instrument_id);
        }
        if (!book_ptr) [[unlikely]] {
            // Fallback to cold path (backward compat for unknown symbols)
            std::lock_guard<std::mutex> lock(state_.books_mtx);
            book_ptr = &state_.get_or_create_book(sym);
        }
        auto& book = *book_ptr;

        {
            // Read current state (lock-free read from front buffer)
            const auto& front = book.front();
            if (is_partial_snapshot) {
                auto& back = book.begin_write();
                back.clear();

                auto parse_level = [](auto&& lvl) {
                    auto arr = lvl.get_array().value_unsafe();
                    auto it = arr.begin();
                    auto px_elem = (*it).value_unsafe(); ++it;
                    auto qty_elem = (*it).value_unsafe();
                    double px = 0.0;
                    double qty = 0.0;
                    if (!sj_try_get_double(px_elem, px)) return std::pair<double, double>{0.0, 0.0};
                    if (!sj_try_get_double(qty_elem, qty)) return std::pair<double, double>{0.0, 0.0};
                    return std::pair<double, double>{px, qty};
                };

                auto bids_arr = data_obj["b"].get_array();
                if (bids_arr.error()) {
                    bids_arr = data_obj["bids"].get_array();
                }
                auto asks_arr = data_obj["a"].get_array();
                if (asks_arr.error()) {
                    asks_arr = data_obj["asks"].get_array();
                }
                if (!bids_arr.error() && !asks_arr.error()) {
                    back.load_sorted_snapshot(bids_arr.value_unsafe(), asks_arr.value_unsafe(), parse_level);
                    n_bids = static_cast<size_t>(back.bid_count);
                    n_asks = static_cast<size_t>(back.ask_count);
                }
                back.update_id = last_id;
                back.ready = back.bid_count > 0 && back.ask_count > 0;
                book.end_write();

                const auto& updated = book.front();
                if (state_.cb_quote && updated.ready && !updated.bids_empty() && !updated.asks_empty()) {
                    init_quote(quote, sym, entry);
                    quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                    quote.bid = updated.best_bid();
                    quote.bid_size = updated.best_bid_size();
                    quote.ask = updated.best_ask();
                    quote.ask_size = updated.best_ask_size();
                    auto e_val = data_obj["E"];
                    if (!e_val.error()) {
                        uint64_t ts_exch = 0;
                        if (sj_try_get_uint64(e_val.value_unsafe(), ts_exch)) {
                            quote.ts_exchange = ts_exch * NS_PER_MS;
                        }
                    }
                    quote.ts_local = tsc_cycles();
                    emit_quote = true;
                }
            } else if (!front.ready) {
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
                        double px = 0.0;
                        double qty = 0.0;
                        if (!sj_try_get_double(px_elem, px)) continue;
                        if (!sj_try_get_double(qty_elem, qty)) continue;
                        back.set_bid(px, qty);  // SoA: handles qty=0 as erase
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
                        double px = 0.0;
                        double qty = 0.0;
                        if (!sj_try_get_double(px_elem, px)) continue;
                        if (!sj_try_get_double(qty_elem, qty)) continue;
                        back.set_ask(px, qty);  // SoA: handles qty=0 as erase
                        n_asks++;
                    }
                }
                back.update_id = final_id;
                book.end_write();

                // Read updated book for quote emission
                const auto& updated = book.front();
                if (state_.cb_quote && updated.ready && !updated.bids_empty() && !updated.asks_empty()) {
                    init_quote(quote, sym, entry);
                    quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                    // SoA: use FullBook accessors directly
                    quote.bid = updated.best_bid();
                    quote.bid_size = updated.best_bid_size();
                    quote.ask = updated.best_ask();
                    quote.ask_size = updated.best_ask_size();
                    auto e_val = data_obj["E"];
                    if (!e_val.error()) {
                        uint64_t ts_exch = 0;
                        if (sj_try_get_uint64(e_val.value_unsafe(), ts_exch)) {
                            quote.ts_exchange = ts_exch * NS_PER_MS;
                        }
                    }
                    quote.ts_local = tsc_cycles();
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
            depth.is_snapshot = is_partial_snapshot ? 1 : 0;
            depth.update_id = is_partial_snapshot ? last_id : final_id;
            depth.ts_local = tsc_cycles();
            depth.n_bids = n_bids;
            depth.n_asks = n_asks;
            state_.cb_depth(&depth, state_.cb_depth_user);
        }
        if (emit_quote) state_.cb_quote(&quote, state_.cb_quote_user);
        return;
    }

    // === Book Ticker ===
    // For raw bookTicker format (detected by "u" as first key), need fresh parse
    bool is_quote = (event_kind == WsEventKind::kBookTicker) || is_bookTicker_raw;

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

        if (!sj_try_get_double(bid_val.value_unsafe(), quote.bid)) return;
        if (!sj_try_get_double(bid_sz_val.value_unsafe(), quote.bid_size)) return;
        if (!sj_try_get_double(ask_val.value_unsafe(), quote.ask)) return;
        if (!sj_try_get_double(ask_sz_val.value_unsafe(), quote.ask_size)) return;
        auto e_val = data_obj["E"];
        if (!e_val.error()) {
            uint64_t ts_exch = 0;
            if (sj_try_get_uint64(e_val.value_unsafe(), ts_exch)) {
                quote.ts_exchange = ts_exch * NS_PER_MS;
            }
        }
        quote.ts_local = tsc_cycles();
        state_.cb_quote(&quote, state_.cb_quote_user);
        return;
    }

    // === User Stream (simdjson DOM) ===
    if (event_kind == WsEventKind::kUserAccount || event_kind == WsEventKind::kUserExec) {
        auto& parser = fast_json::get_dom_parser();
        dom::element doc;
        if (parser.parse(buf_ptr, msg.size(), false).get(doc)) return;

        // Handle "data" wrapper if present
        dom::element data;
        if (doc["data"].get(data)) {
            data = doc;  // No wrapper, use doc directly
        }
        const char* user_event = (event_kind == WsEventKind::kUserExec)
                                     ? "executionReport"
                                     : "outboundAccountPosition";
        handle_user_stream(user_event, data);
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

    if (ws_api_) {
        ws_api_enabled_.store(false);
        ws_api_->disconnect();
        log_event("binance", "ws_api_stats", "sent=%llu fallback=%llu",
                  (unsigned long long)ws_orders_sent_.load(),
                  (unsigned long long)state_.conn_stats.ws_orders_fallback.load());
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
