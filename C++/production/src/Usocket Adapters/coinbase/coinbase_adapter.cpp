// coinbase_adapter.cpp - Coinbase adapter implementation
// Split files: coinbase_exchange_info.cpp, coinbase_adapter_trading.cpp
// CDP Advanced Trade API only

#include "coinbase_adapter.h"
#include "base_adapter_impl.h"
#include "http/us_http_client.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "parsing/json_helpers.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "coinbase_http_utils.h"
#include "coinbase_metrics.h"
#include "order_event_bus.h"
#include "adapters/common/adapter_utils.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/units.h"
#include "core/config/params.h"
#include "./coinbase_ws_input.h"
#include "./coinbase_ws_output.h"
#include <nlohmann/json.hpp>
#include <openssl/err.h>
#include <algorithm>
#include <charconv>
#include <chrono>
#include <cstring>
#include <cstdlib>
#include <unordered_set>

using json = nlohmann::json;

namespace adapter {

// =============================================================================
// C Interface Trampolines
// =============================================================================
DEFINE_ADAPTER_TRAMPOLINES(CoinbaseAdapter, coinbase)

// Thread-local DOM parser: Use fast_json::get_dom_parser() from fast_parser.h

// =============================================================================
// Helper Functions
// =============================================================================

static void log_orders_http_failure(const char* op, int ret, const HttpResponse& resp) {
    std::string preview = resp.body.substr(0, params::buffers::HTTP_BODY_PREVIEW_CHARS);
    log_warn("coinbase", "orders_http_error", "op=%s ret=%d status=%ld body=%s",
              op, ret, resp.status, preview.c_str());
}

static bool url_matches_prefix(const std::string& url, const char* expected_prefix) {
    return !url.empty() && url.rfind(expected_prefix, 0) == 0;
}

static bool parse_json_double_field(const json& obj, const char* key, double* out) {
    if (!obj.contains(key)) return false;
    const auto& val = obj.at(key);
    if (val.is_string()) {
        const auto& s = val.get_ref<const std::string&>();
        return fast_parse::parse_double(s, *out);
    }
    if (val.is_number_float() || val.is_number_integer()) {
        *out = val.get<double>();
        return true;
    }
    return false;
}

static constexpr int64_t kSeqUnset = -1;

void CoinbaseAdapter::reset_md_sequence_state() {
    if (!md_seq_last_l2_.empty()) {
        std::fill(md_seq_last_l2_.begin(), md_seq_last_l2_.end(), kSeqUnset);
    }
    if (!md_seq_last_ticker_.empty()) {
        std::fill(md_seq_last_ticker_.begin(), md_seq_last_ticker_.end(), kSeqUnset);
    }
    if (!md_seq_last_trades_.empty()) {
        std::fill(md_seq_last_trades_.begin(), md_seq_last_trades_.end(), kSeqUnset);
    }
    if (!md_seq_gap_.empty()) {
        std::fill(md_seq_gap_.begin(), md_seq_gap_.end(), 0);
    }
    if (!md_seq_gap_log_ns_l2_.empty()) {
        std::fill(md_seq_gap_log_ns_l2_.begin(), md_seq_gap_log_ns_l2_.end(), 0);
    }
    if (!md_seq_gap_log_ns_ticker_.empty()) {
        std::fill(md_seq_gap_log_ns_ticker_.begin(), md_seq_gap_log_ns_ticker_.end(), 0);
    }
    if (!md_seq_gap_log_ns_trades_.empty()) {
        std::fill(md_seq_gap_log_ns_trades_.begin(), md_seq_gap_log_ns_trades_.end(), 0);
    }
}

bool CoinbaseAdapter::md_gap_active(int32_t instrument_id) const noexcept {
    if (instrument_id < 0 || md_seq_gap_.empty()) return false;
    const size_t idx = static_cast<size_t>(instrument_id);
    if (idx >= md_seq_gap_.size()) return false;
    return md_seq_gap_[idx] != 0;
}

void CoinbaseAdapter::clear_md_gap(int32_t instrument_id) noexcept {
    if (instrument_id < 0 || md_seq_gap_.empty()) return;
    const size_t idx = static_cast<size_t>(instrument_id);
    if (idx >= md_seq_gap_.size()) return;
    md_seq_gap_[idx] = 0;
}

bool CoinbaseAdapter::user_ws_active() const noexcept {
    if (single_ws_) {
        return state_.ws_connected.load(std::memory_order_relaxed);
    }
    return user_ws_connected_.load(std::memory_order_relaxed);
}

bool CoinbaseAdapter::check_md_sequence(int32_t instrument_id, int64_t seq,
                                        std::string_view product_id,
                                        std::string_view channel,
                                        bool is_snapshot,
                                        bool gap_affects_book) {
    if (instrument_id < 0) return true;
    const size_t idx = static_cast<size_t>(instrument_id);
    if (idx >= md_seq_gap_.size()) return true;

    std::vector<int64_t>* seq_vec = nullptr;
    if (channel == coinbase::kChannelTicker) {
        seq_vec = &md_seq_last_ticker_;
    } else if (channel == coinbase::kChannelMarketTrades) {
        seq_vec = &md_seq_last_trades_;
    } else if (channel == coinbase::kChannelLevel2 || channel == coinbase::kChannelL2Data) {
        seq_vec = &md_seq_last_l2_;
    }
    if (!seq_vec || idx >= seq_vec->size()) return true;

    int64_t& last = (*seq_vec)[idx];
    if (is_snapshot) {
        last = (seq >= 0) ? seq : kSeqUnset;
        md_seq_gap_[idx] = 0;
        return true;
    }
    if (seq < 0) return true;
    if (last < 0) {
        last = seq;
        return true;
    }

    if (seq == last) return true;
    if (seq < last) {
        int sub_idx = coinbase_metrics::sub_channel_index(channel);
        if (sub_idx >= 0) {
            coinbase_metrics::seq_out_of_order[sub_idx].fetch_add(1, std::memory_order_relaxed);
        }
        return false;
    }

    const int64_t expected = last + 1;
    if (seq == expected) {
        last = seq;
        return true;
    }

    // Coinbase Advanced Trade WS docs: sequence numbers increase per product.
    // We track per-channel to avoid cross-channel false gaps on mixed feeds.
    // https://docs.cdp.coinbase.com/coinbase-app/advanced-trade-apis/websocket/websocket-overview#sequence-numbers
    last = seq;
    int sub_idx = coinbase_metrics::sub_channel_index(channel);
    if (sub_idx >= 0) {
        coinbase_metrics::seq_gap[sub_idx].fetch_add(1, std::memory_order_relaxed);
    }

    const uint64_t now_ns = mono_ns_fast();
    auto should_log = [&](std::vector<uint64_t>& log_vec) {
        if (log_vec.empty() || idx >= log_vec.size()) return true;
        uint64_t& last_log = log_vec[idx];
        if (now_ns - last_log < params::apps::SEQ_GAP_LOG_INTERVAL_NS) return false;
        last_log = now_ns;
        return true;
    };

    if (gap_affects_book) {
        if (!md_seq_gap_[idx]) {
            md_seq_gap_[idx] = 1;
            if (should_log(md_seq_gap_log_ns_l2_)) {
                log_warn("coinbase", "seq_gap",
                         "channel=%.*s product=%.*s expected=%lld seq=%lld",
                         (int)channel.size(), channel.data(),
                         (int)product_id.size(), product_id.data(),
                         (long long)expected, (long long)seq);
            }
            hft::HftOrderBook* book_ptr = state_.get_book_fast(instrument_id);
            if (!book_ptr && !product_id.empty()) [[unlikely]] {
                std::lock_guard<std::mutex> lock(state_.books_mtx);
                book_ptr = &state_.get_or_create_book(product_id);
            }
            if (book_ptr) {
                book_ptr->clear();
            }
            request_level2_resync(product_id);
        }
    } else {
        std::vector<uint64_t>* log_vec = &md_seq_gap_log_ns_ticker_;
        if (channel == coinbase::kChannelMarketTrades) {
            log_vec = &md_seq_gap_log_ns_trades_;
        }
        if (should_log(*log_vec)) {
            log_warn("coinbase", "seq_gap",
                     "channel=%.*s product=%.*s expected=%lld seq=%lld",
                     (int)channel.size(), channel.data(),
                     (int)product_id.size(), product_id.data(),
                     (long long)expected, (long long)seq);
        }
    }
    return false;
}

void CoinbaseAdapter::request_level2_resync(std::string_view product_id) {
    if (!state_.ws_client || product_id.empty()) return;
    if ((state_.subscribed_channels & CHANNEL_DEPTH) == 0) return;
    if (!state_.ws_connected.load(std::memory_order_relaxed)) return;

    const bool use_ws_auth = (ec_key_ && !state_.api_key.empty());

    auto make_msg = [&](const char* type) {
        json msg;
        msg[coinbase::kFieldType] = type;
        msg[coinbase::kFieldChannel] = coinbase::kChannelLevel2;
        msg[coinbase::kFieldProductIds] = json::array({std::string(product_id)});
        if (use_ws_auth) {
            std::string jwt = create_ws_jwt();
            if (!jwt.empty()) {
                msg[coinbase::kFieldJwt] = jwt;
            }
        }
        return msg.dump();
    };

    state_.ws_client->send(make_msg(coinbase::kTypeUnsubscribe));
    state_.ws_client->send(make_msg(coinbase::kTypeSubscribe));
}

// =============================================================================
// Destructor
// =============================================================================

CoinbaseAdapter::~CoinbaseAdapter() {
    stop_rest_order_worker();
    stop_user_ws();
    if (ec_key_) {
        EVP_PKEY_free(ec_key_);
        ec_key_ = nullptr;
    }
}

// =============================================================================
// Extra State Initialization
// =============================================================================

void CoinbaseAdapter::init_extra_state(const venue_config_t* cfg) {
    auto apply_urls = [&](const char* rest, const char* ws, const char* mode) {
        bool rest_mismatch = !url_matches_prefix(state_.rest_url, rest);
        bool ws_mismatch = !url_matches_prefix(state_.ws_url, ws);
        if (rest_mismatch || ws_mismatch) {
            log_event("coinbase", "url_override", "mode=%s rest=%s ws=%s", mode, rest, ws);
        }
        state_.rest_url = rest;
        state_.ws_url = ws;
    };

    // CDP-only: enforce Advanced Trade endpoints
    apply_urls(coinbase::kRestBaseUrl, coinbase::kWsBaseUrl, "CDP");
    ws_user_url_ = coinbase::kWsUserBaseUrl;
    single_ws_ = (cfg && cfg->single_ws != 0);

    if (!state_.api_key.empty() &&
        state_.api_key.rfind("organizations/", 0) != 0) {
        log_warn("coinbase", "cdp_key_format", "API key is not CDP format (organizations/...)");
    }

    // Parse EC private key for authenticated endpoints
    if (!state_.api_secret.empty()) {
        fprintf(stderr, "⚙️  Coinbase: Parsing EC key (len=%zu)...\n", state_.api_secret.length());
        fflush(stderr);
        ec_key_ = auth::parse_ec_private_key(state_.api_secret);
        if (ec_key_) {
            fprintf(stderr, "✓ Coinbase: EC key parsed successfully\n");
            fflush(stderr);
            log_event("coinbase", "cdp_init", "EC key parsed successfully");
        } else {
            fprintf(stderr, "✗ Coinbase: Failed to parse EC key\n");
            fflush(stderr);
            log_event("coinbase", "cdp_init_error", "Failed to parse EC key");
        }
    } else if (!state_.api_key.empty()) {
        fprintf(stderr, "✗ Coinbase: EC key is empty (api_secret not set)\n");
        fflush(stderr);
        log_event("coinbase", "cdp_init_error", "Missing EC private key");
    }
    const bool have_auth = (ec_key_ && !state_.api_key.empty());
    if (single_ws_) {
        if (have_auth) {
            // Single WS mode: authenticated user endpoint for market+user channels.
            state_.ws_url = ws_user_url_;
            log_warn("coinbase", "ws_endpoint", "mode=single_ws url=%s", state_.ws_url.c_str());
        } else {
            log_warn("coinbase", "ws_endpoint",
                     "mode=single_ws_disabled reason=missing_credentials url=%s",
                     state_.ws_url.c_str());
            single_ws_ = false;
        }
    } else {
        log_warn("coinbase", "ws_endpoint", "mode=split_ws url=%s", state_.ws_url.c_str());
    }
    log_event("coinbase", "mode", "CDP Advanced Trade API");

}

void CoinbaseAdapter::configure_ws_client(WsClientAsync& client) {
    // Coinbase unauth WS messages are limited to 8/sec per IP.
    int sub_delay_ms = params::network::COINBASE_SUB_DELAY_MS;
    if (const char* env = std::getenv("COINBASE_SUB_DELAY_MS")) {
        char* end = nullptr;
        long v = std::strtol(env, &end, 10);
        if (end != env && v >= 0 && v <= 10000) {
            sub_delay_ms = static_cast<int>(v);
        }
    }
    client.set_sub_delay_ms(sub_delay_ms);
    // L2 snapshots can exceed the 2MB default; allow larger frames.
    client.set_max_message_bytes(8 * 1024 * 1024);
}

int CoinbaseAdapter::connect_impl(const char** symbols, size_t n_symbols, int channels) {
    const char* l2_only = std::getenv("COINBASE_L2_ONLY");
    if (l2_only && (l2_only[0] == '1' || l2_only[0] == 't' || l2_only[0] == 'T' ||
                    l2_only[0] == 'y' || l2_only[0] == 'Y')) {
        channels = CHANNEL_DEPTH;
        log_warn("coinbase", "l2_only", "enabled via COINBASE_L2_ONLY=1");
    }
    const bool wants_md = (channels & (CHANNEL_QUOTES | CHANNEL_TRADES | CHANNEL_DEPTH)) != 0;
    if (single_ws_ && wants_md) {
        // Per Coinbase docs, market data uses advanced-trade-ws (public endpoint).
        log_warn("coinbase", "single_ws_disabled", "reason=market_data_requires_public_ws");
        single_ws_ = false;
        state_.ws_url = coinbase::kWsBaseUrl;
    }

    md_seq_last_l2_.assign(n_symbols, kSeqUnset);
    md_seq_last_ticker_.assign(n_symbols, kSeqUnset);
    md_seq_last_trades_.assign(n_symbols, kSeqUnset);
    md_seq_gap_.assign(n_symbols, 0);
    md_seq_gap_log_ns_l2_.assign(n_symbols, 0);
    md_seq_gap_log_ns_ticker_.assign(n_symbols, 0);
    md_seq_gap_log_ns_trades_.assign(n_symbols, 0);

    int rc = BaseAdapter<CoinbaseAdapter>::connect_impl(symbols, n_symbols, channels);
    if (rc != 0) return rc;

    if (ec_key_) {
        start_rest_order_worker();
    }

    if ((channels & CHANNEL_ORDERS) == 0) {
        log_event("coinbase", "user_ws_skip", "CHANNEL_ORDERS not set");
        return rc;
    }
    if (state_.api_key.empty() || !ec_key_) {
        log_event("coinbase", "user_ws_skip", "missing CDP credentials");
        return rc;
    }

    std::vector<std::string> sym_list;
    sym_list.reserve(n_symbols);
    for (size_t i = 0; i < n_symbols; ++i) {
        sym_list.push_back(symbols[i]);
    }
    user_ws_symbols_ = sym_list;

    if (single_ws_) {
        user_ws_running_.store(true, std::memory_order_relaxed);
        start_single_ws_refresh();
        log_event("coinbase", "user_ws_skip", "single_ws enabled");
        return rc;
    }

    start_user_ws(sym_list);
    return rc;
}

void CoinbaseAdapter::on_disconnect() {
    stop_user_ws();
    stop_rest_order_worker();
}

// =============================================================================
// JWT Creation for CDP
// =============================================================================

std::string CoinbaseAdapter::create_jwt(const std::string& method, const std::string& path) {
    if (state_.api_key.empty()) {
        log_warn("coinbase", "jwt_missing_key", "op=rest reason=api_key_empty");
        return "";
    }
    if (!ec_key_) {
        log_warn("coinbase", "jwt_missing_key", "op=rest reason=ec_key_missing");
        return "";
    }
    std::string jwt_path = path;
    const size_t query_pos = jwt_path.find('?');
    if (query_pos != std::string::npos) {
        // Coinbase REST JWT uri uses method + host + path (no query string).
        // Reference: coinbase-advanced-py `format_jwt_uri` and REST client set_headers.
        jwt_path.resize(query_pos);
    }
    std::string jwt = auth::create_cdp_jwt(ec_key_, state_.api_key, state_.rest_url, method, jwt_path);
    if (jwt.empty()) {
        unsigned long err = ERR_get_error();
        if (err) {
            char err_buf[params::buffers::ERROR_BUFFER_SIZE];
            ERR_error_string_n(err, err_buf, sizeof(err_buf));
            log_warn("coinbase", "jwt_create_failed", "op=rest err=%s", err_buf);
        } else {
            log_warn("coinbase", "jwt_create_failed", "op=rest err=unknown");
        }
    }
    return jwt;
}

std::string CoinbaseAdapter::create_ws_jwt() {
    if (state_.api_key.empty()) {
        log_warn("coinbase", "jwt_missing_key", "op=ws reason=api_key_empty");
        return "";
    }
    if (!ec_key_) {
        log_warn("coinbase", "jwt_missing_key", "op=ws reason=ec_key_missing");
        return "";
    }
    // WS JWT: no method/path (no uri claim) per CDP docs.
    std::string jwt = auth::create_cdp_jwt(ec_key_, state_.api_key, state_.rest_url);
    if (jwt.empty()) {
        unsigned long err = ERR_get_error();
        if (err) {
            char err_buf[params::buffers::ERROR_BUFFER_SIZE];
            ERR_error_string_n(err, err_buf, sizeof(err_buf));
            log_warn("coinbase", "jwt_create_failed", "op=ws err=%s", err_buf);
        } else {
            log_warn("coinbase", "jwt_create_failed", "op=ws err=unknown");
        }
    }
    return jwt;
}

void CoinbaseAdapter::on_ws_connected() {
    reset_md_sequence_state();

    if (!state_.ws_client) return;

    std::vector<std::string> symbols;
    {
        std::lock_guard<std::mutex> lock(state_.sub_mtx);
        symbols.reserve(state_.subscribed_symbols.size());
        for (const auto& sym : state_.subscribed_symbols) {
            symbols.push_back(sym);
        }
    }
    if (symbols.empty()) return;

    std::string sub_payload = build_subscribe_payload(symbols, state_.subscribed_channels);
    if (sub_payload.empty()) return;

    size_t start = 0;
    size_t end = sub_payload.find('\n');
    bool first = true;
    while (end != std::string::npos) {
        std::string msg = sub_payload.substr(start, end - start);
        if (!msg.empty()) {
            if (first) {
                state_.ws_client->set_write_payload(msg);
                first = false;
            } else {
                state_.ws_client->add_write_payload(msg);
            }
        }
        start = end + 1;
        end = sub_payload.find('\n', start);
    }
    std::string remaining = sub_payload.substr(start);
    if (!remaining.empty()) {
        if (first) {
            state_.ws_client->set_write_payload(remaining);
        } else {
            state_.ws_client->add_write_payload(remaining);
        }
    }

    if (single_ws_ && (state_.subscribed_channels & CHANNEL_ORDERS) &&
        ec_key_ && !state_.api_key.empty()) {
        user_ws_connected_.store(true, std::memory_order_relaxed);
    }
}

void CoinbaseAdapter::on_ws_disconnect() {
    if (single_ws_) {
        user_ws_connected_.store(false, std::memory_order_relaxed);
    }
}

// =============================================================================
// WebSocket URL & Subscribe Payload
// =============================================================================

std::string CoinbaseAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    std::vector<std::string> product_ids;
    product_ids.reserve(symbols.size());
    for (const auto& sym : symbols) {
        product_ids.push_back(symbol_to_venue(sym));
    }
    const size_t product_count = product_ids.size();
    if (channels & CHANNEL_QUOTES) {
        coinbase_metrics::sub_requested[coinbase_metrics::kSubTicker].fetch_add(
            product_count, std::memory_order_relaxed);
    }
    if (channels & CHANNEL_TRADES) {
        coinbase_metrics::sub_requested[coinbase_metrics::kSubTrades].fetch_add(
            product_count, std::memory_order_relaxed);
    }
    if (channels & CHANNEL_DEPTH) {
        coinbase_metrics::sub_requested[coinbase_metrics::kSubL2].fetch_add(
            product_count, std::memory_order_relaxed);
    }
    if (single_ws_ && (channels & CHANNEL_ORDERS)) {
        coinbase_metrics::sub_requested[coinbase_metrics::kSubOrders].fetch_add(
            product_count, std::memory_order_relaxed);
    }

    constexpr size_t kDefaultBatch = 100;
    size_t kMaxProductsPerMsg = product_ids.empty() ? 1 : product_ids.size();
    if (single_ws_) {
        if (!product_ids.empty()) {
            kMaxProductsPerMsg = std::min(product_ids.size(), kDefaultBatch);
        }
    }
    if (const char* env = std::getenv("COINBASE_SUB_BATCH")) {
        char* end = nullptr;
        long v = std::strtol(env, &end, 10);
        if (end != env && v >= 1 && v <= 500) {
            kMaxProductsPerMsg = static_cast<size_t>(v);
        }
    }
    std::vector<std::vector<std::string>> chunks;
    for (size_t i = 0; i < product_ids.size(); i += kMaxProductsPerMsg) {
        size_t end = i + kMaxProductsPerMsg;
        if (end > product_ids.size()) end = product_ids.size();
        chunks.emplace_back(product_ids.begin() + i, product_ids.begin() + end);
    }

    {
        static std::atomic<bool> logged{false};
        if (!logged.exchange(true, std::memory_order_relaxed)) {
            std::string sample;
            size_t sample_n = std::min(product_ids.size(),
                                       params::apps::SUB_PAYLOAD_SAMPLE_LIMIT);
            for (size_t i = 0; i < sample_n; ++i) {
                if (i > 0) sample += ", ";
                sample += product_ids[i];
            }
            std::string channels_s;
            if (channels & CHANNEL_QUOTES) channels_s += "ticker,";
            if (channels & CHANNEL_TRADES) channels_s += "trades,";
            if (channels & CHANNEL_DEPTH) channels_s += "level2,";
            if (single_ws_ && (channels & CHANNEL_ORDERS)) channels_s += "user,";
            if (!channels_s.empty()) channels_s.pop_back();
            log_warn("coinbase", "sub_payload",
                     "products=%zu chunks=%zu batch=%zu channels=%s sample=[%s]",
                     product_ids.size(), chunks.size(), kMaxProductsPerMsg,
                     channels_s.empty() ? "none" : channels_s.c_str(),
                     sample.c_str());
        }
    }
    if (channels & CHANNEL_DEPTH) {
        static std::atomic<bool> logged_l2{false};
        if (!logged_l2.exchange(true, std::memory_order_relaxed)) {
            size_t sample_n = params::apps::SUB_PAYLOAD_SAMPLE_LIMIT;
            for (size_t i = 0; i < chunks.size(); ++i) {
                const auto& ids = chunks[i];
                std::string sample;
                size_t n = std::min(ids.size(), sample_n);
                for (size_t j = 0; j < n; ++j) {
                    if (j > 0) sample += ", ";
                    sample += ids[j];
                }
                log_warn("coinbase", "l2_subscribe_send",
                         "chunk=%zu/%zu products=%zu sample=[%s]",
                         i + 1, chunks.size(), ids.size(), sample.c_str());
            }
        }
    }

    const bool use_ws_auth = (ec_key_ && !state_.api_key.empty());
    const bool want_user_channel = single_ws_ && (channels & CHANNEL_ORDERS);
    if (want_user_channel && !use_ws_auth) {
        log_warn("coinbase", "user_ws_skip", "single_ws missing CDP credentials");
    }
    auto make_sub = [&](const char* channel, const std::vector<std::string>* ids) {
        json sub;
        sub[coinbase::kFieldType] = coinbase::kTypeSubscribe;
        sub[coinbase::kFieldChannel] = channel;
        if (ids && !ids->empty()) {
            sub[coinbase::kFieldProductIds] = *ids;
        }
        if (use_ws_auth) {
            std::string jwt = create_ws_jwt();
            if (!jwt.empty()) {
                sub[coinbase::kFieldJwt] = jwt;
            } else {
                log_event("coinbase", "public_ws_jwt_failed", "channel=%s", channel);
            }
        }
        return sub.dump();
    };

    std::vector<std::string> messages;
    messages.reserve(1 + chunks.size() * 4);
    // Heartbeats: subscribe once per connection, no product_ids (per CDP docs)
    messages.push_back(make_sub(coinbase::kChannelHeartbeats, nullptr));
    for (const auto& ids : chunks) {
        if (channels & CHANNEL_QUOTES) messages.push_back(make_sub(coinbase::kChannelTicker, &ids));
        if (channels & CHANNEL_TRADES) messages.push_back(make_sub(coinbase::kChannelMarketTrades, &ids));
        if (channels & CHANNEL_DEPTH) messages.push_back(make_sub(coinbase::kChannelLevel2, &ids));
        if (want_user_channel && use_ws_auth) messages.push_back(make_sub(coinbase::kChannelUser, &ids));
    }

    std::string result;
    for (size_t i = 0; i < messages.size(); ++i) {
        if (i > 0) result += '\n';
        result += messages[i];
    }
    return result;
}

std::vector<std::string> CoinbaseAdapter::build_user_subscribe_messages(const std::vector<std::string>& symbols) {
    std::vector<std::string> messages;
    if (!ec_key_ || state_.api_key.empty()) {
        log_event("coinbase", "user_ws_jwt_failed", "missing CDP credentials");
        return messages;
    }

    std::vector<std::string> product_ids;
    product_ids.reserve(symbols.size());
    for (const auto& sym : symbols) {
        product_ids.push_back(symbol_to_venue(sym));
    }
    if (!product_ids.empty()) {
        coinbase_metrics::sub_requested[coinbase_metrics::kSubOrders].fetch_add(
            product_ids.size(), std::memory_order_relaxed);
    }

    json hb;
    hb[coinbase::kFieldType] = coinbase::kTypeSubscribe;
    hb[coinbase::kFieldChannel] = coinbase::kChannelHeartbeats;
    std::string hb_jwt = create_ws_jwt();
    if (hb_jwt.empty()) {
        log_event("coinbase", "user_ws_jwt_failed", "heartbeats JWT empty");
        return messages;
    }
    hb[coinbase::kFieldJwt] = hb_jwt;

    json user;
    user[coinbase::kFieldType] = coinbase::kTypeSubscribe;
    user[coinbase::kFieldChannel] = coinbase::kChannelUser;
    if (!product_ids.empty()) {
        user[coinbase::kFieldProductIds] = product_ids;
    }
    std::string user_jwt = create_ws_jwt();
    if (user_jwt.empty()) {
        log_event("coinbase", "user_ws_jwt_failed", "user JWT empty");
        return messages;
    }
    user[coinbase::kFieldJwt] = user_jwt;

    messages.reserve(2);
    messages.push_back(hb.dump());
    messages.push_back(user.dump());
    return messages;
}

std::string CoinbaseAdapter::build_user_subscribe_payload(const std::vector<std::string>& symbols) {
    auto messages = build_user_subscribe_messages(symbols);
    if (messages.empty()) return "";
    std::string result;
    for (size_t i = 0; i < messages.size(); ++i) {
        if (i > 0) result.push_back('\n');
        result += messages[i];
    }
    return result;
}

void CoinbaseAdapter::start_single_ws_refresh() {
    if (!state_.ioc) {
        log_event("coinbase", "user_ws_skip", "single_ws no io_context");
        return;
    }
    if (user_ws_refresh_thread_.joinable()) return;
    user_ws_refresh_stop_.store(false, std::memory_order_relaxed);
    user_ws_refresh_thread_ = std::thread([this]() {
        std::unique_lock<std::mutex> lock(user_ws_refresh_mtx_);
        while (!user_ws_refresh_stop_.load(std::memory_order_relaxed)) {
            if (user_ws_refresh_cv_.wait_for(
                    lock,
                    std::chrono::seconds(user_ws_refresh_sec_),
                    [this]() {
                        return user_ws_refresh_stop_.load(std::memory_order_relaxed);
                    })) {
                break;
            }
            lock.unlock();
            if (single_ws_ && state_.ws_client &&
                state_.ws_connected.load(std::memory_order_relaxed)) {
                auto payloads = build_user_subscribe_messages(user_ws_symbols_);
                for (auto& msg : payloads) {
                    if (!msg.empty()) {
                        state_.ws_client->send(std::move(msg));
                    }
                }
                log_event("coinbase", "user_ws_refresh", "resubscribed single_ws");
            }
            lock.lock();
        }
    });
}

void CoinbaseAdapter::start_user_ws(const std::vector<std::string>& symbols) {
    CoinbaseWsOut::start(*this, symbols);
}

void CoinbaseAdapter::stop_user_ws() {
    CoinbaseWsOut::stop(*this);
}

// =============================================================================
// Pending order ring helpers
// =============================================================================

CoinbaseAdapter::RequestId CoinbaseAdapter::next_request_id() {
    uint64_t seq = pending_request_id_.fetch_add(1, std::memory_order_relaxed);
    if (seq == 0 || seq == kVenueIndexTombstone) {
        seq = pending_request_id_.fetch_add(1, std::memory_order_relaxed);
    }
    RequestId out{};
    out.seq = seq;
    auto res = std::to_chars(out.buf, out.buf + sizeof(out.buf) - 1, seq);
    out.len = static_cast<size_t>(res.ptr - out.buf);
    out.buf[out.len] = '\0';
    return out;
}

bool CoinbaseAdapter::add_pending(uint64_t seq, PendingAsyncOrder&& order) {
    if (seq == 0) return false;
    PendingSlot& slot = pending_ring_[seq & kPendingRingMask];
    if (slot.seq != 0) return false;
    slot.order = std::move(order);
    slot.seq = seq;
    return true;
}

CoinbaseAdapter::PendingSlot* CoinbaseAdapter::find_pending_slot(uint64_t seq) {
    if (seq == 0) return nullptr;
    PendingSlot& slot = pending_ring_[seq & kPendingRingMask];
    if (slot.seq != seq) return nullptr;
    return &slot;
}

bool CoinbaseAdapter::remove_pending(uint64_t seq, PendingAsyncOrder& out) {
    PendingSlot* slot = find_pending_slot(seq);
    if (!slot) return false;
    if (slot->order.venue_order_id[0] != '\0') {
        venue_index_erase(slot->order.venue_order_id);
    }
    out = std::move(slot->order);
    slot->seq = 0;
    slot->order.callback = nullptr;
    slot->order.order = nullptr;
    slot->order.user = nullptr;
    slot->order.client_order_id[0] = '\0';
    slot->order.venue_order_id[0] = '\0';
    slot->order.symbol[0] = '\0';
    slot->order.side[0] = '\0';
    slot->order.ref_price = 0.0;
    slot->order.qty = 0.0;
    slot->order.deadline_ns = 0;
    return true;
}

bool CoinbaseAdapter::venue_index_insert(std::string_view key, uint64_t seq) {
    if (key.empty()) return false;
    if (key.size() >= sizeof(VenueIndexEntry::key)) return false;
    uint64_t hash = fnv1a_hash(key.data(), key.size());
    size_t start = static_cast<size_t>(hash) & kVenueIndexMask;
    size_t first_tombstone = kVenueIndexSize;
    for (size_t i = 0; i < kVenueIndexSize; ++i) {
        size_t idx = (start + i) & kVenueIndexMask;
        VenueIndexEntry& entry = venue_index_[idx];
        if (entry.seq == 0) {
            size_t target = (first_tombstone != kVenueIndexSize) ? first_tombstone : idx;
            VenueIndexEntry& dst = venue_index_[target];
            dst.seq = seq;
            dst.hash = hash;
            dst.key_len = static_cast<uint16_t>(key.size());
            std::memcpy(dst.key, key.data(), key.size());
            dst.key[key.size()] = '\0';
            return true;
        }
        if (entry.seq == kVenueIndexTombstone) {
            if (first_tombstone == kVenueIndexSize) first_tombstone = idx;
            continue;
        }
        if (entry.hash == hash && entry.key_len == key.size() &&
            std::memcmp(entry.key, key.data(), key.size()) == 0) {
            entry.seq = seq;
            return true;
        }
    }
    return false;
}

bool CoinbaseAdapter::venue_index_find(std::string_view key, uint64_t& seq_out) const {
    if (key.empty()) return false;
    if (key.size() >= sizeof(VenueIndexEntry::key)) return false;
    uint64_t hash = fnv1a_hash(key.data(), key.size());
    size_t start = static_cast<size_t>(hash) & kVenueIndexMask;
    for (size_t i = 0; i < kVenueIndexSize; ++i) {
        size_t idx = (start + i) & kVenueIndexMask;
        const VenueIndexEntry& entry = venue_index_[idx];
        if (entry.seq == 0) return false;
        if (entry.seq == kVenueIndexTombstone) continue;
        if (entry.hash == hash && entry.key_len == key.size() &&
            std::memcmp(entry.key, key.data(), key.size()) == 0) {
            seq_out = entry.seq;
            return true;
        }
    }
    return false;
}

void CoinbaseAdapter::venue_index_erase(std::string_view key) {
    if (key.empty()) return;
    if (key.size() >= sizeof(VenueIndexEntry::key)) return;
    uint64_t hash = fnv1a_hash(key.data(), key.size());
    size_t start = static_cast<size_t>(hash) & kVenueIndexMask;
    for (size_t i = 0; i < kVenueIndexSize; ++i) {
        size_t idx = (start + i) & kVenueIndexMask;
        VenueIndexEntry& entry = venue_index_[idx];
        if (entry.seq == 0) return;
        if (entry.seq == kVenueIndexTombstone) continue;
        if (entry.hash == hash && entry.key_len == key.size() &&
            std::memcmp(entry.key, key.data(), key.size()) == 0) {
            entry.seq = kVenueIndexTombstone;
            entry.hash = 0;
            entry.key_len = 0;
            entry.key[0] = '\0';
            return;
        }
    }
}

// =============================================================================
// REST Async Order Worker
// =============================================================================

void CoinbaseAdapter::start_rest_order_worker() {
    bool expected = false;
    if (!rest_order_running_.compare_exchange_strong(expected, true, std::memory_order_acq_rel)) {
        return;
    }
    rest_order_thread_ = std::thread([this]() { rest_order_worker(); });
}

void CoinbaseAdapter::stop_rest_order_worker() {
    if (!rest_order_running_.exchange(false, std::memory_order_acq_rel)) {
        return;
    }
    rest_order_cv_.notify_all();
    if (rest_order_thread_.joinable()) {
        rest_order_thread_.join();
    }
    std::deque<RestOrderTask> dropped;
    {
        std::lock_guard<std::mutex> lock(rest_order_mtx_);
        dropped.swap(rest_order_queue_);
    }
    for (auto& task : dropped) {
        PendingAsyncOrder pending;
        bool found = false;
        {
            std::lock_guard<std::mutex> lock(pending_orders_mtx_);
            uint64_t seq = 0;
            if (fast_parse::parse_uint64(task.client_order_id, seq)) {
                found = remove_pending(seq, pending);
            }
        }
        if (!found || !pending.order) continue;
        pending.order->complete_time_ns = tsc_cycles();
        pending.order->error_msg = "Order queue stopped";
        async_order_status_update(pending.order, ASYNC_ORDER_REJECTED);
        if (pending.callback) {
            pending.callback(pending.order, pending.user);
        }
    }
}

CoinbaseAdapter::RestOrderResponse CoinbaseAdapter::submit_cdp_order(RestOrderType type,
                                                                     const std::string& product_id,
                                                                     const char* side, double size,
                                                                     double price,
                                                                     const std::string& client_order_id) {
    RestOrderResponse result;

    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!ec_key_ || !rest_allow("orders_async")) {
        result.error_msg = "REST not available";
        return result;
    }

    std::string path = coinbase::kPathOrders;
    const char* side_str = (strcmp(side, "buy") == 0 || strcmp(side, "BUY") == 0) ? "BUY" : "SELL";
    auto size_sv = fast_fmt::qty(size);
    auto price_sv = fast_fmt::price(price);

    // Fast nested JSON body building
    char body_buf[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    if (type == RestOrderType::Market) {
        snprintf(body_buf, sizeof(body_buf),
            R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"market_market_ioc":{"base_size":"%.*s"}}})",
            client_order_id.c_str(), product_id.c_str(), side_str,
            (int)size_sv.size(), size_sv.data());
    } else {
        snprintf(body_buf, sizeof(body_buf),
            R"({"client_order_id":"%s","product_id":"%s","side":"%s","order_configuration":{"limit_limit_ioc":{"base_size":"%.*s","limit_price":"%.*s"}}})",
            client_order_id.c_str(), product_id.c_str(), side_str,
            (int)size_sv.size(), size_sv.data(),
            (int)price_sv.size(), price_sv.data());
    }
    std::string body_str(body_buf);
    std::string jwt = create_jwt("POST", path);
    if (jwt.empty()) {
        result.error_msg = "JWT creation failed";
        return result;
    }

    std::string url = state_.rest_url + path;
    const auto& headers = coinbase::auth_headers(jwt);

    HttpResponse resp;
    int ret = us_http_post(url.c_str(), headers, body_str, resp, coinbase::http_opts());
    if (!http_helpers::check_http_result(ret, resp)) {
        log_orders_http_failure("submit_cdp_order", ret, resp);
        result.error_msg = "HTTP order failed";
        return result;
    }

    auto j = json_helpers::try_parse(resp.body);
    if (!j) {
        result.error_msg = "order response parse failed";
        return result;
    }

    if (j->contains("error_response")) {
        auto& err = (*j)["error_response"];
        if (err.contains("message")) {
            result.error_msg = err["message"].get<std::string>();
        } else {
            result.error_msg = "order error_response";
        }
        return result;
    }

    const json* payload = nullptr;
    if (j->contains("success_response")) {
        payload = &(*j)["success_response"];
    } else if (j->contains("order")) {
        payload = &(*j)["order"];
    } else {
        payload = &(*j);
    }

    if (payload->contains("order_id")) {
        const auto& oid = (*payload)["order_id"];
        if (oid.is_string()) {
            result.order_id = oid.get<std::string>();
        } else if (oid.is_number_integer()) {
            result.order_id = std::string(fast_fmt::i64(oid.get<int64_t>()));
        }
    } else if (payload->contains("orderId")) {
        const auto& oid = (*payload)["orderId"];
        if (oid.is_string()) {
            result.order_id = oid.get<std::string>();
        } else if (oid.is_number_integer()) {
            result.order_id = std::string(fast_fmt::i64(oid.get<int64_t>()));
        }
    }

    double filled_size = 0.0;
    double avg_price = 0.0;
    double filled_value = 0.0;
    bool have_filled_size = parse_json_double_field(*payload, "filled_size", &filled_size) ||
                            parse_json_double_field(*payload, "total_filled_size", &filled_size) ||
                            parse_json_double_field(*payload, "cumulative_quantity", &filled_size);
    bool have_avg_price = parse_json_double_field(*payload, "average_filled_price", &avg_price) ||
                          parse_json_double_field(*payload, "avg_price", &avg_price) ||
                          parse_json_double_field(*payload, "average_price", &avg_price);
    bool have_filled_value = parse_json_double_field(*payload, "filled_value", &filled_value) ||
                             parse_json_double_field(*payload, "filled_notional", &filled_value);

    if (have_filled_size) {
        result.filled_size = filled_size;
    }
    if (have_avg_price) {
        result.avg_price = avg_price;
    }
    if (result.filled_size > 0.0 && result.avg_price <= 0.0 && have_filled_value) {
        result.avg_price = filled_value / result.filled_size;
    }
    result.have_fill = (result.filled_size > 0.0 && result.avg_price > 0.0);
    result.ok = true;
    return result;
}

void CoinbaseAdapter::rest_order_worker() {
    for (;;) {
        RestOrderTask task;
        {
            std::unique_lock<std::mutex> lock(rest_order_mtx_);
            rest_order_cv_.wait(lock, [this]() {
                return !rest_order_running_.load(std::memory_order_relaxed) || !rest_order_queue_.empty();
            });
            if (!rest_order_running_.load(std::memory_order_relaxed)) {
                break;
            }
            task = std::move(rest_order_queue_.front());
            rest_order_queue_.pop_front();
        }

        RestOrderResponse resp = submit_cdp_order(task.type, task.symbol, task.side.c_str(),
                                                  task.size, task.price, task.client_order_id);

        PendingAsyncOrder pending;
        bool pending_found = false;
        {
            std::lock_guard<std::mutex> lock(pending_orders_mtx_);
            uint64_t seq = 0;
            if (fast_parse::parse_uint64(task.client_order_id, seq)) {
                PendingSlot* slot = find_pending_slot(seq);
                if (slot) {
                    if (!resp.order_id.empty() && slot->order.venue_order_id[0] == '\0') {
                        rest_helpers::safe_strcpy(slot->order.venue_order_id, resp.order_id);
                        venue_index_insert(slot->order.venue_order_id, slot->seq);
                    }
                    pending_found = true;
                    if (!resp.ok || resp.have_fill || !user_ws_active()) {
                        remove_pending(seq, pending);
                    } else {
                        pending = slot->order;
                    }
                }
            }
        }

        if (!pending_found || !pending.order) {
            log_event("coinbase", "async_order_drop", "missing pending handle");
            continue;
        }

        if (!resp.ok) {
            pending.order->complete_time_ns = tsc_cycles();
            pending.order->error_msg = "REST order failed";
            async_order_status_update(pending.order, ASYNC_ORDER_REJECTED);
            log_event("coinbase", "async_reject", "client_id=%s err=%s",
                      task.client_order_id.c_str(), resp.error_msg.c_str());
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }

        if (resp.have_fill) {
            pending.order->complete_time_ns = tsc_cycles();
            pending.order->fill.venue_id = state_.venue_id;
            if (!resp.order_id.empty()) {
                rest_helpers::safe_strcpy(pending.order->fill.order_id, resp.order_id);
            }
            rest_helpers::safe_strcpy(pending.order->fill.symbol, pending.symbol);
            rest_helpers::safe_strcpy(pending.order->fill.side, pending.side);
            pending.order->fill.size = resp.filled_size > 0.0 ? resp.filled_size : pending.qty;
            pending.order->fill.price = resp.avg_price > 0.0 ? resp.avg_price : pending.ref_price;
            pending.order->fill.ts_local = tsc_cycles();
            async_order_status_update(pending.order, ASYNC_ORDER_FILLED);
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }

        if (!user_ws_active()) {
            pending.order->complete_time_ns = tsc_cycles();
            pending.order->error_msg = "No user WS for fill confirmation";
            async_order_status_update(pending.order, ASYNC_ORDER_REJECTED);
            log_event("coinbase", "async_reject", "client_id=%s no user ws", task.client_order_id.c_str());
            if (pending.callback) pending.callback(pending.order, pending.user);
            continue;
        }
        // Await user WS events for final fill/cancel/reject.
    }
}

// =============================================================================
// WebSocket Message Handler (HOT PATH - simdjson DOM)
// =============================================================================

void CoinbaseAdapter::handle_ws_message(std::string_view msg) {
    CoinbaseWsIn::handle_message(*this, msg);
}

// REST Trading implementations moved to coinbase_adapter_trading.cpp
// Includes: get_balances_impl, place_market_impl, place_limit_impl, cancel_order_impl,
// get_open_orders_impl, place_ioc_impl, place_fok_impl, place_market_async_impl,
// place_ioc_async_impl, poll_async_order_impl, free_async_order_impl, update_pending_async_order

} // namespace adapter

// =============================================================================
// C Factory Function
// =============================================================================

venue_stream_t* coinbase_stream_create(const venue_config_t* cfg) {
    using namespace adapter;

    auto* stream = create_adapter_stream<CoinbaseAdapter>(cfg, "coinbase");
    WIRE_ADAPTER_INTERFACE(stream, CoinbaseAdapter, coinbase);

    return stream;
}
