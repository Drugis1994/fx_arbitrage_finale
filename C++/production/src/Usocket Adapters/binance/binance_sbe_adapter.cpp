#include "binance_sbe_adapter.h"

#include "base_adapter_impl.h"
#include "auth/ed25519_sign.h"
#include "auth/hmac_ultra.h"
#include "http/us_http_client.h"
#include "parsing/fast_parser.h"
#include "parsing/simdjson_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "core/config/params.h"

#include <algorithm>
#include <array>
#include <charconv>
#include <cctype>
#include <chrono>
#include <cmath>
#include <condition_variable>
#include <cstdint>
#include <cstring>
#include <mutex>
#include <system_error>

namespace {

constexpr size_t kSbeHeaderBytes = 8;
constexpr size_t kMaxStreamsPerSub = 200;
constexpr int kPow10Max = 18;
constexpr uint16_t kFixedLenDepthSnapshot = 18;
constexpr uint16_t kFixedLenDepthDiff = 26;
constexpr uint16_t kFixedLenTrades = 18;
constexpr uint16_t kFixedLenBestBidAsk = 50;

constexpr double kPow10[] = {
    1.0,
    10.0,
    100.0,
    1000.0,
    10000.0,
    100000.0,
    1000000.0,
    10000000.0,
    100000000.0,
    1000000000.0,
    10000000000.0,
    100000000000.0,
    1000000000000.0,
    10000000000000.0,
    100000000000000.0,
    1000000000000000.0,
    10000000000000000.0,
    100000000000000000.0,
    1000000000000000000.0
};

inline double scale_multiplier(int8_t exponent) {
    if (exponent >= 0) {
        const int exp = static_cast<int>(exponent);
        if (exp <= kPow10Max) return kPow10[exp];
        return std::pow(10.0, exp);
    }
    const int exp = static_cast<int>(-exponent);
    if (exp <= kPow10Max) return 1.0 / kPow10[exp];
    return 1.0 / std::pow(10.0, exp);
}

inline uint16_t read_u16_le(const uint8_t* p) {
    return static_cast<uint16_t>(p[0]) | (static_cast<uint16_t>(p[1]) << 8);
}

inline uint32_t read_u32_le(const uint8_t* p) {
    return static_cast<uint32_t>(p[0]) |
           (static_cast<uint32_t>(p[1]) << 8) |
           (static_cast<uint32_t>(p[2]) << 16) |
           (static_cast<uint32_t>(p[3]) << 24);
}

inline uint64_t read_u64_le(const uint8_t* p) {
    return static_cast<uint64_t>(p[0]) |
           (static_cast<uint64_t>(p[1]) << 8) |
           (static_cast<uint64_t>(p[2]) << 16) |
           (static_cast<uint64_t>(p[3]) << 24) |
           (static_cast<uint64_t>(p[4]) << 32) |
           (static_cast<uint64_t>(p[5]) << 40) |
           (static_cast<uint64_t>(p[6]) << 48) |
           (static_cast<uint64_t>(p[7]) << 56);
}

struct SbeCursor {
    const uint8_t* data{nullptr};
    size_t len{0};
    size_t pos{0};

    explicit SbeCursor(std::string_view msg)
        : data(reinterpret_cast<const uint8_t*>(msg.data())), len(msg.size()), pos(0) {}

    bool read_u8(uint8_t& out) {
        if (pos + 1 > len) return false;
        out = data[pos++];
        return true;
    }

    bool read_i8(int8_t& out) {
        if (pos + 1 > len) return false;
        out = static_cast<int8_t>(data[pos++]);
        return true;
    }

    bool read_u16(uint16_t& out) {
        if (pos + 2 > len) return false;
        out = read_u16_le(data + pos);
        pos += 2;
        return true;
    }

    bool read_u32(uint32_t& out) {
        if (pos + 4 > len) return false;
        out = read_u32_le(data + pos);
        pos += 4;
        return true;
    }

    bool read_i64(int64_t& out) {
        if (pos + 8 > len) return false;
        out = static_cast<int64_t>(read_u64_le(data + pos));
        pos += 8;
        return true;
    }

    bool skip(size_t n) {
        if (pos + n > len) return false;
        pos += n;
        return true;
    }

    const uint8_t* ptr() const {
        return data + pos;
    }
};

struct SbeHeader {
    uint16_t block_len{0};
    uint16_t template_id{0};
    uint16_t schema_id{0};
    uint16_t version{0};
};

bool read_header(SbeCursor& cur, SbeHeader& out) {
    if (!cur.read_u16(out.block_len)) return false;
    if (!cur.read_u16(out.template_id)) return false;
    if (!cur.read_u16(out.schema_id)) return false;
    if (!cur.read_u16(out.version)) return false;
    return true;
}

inline bool validate_schema_version(const SbeHeader& hdr) {
    if (hdr.schema_id != adapter::binance::kSbeStreamSchemaId ||
        hdr.version != adapter::binance::kSbeStreamSchemaVersion) {
        log_warn("binance", "sbe_schema_mismatch",
                 "schema_id=%u version=%u template_id=%u block_len=%u",
                 hdr.schema_id, hdr.version, hdr.template_id, hdr.block_len);
        return false;
    }
    return true;
}

inline bool skip_fixed_padding(SbeCursor& cur, const SbeHeader& hdr, uint16_t expected_fixed,
                               const char* context) {
    if (hdr.block_len != expected_fixed) {
        log_warn("binance", "sbe_block_len",
                 "ctx=%s template_id=%u block_len=%u expected=%u",
                 context, hdr.template_id, hdr.block_len, expected_fixed);
        return false;
    }
    (void)cur;
    return true;
}

bool read_group16(SbeCursor& cur, uint16_t& block_len, uint16_t& count, const uint8_t*& data_ptr) {
    if (!cur.read_u16(block_len)) return false;
    if (!cur.read_u16(count)) return false;
    data_ptr = cur.ptr();
    const size_t bytes = static_cast<size_t>(block_len) * count;
    return cur.skip(bytes);
}

bool read_group32(SbeCursor& cur, uint16_t& block_len, uint32_t& count, const uint8_t*& data_ptr) {
    if (!cur.read_u16(block_len)) return false;
    if (!cur.read_u32(count)) return false;
    data_ptr = cur.ptr();
    const size_t bytes = static_cast<size_t>(block_len) * count;
    return cur.skip(bytes);
}

bool read_var_string8(SbeCursor& cur, std::string_view& out) {
    uint8_t len = 0;
    if (!cur.read_u8(len)) return false;
    if (cur.pos + len > cur.len) return false;
    out = std::string_view(reinterpret_cast<const char*>(cur.data + cur.pos), len);
    cur.pos += len;
    return true;
}

size_t fill_snapshot_side(const uint8_t* ptr, uint16_t count, uint16_t block_len,
                          double price_mul, double qty_mul,
                          double* prices, double* qtys, size_t max_levels) {
    if (!ptr || block_len < 16) return 0;
    size_t out = 0;
    for (uint16_t i = 0; i < count && out < max_levels; ++i) {
        const int64_t price_m = static_cast<int64_t>(read_u64_le(ptr));
        const int64_t qty_m = static_cast<int64_t>(read_u64_le(ptr + 8));
        const double price = static_cast<double>(price_m) * price_mul;
        const double qty = static_cast<double>(qty_m) * qty_mul;
        if (qty > 0.0) {
            prices[out] = price;
            qtys[out] = qty;
            ++out;
        }
        ptr += block_len;
    }
    return out;
}

} // namespace

namespace adapter {

// =============================================================================
// C Interface Trampolines
// =============================================================================
DEFINE_ADAPTER_TRAMPOLINES(BinanceSbeAdapter, binance_sbe)

// =============================================================================
// Lifecycle
// =============================================================================

BinanceSbeAdapter::BinanceSbeAdapter() = default;

BinanceSbeAdapter::~BinanceSbeAdapter() = default;

// =============================================================================
// Connection + Subscription
// =============================================================================

std::string BinanceSbeAdapter::build_ws_url(const std::vector<std::string>& /*symbols*/, int /*channels*/) {
    std::string base = state_.ws_url.empty() ? binance::kWsSbeBaseUrl : state_.ws_url;
    return binance::build_ws_stream_url(base);
}

std::string BinanceSbeAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    if (symbols.empty()) return {};

    std::vector<std::string> streams;
    streams.reserve(symbols.size() * 4);

    for (const auto& sym : symbols) {
        std::string venue_sym = symbol_to_venue(sym);
        for (char& c : venue_sym) {
            c = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
        }

        if (channels & CHANNEL_DEPTH) {
            streams.push_back(venue_sym + binance::kStreamDepth);
            streams.push_back(venue_sym + binance::kStreamDepth20);
        }
        if (channels & CHANNEL_TRADES) {
            streams.push_back(venue_sym + binance::kStreamTrade);
        }
        if (channels & CHANNEL_QUOTES) {
            streams.push_back(venue_sym + binance::kStreamBestBidAsk);
        }
    }

    auto build_subscribe = [](const std::vector<std::string>& batch, uint64_t id) {
        size_t total_len = 64;
        for (const auto& s : batch) total_len += s.size() + 3;
        std::string msg;
        msg.reserve(total_len);
        msg.append("{\"").append(binance::kJsonFieldMethod).append("\":\"")
           .append(binance::kWsStreamSubscribe).append("\",\"")
           .append(binance::kJsonFieldParams).append("\":[");
        for (size_t i = 0; i < batch.size(); ++i) {
            msg.push_back('"');
            msg.append(batch[i]);
            msg.push_back('"');
            if (i + 1 < batch.size()) msg.push_back(',');
        }
        msg.append("],\"").append(binance::kJsonFieldId).append("\":");
        msg.append(std::to_string(id));
        msg.push_back('}');
        return msg;
    };

    std::string payload;
    payload.reserve(streams.size() * 32);

    size_t start = 0;
    uint64_t id = 1;
    while (start < streams.size()) {
        const size_t remaining = streams.size() - start;
        const size_t count = std::min(remaining, kMaxStreamsPerSub);
        std::vector<std::string> batch;
        batch.reserve(count);
        for (size_t i = 0; i < count; ++i) {
            batch.push_back(streams[start + i]);
        }
        if (!payload.empty()) payload.push_back('\n');
        payload += build_subscribe(batch, id++);
        start += count;
    }

    return payload;
}

void BinanceSbeAdapter::diff_ring_init(DepthDiffRing& ring, size_t capacity, size_t max_bytes) {
    ring.capacity = capacity;
    ring.max_bytes = max_bytes;
    ring.head = 0;
    ring.count = 0;
    ring.storage = std::make_unique<char[]>(capacity * max_bytes);
    ring.meta.assign(capacity, {});
}

void BinanceSbeAdapter::diff_ring_clear(DepthDiffRing& ring) {
    ring.head = 0;
    ring.count = 0;
}

bool BinanceSbeAdapter::diff_ring_empty(const DepthDiffRing& ring) {
    return ring.count == 0;
}

size_t BinanceSbeAdapter::diff_ring_size(const DepthDiffRing& ring) {
    return ring.count;
}

BinanceSbeAdapter::DepthDiffMeta* BinanceSbeAdapter::diff_ring_front(DepthDiffRing& ring) {
    if (diff_ring_empty(ring)) return nullptr;
    return &ring.meta[ring.head];
}

std::string_view BinanceSbeAdapter::diff_ring_front_payload(const DepthDiffRing& ring) {
    if (diff_ring_empty(ring)) return {};
    const DepthDiffMeta& meta = ring.meta[ring.head];
    const char* ptr = ring.storage.get() + ring.head * ring.max_bytes;
    return std::string_view(ptr, meta.size);
}

void BinanceSbeAdapter::diff_ring_pop_front(DepthDiffRing& ring) {
    if (diff_ring_empty(ring)) return;
    ring.head = (ring.head + 1) % ring.capacity;
    --ring.count;
}

bool BinanceSbeAdapter::diff_ring_push(DepthDiffRing& ring, std::string_view payload,
                                       uint64_t first_id, uint64_t last_id, uint64_t ts_local) {
    if (ring.capacity == 0 || ring.max_bytes == 0) return false;
    if (payload.size() > ring.max_bytes) return false;
    if (ring.count >= ring.capacity) return false;
    const size_t idx = (ring.head + ring.count) % ring.capacity;
    char* dst = ring.storage.get() + idx * ring.max_bytes;
    std::memcpy(dst, payload.data(), payload.size());
    ring.meta[idx].first_id = first_id;
    ring.meta[idx].last_id = last_id;
    ring.meta[idx].ts_local = ts_local;
    ring.meta[idx].size = static_cast<uint32_t>(payload.size());
    ++ring.count;
    return true;
}

const SymbolEntry* BinanceSbeAdapter::lookup_symbol(std::string_view symbol) const {
    const auto* entry = state_.sym_cache.lookup(symbol);
    if (entry || symbol.empty()) return entry;

    std::array<char, 64> buf{};
    if (symbol.size() >= buf.size()) return nullptr;

    bool changed = false;
    for (size_t i = 0; i < symbol.size(); ++i) {
        unsigned char c = static_cast<unsigned char>(symbol[i]);
        char upper = static_cast<char>(std::toupper(c));
        if (upper != symbol[i]) changed = true;
        buf[i] = upper;
    }
    if (changed) {
        entry = state_.sym_cache.lookup(std::string_view(buf.data(), symbol.size()));
        if (entry) return entry;
    }

    changed = false;
    for (size_t i = 0; i < symbol.size(); ++i) {
        unsigned char c = static_cast<unsigned char>(symbol[i]);
        char lower = static_cast<char>(std::tolower(c));
        if (lower != symbol[i]) changed = true;
        buf[i] = lower;
    }
    if (changed) {
        entry = state_.sym_cache.lookup(std::string_view(buf.data(), symbol.size()));
        if (entry) return entry;
    }

    return nullptr;
}

int BinanceSbeAdapter::connect_impl(const char** symbols, size_t n_symbols, int channels) {
    int rc = BaseAdapter<BinanceSbeAdapter>::connect_impl(symbols, n_symbols, channels);
    if (rc == 0) {
        book_sync_.clear();
        book_sync_.resize(state_.books_vec.size());
    }
    return rc;
}

void BinanceSbeAdapter::init_extra_state(const venue_config_t* /*cfg*/) {
    cfg_ = binance::load_from_env("BINANCE");

    if (!state_.rest_url.empty()) {
        cfg_.rest_base_url = state_.rest_url;
    } else if (!cfg_.rest_base_url.empty()) {
        state_.rest_url = cfg_.rest_base_url;
    }

    if (!state_.ws_url.empty()) {
        cfg_.ws_sbe_base_url = state_.ws_url;
    } else if (!cfg_.ws_sbe_base_url.empty()) {
        state_.ws_url = cfg_.ws_sbe_base_url;
    }

    if (!state_.api_key.empty()) {
        cfg_.api_key = state_.api_key;
    } else if (!cfg_.api_key.empty()) {
        state_.api_key = cfg_.api_key;
    }

    if (!state_.api_secret.empty()) {
        cfg_.api_secret = state_.api_secret;
    } else if (!cfg_.api_secret.empty()) {
        state_.api_secret = cfg_.api_secret;
    }

    if (state_.ws_ping_sec <= 0) {
        state_.ws_ping_sec = params::venues::binance::WS_PING_SEC;
    }
}

void BinanceSbeAdapter::configure_ws_client(WsClientAsync& client) {
    // SBE market data: API key in X-MBX-APIKEY header; control frames are JSON text.
    // Docs: https://developers.binance.com/docs/binance-spot-api-docs/sbe-market-data-streams
    client.set_handshake_headers(binance::build_sbe_handshake_headers(cfg_));
    client.set_rotation_interval_ms(static_cast<int64_t>(binance::kWsMaxConnectionMs));
    client.set_sub_delay_ms(params::network::BINANCE_SUB_DELAY_MS);
    client.set_on_rotate([this]() {
        ++md_stats_.resync;
        log_warn("binance", "md_resync", "count=%llu reason=rotate symbol=*",
                 static_cast<unsigned long long>(md_stats_.resync));
        request_book_resync("rotate");
    });
    client.set_message_callback([this](std::string_view msg, uint8_t opcode) {
        handle_ws_message_ex(msg, opcode);
    });
}

void BinanceSbeAdapter::on_ws_connected() {
    for (auto& sync : book_sync_) {
        sync.ready = false;
        sync.last_update_id = 0;
        diff_ring_clear(sync.buffered);
    }
}

// =============================================================================
// Time Sync (REST)
// =============================================================================

int64_t BinanceSbeAdapter::fetch_server_time_ms() {
    std::string url = state_.rest_url + "/api/v3/time";
    HttpResponse resp;
    int ret = us_http_get(url, {}, resp);
    if (ret != 0 || resp.status != params::http::STATUS_OK) {
        return 0;
    }

    const char* key = "\"serverTime\":";
    const char* found = std::strstr(resp.body.c_str(), key);
    if (!found) return 0;
    found += std::strlen(key);

    int64_t server_ms = 0;
    while (*found && (*found < '0' || *found > '9')) ++found;
    const char* end = found;
    while (*end && (*end >= '0' && *end <= '9')) ++end;
    if (end == found) return 0;
    std::string_view sv(found, static_cast<size_t>(end - found));
    if (!fast_parse::parse_int64(sv, server_ms)) return 0;
    return server_ms;
}

void BinanceSbeAdapter::load_exchange_info(const std::vector<std::string>& /*symbols*/) {}

void BinanceSbeAdapter::load_trading_fees() {
    // Prefer WS API for fees (USER_DATA). REST is fallback-only.
    // Docs: https://developers.binance.com/docs/binance-spot-api-docs/websocket-api/account-requests
    // Signature rules: https://developers.binance.com/docs/binance-spot-api-docs/websocket-api/request-security
    if (state_.api_key.empty()) {
        log_warn("binance", "no_api_key", "cannot fetch fees without api_key");
        return;
    }

    const bool ed25519_ok = cfg_.ed25519_signer && cfg_.ed25519_signer->is_valid();
    const bool hmac_ok = !state_.api_secret.empty();
    if (!ed25519_ok && !hmac_ok) {
        log_warn("binance", "no_signer", "cannot fetch fees without Ed25519 key or HMAC secret");
        return;
    }

    uint64_t ts = server_time_ms();
    if (ts == 0) {
        ts = timer::wall_ms();
    }
    const int recv_window = params::venues::binance::RECV_WINDOW_MS;

    std::string ts_str = std::to_string(ts);
    std::string recv_str = std::to_string(recv_window);

    struct ParamRef {
        std::string_view key;
        std::string_view value;
    };
    std::array<ParamRef, 3> params = {{
        {"apiKey", state_.api_key},
        {"recvWindow", recv_str},
        {"timestamp", ts_str}
    }};
    std::sort(params.begin(), params.end(),
              [](const ParamRef& a, const ParamRef& b) { return a.key < b.key; });

    std::string sig_payload;
    sig_payload.reserve(state_.api_key.size() + ts_str.size() + recv_str.size() + 32);
    for (const auto& p : params) {
        if (!sig_payload.empty()) sig_payload.push_back('&');
        sig_payload.append(p.key);
        sig_payload.push_back('=');
        sig_payload.append(p.value);
    }

    std::string signature;
    if (ed25519_ok) {
        signature = cfg_.ed25519_signer->sign(sig_payload);
    } else {
        auth::TrueIpadOpadHmac hmac(state_.api_secret);
        signature.assign(hmac.sign_hex(sig_payload));
    }

    if (signature.empty()) {
        log_warn("binance", "fee_sign_failed", "signature empty");
        return;
    }

    std::string req_id = "fee_" + std::to_string(timer::mono_ms());
    std::string request;
    request.reserve(256 + state_.api_key.size() + signature.size());
    request.append("{\"id\":\"").append(req_id)
        .append("\",\"method\":\"").append(binance::kWsApiAccountStatus)
        .append("\",\"params\":{")
        .append("\"apiKey\":\"").append(state_.api_key).append("\",")
        .append("\"recvWindow\":").append(recv_str).append(",")
        .append("\"timestamp\":").append(ts_str).append(",")
        .append("\"signature\":\"").append(signature).append("\"}}");

    boost::asio::io_context ioc;
    std::mutex mtx;
    std::condition_variable cv;
    bool done = false;
    bool ok = false;
    double maker_bps = 0.0;
    double taker_bps = 0.0;
    std::string err_msg;

    auto on_done = [&](bool success, std::string_view err) {
        std::lock_guard<std::mutex> lock(mtx);
        done = true;
        ok = success;
        if (!err.empty()) err_msg.assign(err);
        cv.notify_one();
    };

    auto ws = std::make_shared<WsClientAsync>(
        ioc,
        binance::ws_api_url(cfg_, /*use_sbe=*/false, /*use_alt=*/false),
        [&](std::string_view msg) {
            if (msg.empty()) return;
            auto& parser = fast_json::get_dom_parser();
            simdjson::padded_string padded(msg);
            simdjson::dom::element doc;
            if (parser.parse(padded).get(doc)) {
                on_done(false, "fee_parse_error");
                return;
            }

            std::string_view id_sv;
            if (!doc["id"].get_string().get(id_sv)) {
                if (id_sv != req_id) return;
            }

            int64_t status = 0;
            (void)doc["status"].get_int64().get(status);
            if (status != params::http::STATUS_OK) {
                on_done(false, "fee_status_not_ok");
                return;
            }

            simdjson::dom::element result;
            if (doc["result"].get(result)) {
                on_done(false, "fee_missing_result");
                return;
            }

            simdjson::dom::element rates;
            double maker = 0.0;
            double taker = 0.0;
            if (!result["commissionRates"].get(rates)) {
                maker = fast_json::dom_get_double_str(rates, "maker");
                taker = fast_json::dom_get_double_str(rates, "taker");
            }
            if (maker > 0.0 || taker > 0.0) {
                maker_bps = maker * params::tuning::BPS_SCALE;
                taker_bps = taker * params::tuning::BPS_SCALE;
                on_done(true, {});
                return;
            }

            int64_t maker_commission = 0;
            int64_t taker_commission = 0;
            (void)result["makerCommission"].get_int64().get(maker_commission);
            (void)result["takerCommission"].get_int64().get(taker_commission);
            if (maker_commission > 0 || taker_commission > 0) {
                maker_bps = static_cast<double>(maker_commission);
                taker_bps = static_cast<double>(taker_commission);
                on_done(true, {});
                return;
            }

            on_done(false, "fee_missing_rates");
        },
        [&](std::string_view err) {
            on_done(false, err);
        });

    ws->set_on_connect([ws, request]() {
        ws->send_async(request);
    });
    ws->set_max_retries(1);
    ws->start();

    {
        std::unique_lock<std::mutex> lock(mtx);
        if (!cv.wait_for(lock, std::chrono::seconds(5), [&] { return done; })) {
            err_msg = "fee_timeout";
        }
    }

    ws->stop();

    if (ok) {
        state_.taker_fee_bps = taker_bps;
        state_.maker_fee_bps = maker_bps;
        log_event("binance", "fees_loaded", "taker=%.2f maker=%.2f bps (WS API account.status)",
                  state_.taker_fee_bps, state_.maker_fee_bps);
    } else {
        log_warn("binance", "fees_failed", "WS API fee load failed (%s)", err_msg.c_str());
    }
}

// =============================================================================
// Trading Stubs (WS API not wired yet)
// =============================================================================

int BinanceSbeAdapter::get_balances_impl(venue_balance_t* /*out*/, size_t /*max*/, size_t* n) {
    if (n) *n = 0;
    return -1;
}

int BinanceSbeAdapter::place_market_impl(const char* /*sym*/, const char* /*side*/, double /*size*/, venue_fill_t* /*out*/) {
    log_event("binance", "place_market", "SBE adapter trading not implemented");
    return -1;
}

int BinanceSbeAdapter::place_limit_impl(const char* /*sym*/, const char* /*side*/, double /*size*/, double /*price*/, venue_order_t* /*out*/) {
    log_event("binance", "place_limit", "SBE adapter trading not implemented");
    return -1;
}

int BinanceSbeAdapter::place_ioc_impl(const char* /*sym*/, const char* /*side*/, double /*size*/, double /*price*/, venue_fill_t* /*out*/) {
    log_event("binance", "place_ioc", "SBE adapter trading not implemented");
    return -1;
}

int BinanceSbeAdapter::place_fok_impl(const char* /*sym*/, const char* /*side*/, double /*size*/, double /*price*/, venue_fill_t* /*out*/) {
    log_event("binance", "place_fok", "SBE adapter trading not implemented");
    return -1;
}

int BinanceSbeAdapter::cancel_order_impl(const char* /*order_id*/) {
    log_event("binance", "cancel_order", "SBE adapter trading not implemented");
    return -1;
}

int BinanceSbeAdapter::get_open_orders_impl(venue_order_t* /*out*/, size_t /*max*/, size_t* n) {
    if (n) *n = 0;
    return -1;
}

// =============================================================================
// Message Handling
// =============================================================================

void BinanceSbeAdapter::handle_ws_message(std::string_view msg) {
    record_activity();

    if (state_.cb_message) {
        std::string copy(msg);
        state_.cb_message(state_.venue_id, copy.c_str(), state_.cb_message_user);
    }

    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    size_t buf_cap = ws_buf.capacity();
    auto doc_result = parser.iterate(buf, msg.size(), buf_cap);
    if (doc_result.error()) {
        if (msg.find("\"error\"") != std::string_view::npos) {
            log_warn("binance", "ws_error", "payload=%.*s", static_cast<int>(msg.size()), msg.data());
        }
        return;
    }

    auto doc = std::move(doc_result).value_unsafe();
    simdjson::ondemand::object obj;
    if (doc.get_object().get(obj)) return;

    auto id_field = obj.find_field_unordered("id");
    auto result_field = obj.find_field_unordered("result");
    auto error_field = obj.find_field_unordered("error");

    if (!id_field.error() || !result_field.error() || !error_field.error()) {
        uint64_t id = 0;
        bool has_id = false;
        if (!id_field.error()) {
            auto id_val = id_field.value_unsafe();
            id = adapter::sj::od_get_uint64(id_val);
            has_id = true;
        }

        if (!error_field.error()) {
            int64_t code = 0;
            std::string_view msg_sv;
            simdjson::ondemand::object err_obj;
            if (!error_field.get_object().get(err_obj)) {
                auto code_field = err_obj.find_field_unordered("code");
                if (!code_field.error()) {
                    auto code_val = code_field.value_unsafe();
                    code = adapter::sj::od_get_int64(code_val);
                }
                msg_sv = adapter::sj::od_get_string(err_obj.find_field_unordered("msg"));
            } else {
                msg_sv = adapter::sj::od_get_string(error_field);
            }
            log_warn("binance", "sub_error", "id=%llu has_id=%d code=%lld msg=%.*s",
                     static_cast<unsigned long long>(id),
                     has_id ? 1 : 0,
                     static_cast<long long>(code),
                     static_cast<int>(msg_sv.size()), msg_sv.data());
            return;
        }

        if (!result_field.error()) {
            auto res_val = result_field.value_unsafe();
            if (res_val.is_null()) {
                log_warn("binance", "sub_ack", "id=%llu has_id=%d result=null",
                         static_cast<unsigned long long>(id),
                         has_id ? 1 : 0);
            } else {
                std::string_view res_sv = adapter::sj::od_get_string(res_val);
                if (!res_sv.empty()) {
                    log_warn("binance", "sub_ack", "id=%llu has_id=%d result=%.*s",
                             static_cast<unsigned long long>(id),
                             has_id ? 1 : 0,
                             static_cast<int>(res_sv.size()), res_sv.data());
                } else {
                    log_warn("binance", "sub_ack", "id=%llu has_id=%d result=non-null",
                             static_cast<unsigned long long>(id),
                             has_id ? 1 : 0);
                }
            }
            return;
        }
    }
}

void BinanceSbeAdapter::handle_ws_message_ex(std::string_view msg, uint8_t opcode) {
    if (opcode == 0x2) {
        handle_sbe_frame(msg);
        return;
    }
    if (opcode == 0x1) {
        handle_ws_message(msg);
    }
}

void BinanceSbeAdapter::handle_sbe_frame(std::string_view msg) {
    record_activity();

    if (msg.size() < kSbeHeaderBytes) return;
    SbeCursor cur(msg);
    SbeHeader hdr;
    if (!read_header(cur, hdr)) return;
    if (!validate_schema_version(hdr)) return;

    switch (hdr.template_id) {
        case binance::kSbeTemplateDepthDiff:
            handle_depth_diff(msg);
            break;
        case binance::kSbeTemplateDepthSnapshot:
            handle_depth_snapshot(msg);
            break;
        case binance::kSbeTemplateTrades:
            handle_trades(msg);
            break;
        case binance::kSbeTemplateBestBidAsk:
            handle_best_bid_ask(msg);
            break;
        default:
            break;
    }
}

void BinanceSbeAdapter::handle_depth_snapshot(std::string_view msg) {
    SbeCursor cur(msg);
    SbeHeader hdr;
    if (!read_header(cur, hdr)) return;
    if (hdr.template_id != binance::kSbeTemplateDepthSnapshot) return;

    int64_t event_time_us = 0;
    int64_t book_update_id = 0;
    int8_t price_exp = 0;
    int8_t qty_exp = 0;
    if (!cur.read_i64(event_time_us)) return;
    if (!cur.read_i64(book_update_id)) return;
    if (!cur.read_i8(price_exp)) return;
    if (!cur.read_i8(qty_exp)) return;
    if (!skip_fixed_padding(cur, hdr, kFixedLenDepthSnapshot, "depth_snapshot")) return;
    const double price_mul = scale_multiplier(price_exp);
    const double qty_mul = scale_multiplier(qty_exp);

    uint16_t bid_block = 0;
    uint16_t bid_count = 0;
    const uint8_t* bids_ptr = nullptr;
    if (!read_group16(cur, bid_block, bid_count, bids_ptr)) return;

    uint16_t ask_block = 0;
    uint16_t ask_count = 0;
    const uint8_t* asks_ptr = nullptr;
    if (!read_group16(cur, ask_block, ask_count, asks_ptr)) return;

    std::string_view symbol;
    if (!read_var_string8(cur, symbol)) return;

    const auto* entry = lookup_symbol(symbol);
    if (!entry) return;

    hft::HftOrderBook* book_ptr = state_.get_book_fast(entry->instrument_id);
    if (!book_ptr) {
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        book_ptr = &state_.get_or_create_book(symbol);
    }
    if (!book_ptr) return;

    BookSyncState* sync_ptr = nullptr;
    if (entry->instrument_id >= 0 &&
        static_cast<size_t>(entry->instrument_id) < book_sync_.size()) {
        sync_ptr = &book_sync_[entry->instrument_id];
        if (sync_ptr->ready && book_ptr->front().ready) {
            return;
        }
    }

    auto& back = book_ptr->begin_write();
    back.clear();

    const size_t bid_out = fill_snapshot_side(
        bids_ptr, bid_count, bid_block, price_mul, qty_mul,
        back.bid_prices, back.bid_qtys, hft::FULL_BOOK_MAX_LEVELS);
    const size_t ask_out = fill_snapshot_side(
        asks_ptr, ask_count, ask_block, price_mul, qty_mul,
        back.ask_prices, back.ask_qtys, hft::FULL_BOOK_MAX_LEVELS);

    back.bid_count = static_cast<uint32_t>(bid_out);
    back.ask_count = static_cast<uint32_t>(ask_out);
    back.update_id = static_cast<uint64_t>(book_update_id);
    back.ready = (bid_out > 0 && ask_out > 0);
    book_ptr->end_write();

    ++md_stats_.snapshot_applied;
    log_warn("binance", "snapshot_applied",
             "count=%llu symbol=%.*s update_id=%llu bids=%zu asks=%zu",
             static_cast<unsigned long long>(md_stats_.snapshot_applied),
             static_cast<int>(symbol.size()), symbol.data(),
             static_cast<unsigned long long>(back.update_id),
             bid_out, ask_out);

    if (sync_ptr) {
        auto& sync = *sync_ptr;
        sync.ready = back.ready;
        sync.last_update_id = back.update_id;
        bool had_buffer = !diff_ring_empty(sync.buffered);
        if (state_.cb_depth) {
            venue_depth_t depth{};
            init_depth(depth, symbol, entry);
            depth.is_snapshot = 1;
            depth.update_id = back.update_id;
            depth.ts_exchange = static_cast<uint64_t>(event_time_us) * params::timing::NS_PER_US;
            depth.ts_local = tsc_cycles();
            depth.n_bids = bid_out;
            depth.n_asks = ask_out;
            state_.cb_depth(&depth, state_.cb_depth_user);
        }

        apply_buffered_diffs(static_cast<size_t>(entry->instrument_id), back.update_id);

        if (had_buffer) {
            return;
        }
    } else if (state_.cb_depth) {
        venue_depth_t depth{};
        init_depth(depth, symbol, entry);
        depth.is_snapshot = 1;
        depth.update_id = back.update_id;
        depth.ts_exchange = static_cast<uint64_t>(event_time_us) * params::timing::NS_PER_US;
        depth.ts_local = tsc_cycles();
        depth.n_bids = bid_out;
        depth.n_asks = ask_out;
        state_.cb_depth(&depth, state_.cb_depth_user);
    }

    const auto& updated = book_ptr->front();
    if (state_.cb_quote && updated.ready && !updated.bids_empty() && !updated.asks_empty()) {
        venue_quote_t quote{};
        init_quote(quote, symbol, entry);
        quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
        quote.bid = updated.best_bid();
        quote.bid_size = updated.best_bid_size();
        quote.ask = updated.best_ask();
        quote.ask_size = updated.best_ask_size();
        quote.ts_exchange = static_cast<uint64_t>(event_time_us) * params::timing::NS_PER_US;
        quote.ts_local = tsc_cycles();
        state_.cb_quote(&quote, state_.cb_quote_user);
    }
}

void BinanceSbeAdapter::handle_depth_diff(std::string_view msg) {
    process_depth_diff(msg, true);
}

bool BinanceSbeAdapter::process_depth_diff(std::string_view msg, bool allow_buffer) {
    SbeCursor cur(msg);
    SbeHeader hdr;
    if (!read_header(cur, hdr)) return false;
    if (hdr.template_id != binance::kSbeTemplateDepthDiff) return false;
    if (!validate_schema_version(hdr)) return false;

    int64_t event_time_us = 0;
    int64_t first_update_id = 0;
    int64_t last_update_id = 0;
    int8_t price_exp = 0;
    int8_t qty_exp = 0;
    if (!cur.read_i64(event_time_us)) return false;
    if (!cur.read_i64(first_update_id)) return false;
    if (!cur.read_i64(last_update_id)) return false;
    if (!cur.read_i8(price_exp)) return false;
    if (!cur.read_i8(qty_exp)) return false;
    if (!skip_fixed_padding(cur, hdr, kFixedLenDepthDiff, "depth_diff")) return false;
    const double price_mul = scale_multiplier(price_exp);
    const double qty_mul = scale_multiplier(qty_exp);

    uint16_t bid_block = 0;
    uint16_t bid_count = 0;
    const uint8_t* bids_ptr = nullptr;
    if (!read_group16(cur, bid_block, bid_count, bids_ptr)) return false;

    uint16_t ask_block = 0;
    uint16_t ask_count = 0;
    const uint8_t* asks_ptr = nullptr;
    if (!read_group16(cur, ask_block, ask_count, asks_ptr)) return false;

    std::string_view symbol;
    if (!read_var_string8(cur, symbol)) return false;

    const auto* entry = lookup_symbol(symbol);
    if (!entry) return false;

    hft::HftOrderBook* book_ptr = state_.get_book_fast(entry->instrument_id);
    if (!book_ptr) {
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        book_ptr = &state_.get_or_create_book(symbol);
    }
    if (!book_ptr) return false;

    if (entry->instrument_id < 0 || static_cast<size_t>(entry->instrument_id) >= book_sync_.size()) {
        return false;
    }
    auto& sync = book_sync_[entry->instrument_id];

    if (!sync.ready || !book_ptr->front().ready) {
        if (!allow_buffer) return false;
        auto& ring = sync.buffered;
        if (ring.capacity == 0 || ring.max_bytes == 0) {
            const size_t init_bytes = std::max(msg.size(), max_buffered_diff_bytes_);
            diff_ring_init(ring, max_buffered_diffs_, init_bytes);
        } else if (msg.size() > ring.max_bytes) {
            const size_t old_max = ring.max_bytes;
            const size_t new_max = std::max(msg.size(), max_buffered_diff_bytes_);
            diff_ring_init(ring, max_buffered_diffs_, new_max);
            sync.ready = false;
            sync.last_update_id = 0;
            ++md_stats_.resync;
            log_warn("binance", "md_resync",
                     "count=%llu reason=diff_buffer_resize symbol=%s old_max=%zu new_max=%zu",
                     static_cast<unsigned long long>(md_stats_.resync),
                     entry->venue_sym, old_max, new_max);
            request_book_resync("diff_buffer_resize", entry->venue_sym);
        }
        if (diff_ring_size(ring) >= ring.capacity) {
            const size_t buffered_before = diff_ring_size(ring);
            diff_ring_clear(ring);
            sync.ready = false;
            sync.last_update_id = 0;
            ++md_stats_.resync;
            log_warn("binance", "md_resync",
                     "count=%llu reason=diff_buffer_overflow symbol=%s buffered=%zu",
                     static_cast<unsigned long long>(md_stats_.resync),
                     entry->venue_sym, buffered_before);
            request_book_resync("diff_buffer_overflow", entry->venue_sym);
        }
        const bool was_empty = diff_ring_empty(ring);
        const bool pushed = diff_ring_push(
            ring, msg,
            static_cast<uint64_t>(first_update_id),
            static_cast<uint64_t>(last_update_id),
            tsc_cycles());
        if (!pushed) {
            ++md_stats_.resync;
            log_warn("binance", "md_resync",
                     "count=%llu reason=diff_buffer_push_failed symbol=%s size=%zu",
                     static_cast<unsigned long long>(md_stats_.resync),
                     entry->venue_sym, msg.size());
            request_book_resync("diff_buffer_push_failed", entry->venue_sym);
            return false;
        }
        ++md_stats_.diff_buffered;
        if (was_empty) {
            log_warn("binance", "diff_buffered",
                     "count=%llu symbol=%s buffered=%zu first_id=%llu last_id=%llu",
                     static_cast<unsigned long long>(md_stats_.diff_buffered),
                     entry->venue_sym, diff_ring_size(ring),
                     static_cast<unsigned long long>(first_update_id),
                     static_cast<unsigned long long>(last_update_id));
        }
        return false;
    }

    const uint64_t current_id = book_ptr->front().update_id;
    const uint64_t first_id = static_cast<uint64_t>(first_update_id);
    const uint64_t last_id = static_cast<uint64_t>(last_update_id);

    if (last_id <= current_id) {
        return true;  // stale update
    }
    // U/u continuity: first_id must satisfy current_id + 1 within [first_id, last_id].
    if (first_id > current_id + 1) {
        sync.ready = false;
        sync.last_update_id = 0;
        book_ptr->clear();
        ++md_stats_.gap;
        ++md_stats_.resync;
        log_warn("binance", "md_gap",
                 "gap_count=%llu resync_count=%llu reason=depth_gap symbol=%s current_id=%llu first_id=%llu last_id=%llu",
                 static_cast<unsigned long long>(md_stats_.gap),
                 static_cast<unsigned long long>(md_stats_.resync),
                 entry->venue_sym,
                 static_cast<unsigned long long>(current_id),
                 static_cast<unsigned long long>(first_id),
                 static_cast<unsigned long long>(last_id));
        request_book_resync("depth_gap", entry->venue_sym);
        return false;
    }

    auto& back = book_ptr->begin_write();
    size_t n_bids = 0;
    size_t n_asks = 0;

    if (bid_block >= 16) {
        const uint8_t* ptr = bids_ptr;
        for (uint16_t i = 0; i < bid_count; ++i) {
            const int64_t price_m = static_cast<int64_t>(read_u64_le(ptr));
            const int64_t qty_m = static_cast<int64_t>(read_u64_le(ptr + 8));
            const double price = static_cast<double>(price_m) * price_mul;
            const double qty = static_cast<double>(qty_m) * qty_mul;
            back.set_bid(price, qty);
            ++n_bids;
            ptr += bid_block;
        }
    }

    if (ask_block >= 16) {
        const uint8_t* ptr = asks_ptr;
        for (uint16_t i = 0; i < ask_count; ++i) {
            const int64_t price_m = static_cast<int64_t>(read_u64_le(ptr));
            const int64_t qty_m = static_cast<int64_t>(read_u64_le(ptr + 8));
            const double price = static_cast<double>(price_m) * price_mul;
            const double qty = static_cast<double>(qty_m) * qty_mul;
            back.set_ask(price, qty);
            ++n_asks;
            ptr += ask_block;
        }
    }

    back.update_id = last_id;
    book_ptr->end_write();

    ++md_stats_.diff_applied;
    sync.last_update_id = last_id;
    sync.ready = true;

    if (state_.cb_depth) {
        venue_depth_t depth{};
        init_depth(depth, symbol, entry);
        depth.is_snapshot = 0;
        depth.update_id = last_id;
        depth.ts_exchange = static_cast<uint64_t>(event_time_us) * params::timing::NS_PER_US;
        depth.ts_local = tsc_cycles();
        depth.n_bids = n_bids;
        depth.n_asks = n_asks;
        state_.cb_depth(&depth, state_.cb_depth_user);
    }

    const auto& updated = book_ptr->front();
    if (state_.cb_quote && updated.ready && !updated.bids_empty() && !updated.asks_empty()) {
        venue_quote_t quote{};
        init_quote(quote, symbol, entry);
        quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
        quote.bid = updated.best_bid();
        quote.bid_size = updated.best_bid_size();
        quote.ask = updated.best_ask();
        quote.ask_size = updated.best_ask_size();
        quote.ts_exchange = static_cast<uint64_t>(event_time_us) * params::timing::NS_PER_US;
        quote.ts_local = tsc_cycles();
        state_.cb_quote(&quote, state_.cb_quote_user);
    }

    return true;
}

bool BinanceSbeAdapter::apply_buffered_diffs(size_t instrument_id, uint64_t snapshot_update_id) {
    if (instrument_id >= book_sync_.size()) return true;
    auto& sync = book_sync_[instrument_id];
    auto& ring = sync.buffered;
    if (diff_ring_empty(ring)) return true;

    for (;;) {
        auto* meta = diff_ring_front(ring);
        if (!meta || meta->last_id > snapshot_update_id) break;
        diff_ring_pop_front(ring);
    }

    if (diff_ring_empty(ring)) return true;

    const auto* first = diff_ring_front(ring);
    if (!first || !(first->first_id <= snapshot_update_id + 1 &&
                    first->last_id >= snapshot_update_id + 1)) {
        diff_ring_clear(ring);
        sync.ready = false;
        sync.last_update_id = 0;
        ++md_stats_.gap;
        ++md_stats_.resync;
        const auto* entry = state_.sym_cache.get(instrument_id);
        const char* sym = entry ? entry->venue_sym : "*";
        log_warn("binance", "md_gap",
                 "gap_count=%llu resync_count=%llu reason=depth_sync_gap symbol=%s snapshot_id=%llu first_id=%llu last_id=%llu",
                 static_cast<unsigned long long>(md_stats_.gap),
                 static_cast<unsigned long long>(md_stats_.resync),
                 sym,
                 static_cast<unsigned long long>(snapshot_update_id),
                 static_cast<unsigned long long>(first ? first->first_id : 0),
                 static_cast<unsigned long long>(first ? first->last_id : 0));
        request_book_resync("depth_sync_gap", entry ? entry->venue_sym : nullptr);
        return false;
    }

    size_t applied = 0;
    while (!diff_ring_empty(ring)) {
        std::string_view payload = diff_ring_front_payload(ring);
        diff_ring_pop_front(ring);
        if (!process_depth_diff(payload, false)) {
            diff_ring_clear(ring);
            return false;
        }
        ++applied;
    }

    if (applied > 0) {
        const auto* entry = state_.sym_cache.get(instrument_id);
        const char* sym = entry ? entry->venue_sym : "*";
        log_warn("binance", "diff_applied",
                 "count=%llu applied=%zu symbol=%s",
                 static_cast<unsigned long long>(md_stats_.diff_applied),
                 applied, sym);
    }

    return true;
}

void BinanceSbeAdapter::handle_trades(std::string_view msg) {
    if (!state_.cb_trade) return;

    SbeCursor cur(msg);
    SbeHeader hdr;
    if (!read_header(cur, hdr)) return;
    if (hdr.template_id != binance::kSbeTemplateTrades) return;

    int64_t event_time_us = 0;
    int64_t transact_time_us = 0;
    int8_t price_exp = 0;
    int8_t qty_exp = 0;
    if (!cur.read_i64(event_time_us)) return;
    if (!cur.read_i64(transact_time_us)) return;
    if (!cur.read_i8(price_exp)) return;
    if (!cur.read_i8(qty_exp)) return;
    if (!skip_fixed_padding(cur, hdr, kFixedLenTrades, "trades")) return;
    const double price_mul = scale_multiplier(price_exp);
    const double qty_mul = scale_multiplier(qty_exp);

    uint16_t group_block = 0;
    uint32_t group_count = 0;
    const uint8_t* trades_ptr = nullptr;
    if (!read_group32(cur, group_block, group_count, trades_ptr)) return;

    std::string_view symbol;
    if (!read_var_string8(cur, symbol)) return;

    const auto* entry = lookup_symbol(symbol);

    const uint8_t* ptr = trades_ptr;
    for (uint32_t i = 0; i < group_count; ++i) {
        if (group_block < 25) break;
        const int64_t trade_id = static_cast<int64_t>(read_u64_le(ptr));
        const int64_t price_m = static_cast<int64_t>(read_u64_le(ptr + 8));
        const int64_t qty_m = static_cast<int64_t>(read_u64_le(ptr + 16));
        const uint8_t maker_flag = ptr[24];

        venue_trade_t trade{};
        init_trade(trade, symbol, entry);
        trade.price = static_cast<double>(price_m) * price_mul;
        trade.size = static_cast<double>(qty_m) * qty_mul;
        trade.is_buy = maker_flag ? 0 : 1;
        const uint64_t ts_us = transact_time_us > 0
            ? static_cast<uint64_t>(transact_time_us)
            : static_cast<uint64_t>(event_time_us);
        trade.ts_exchange = ts_us * params::timing::NS_PER_US;
        trade.ts_local = tsc_cycles();
        auto* out = trade.trade_id;
        auto* out_end = trade.trade_id + sizeof(trade.trade_id);
        auto conv = std::to_chars(out, out_end - 1, static_cast<long long>(trade_id));
        if (conv.ec == std::errc()) {
            *conv.ptr = '\0';
        } else if (out_end > out) {
            out[0] = '\0';
        }
        state_.cb_trade(&trade, state_.cb_trade_user);

        ptr += group_block;
    }
}

void BinanceSbeAdapter::handle_best_bid_ask(std::string_view msg) {
    if (!state_.cb_quote) return;

    SbeCursor cur(msg);
    SbeHeader hdr;
    if (!read_header(cur, hdr)) return;
    if (hdr.template_id != binance::kSbeTemplateBestBidAsk) return;

    int64_t event_time_us = 0;
    int64_t book_update_id = 0;
    int8_t price_exp = 0;
    int8_t qty_exp = 0;
    int64_t bid_price_m = 0;
    int64_t bid_qty_m = 0;
    int64_t ask_price_m = 0;
    int64_t ask_qty_m = 0;

    if (!cur.read_i64(event_time_us)) return;
    if (!cur.read_i64(book_update_id)) return;
    (void)book_update_id;
    if (!cur.read_i8(price_exp)) return;
    if (!cur.read_i8(qty_exp)) return;
    if (!cur.read_i64(bid_price_m)) return;
    if (!cur.read_i64(bid_qty_m)) return;
    if (!cur.read_i64(ask_price_m)) return;
    if (!cur.read_i64(ask_qty_m)) return;
    if (!skip_fixed_padding(cur, hdr, kFixedLenBestBidAsk, "best_bid_ask")) return;
    const double price_mul = scale_multiplier(price_exp);
    const double qty_mul = scale_multiplier(qty_exp);

    std::string_view symbol;
    if (!read_var_string8(cur, symbol)) return;

    const auto* entry = lookup_symbol(symbol);
    venue_quote_t quote{};
    init_quote(quote, symbol, entry);
    quote.source = VENUE_QUOTE_SOURCE_WS;
    quote.bid = static_cast<double>(bid_price_m) * price_mul;
    quote.bid_size = static_cast<double>(bid_qty_m) * qty_mul;
    quote.ask = static_cast<double>(ask_price_m) * price_mul;
    quote.ask_size = static_cast<double>(ask_qty_m) * qty_mul;
    quote.ts_exchange = static_cast<uint64_t>(event_time_us) * params::timing::NS_PER_US;
    quote.ts_local = tsc_cycles();
    state_.cb_quote(&quote, state_.cb_quote_user);
}

} // namespace adapter

// =============================================================================
// C Factory
// =============================================================================

venue_stream_t* binance_sbe_stream_create(const venue_config_t* cfg) {
    using namespace adapter;

    auto* stream = create_adapter_stream<BinanceSbeAdapter>(cfg, "binance");
    WIRE_ADAPTER_INTERFACE(stream, BinanceSbeAdapter, binance_sbe);
    return stream;
}
