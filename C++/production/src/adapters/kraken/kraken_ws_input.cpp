#include "kraken_ws_input.h"
#include "kraken_adapter.h"
#include "parsing/fast_parser.h"
#include "parsing/fast_format.h"
#include "utils/logger.h"
#include "utils/timer.h"

#include <atomic>
#include <array>
#include <cstdlib>
#include <cstring>
#include <simdjson.h>

using namespace simdjson;

namespace adapter {

namespace {

std::atomic<uint64_t> g_resync_count{0};
std::atomic<uint64_t> g_checksum_ok{0};
std::atomic<uint64_t> g_checksum_fail{0};
std::atomic<uint64_t> g_checksum_seen{0};
std::atomic<uint32_t> g_trunc_depth{0};
std::atomic<int> g_checksum_mode{-1};

void log_subscription_status(dom::element& doc) {
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        std::string_view status_sv;
        std::string_view pair_sv;
        std::string_view name_sv;
        std::string_view error_sv;

        auto status = doc["status"];
        if (!status.error() && status.is_string()) {
            status_sv = status.get_string().value();
        }
        auto pair = doc["pair"];
        if (!pair.error() && pair.is_string()) {
            pair_sv = pair.get_string().value();
        }
        auto sub = doc["subscription"];
        if (!sub.error() && sub.is_object()) {
            auto name = sub["name"];
            if (!name.error() && name.is_string()) {
                name_sv = name.get_string().value();
            }
        }
        auto err = doc["errorMessage"];
        if (!err.error() && err.is_string()) {
            error_sv = err.get_string().value();
        }

        if (status_sv == "subscribed") {
            log_event("kraken", "sub_ack", "name=%.*s pair=%.*s",
                      (int)name_sv.size(), name_sv.data(),
                      (int)pair_sv.size(), pair_sv.data());
        } else if (status_sv == "error") {
            log_event("kraken", "sub_error", "msg=%.*s name=%.*s pair=%.*s",
                      (int)error_sv.size(), error_sv.data(),
                      (int)name_sv.size(), name_sv.data(),
                      (int)pair_sv.size(), pair_sv.data());
        } else if (!status_sv.empty()) {
            log_event("kraken", "sub_status", "status=%.*s name=%.*s pair=%.*s",
                      (int)status_sv.size(), status_sv.data(),
                      (int)name_sv.size(), name_sv.data(),
                      (int)pair_sv.size(), pair_sv.data());
        }
    } else {
        (void)doc;
    }
}

constexpr size_t kChecksumLevels = 10;
constexpr uint32_t kChecksumStride = 32;
constexpr uint64_t kChecksumMinNs = 50ULL * params::timing::NS_PER_MS;
constexpr int kBookDebugFrames = 3;

static bool checksum_debug_enabled();

static std::string truncate_one_line(std::string_view s, size_t max_len) {
    if (s.size() <= max_len) return std::string(s);
    std::string out(s.substr(0, max_len));
    for (char& c : out) {
        if (c == '\n' || c == '\r') c = ' ';
    }
    return out;
}

static bool kraken_book_debug_enabled() {
    const char* env = std::getenv("KRAKEN_BOOK_DEBUG");
    if (env && *env && std::strcmp(env, "0") != 0) return true;
    env = std::getenv("KRAKEN_CHECKSUM_DEBUG");
    return env && *env && std::strcmp(env, "0") != 0;
}

static int& kraken_book_debug_left() {
    static thread_local int left = -1;
    if (left < 0) {
        left = kraken_book_debug_enabled() ? kBookDebugFrames : 0;
    }
    return left;
}

static const std::array<uint32_t, 256>& crc32_table() {
    static const std::array<uint32_t, 256> table = [] {
        std::array<uint32_t, 256> t{};
        for (uint32_t i = 0; i < t.size(); ++i) {
            uint32_t c = i;
            for (int j = 0; j < 8; ++j) {
                c = (c & 1U) ? (0xEDB88320U ^ (c >> 1)) : (c >> 1);
            }
            t[i] = c;
        }
        return t;
    }();
    return table;
}

static uint32_t crc32_update(uint32_t crc, const char* data, size_t len) {
    const auto& table = crc32_table();
    for (size_t i = 0; i < len; ++i) {
        uint8_t idx = static_cast<uint8_t>((crc ^ static_cast<uint8_t>(data[i])) & 0xFF);
        crc = table[idx] ^ (crc >> 8);
    }
    return crc;
}

static bool kraken_digits_no_decimal(std::string_view in, char* out, uint8_t& out_len,
                                     uint8_t& trim_all, uint8_t& trim_int) {
    size_t pos = 0;
    size_t int_len = 0;
    size_t int_leading_zeros = 0;
    bool seen_decimal = false;
    bool int_has_nonzero = false;
    bool int_leading_phase = true;

    for (char c : in) {
        if (c == '.') {
            seen_decimal = true;
            continue;
        }
        if (c < '0' || c > '9') return false;
        if (pos >= KRAKEN_CHECKSUM_STR_MAX) return false;
        if (!seen_decimal) {
            ++int_len;
            if (int_leading_phase) {
                if (c == '0') {
                    ++int_leading_zeros;
                } else {
                    int_leading_phase = false;
                    int_has_nonzero = true;
                }
            }
        }
        out[pos++] = c;
    }
    if (pos == 0) {
        out[0] = '0';
        out_len = 1;
        trim_all = 0;
        trim_int = 0;
        return true;
    }
    size_t start = 0;
    while (start < pos && out[start] == '0') {
        ++start;
    }
    if (start == pos) {
        trim_all = static_cast<uint8_t>(pos - 1);
    } else {
        trim_all = static_cast<uint8_t>(start);
    }

    if (int_len == 0) {
        trim_int = 0;
    } else if (int_has_nonzero) {
        trim_int = static_cast<uint8_t>(int_leading_zeros);
    } else {
        trim_int = static_cast<uint8_t>(int_len);
    }

    out_len = static_cast<uint8_t>(pos);
    return true;
}

static bool parse_number_elem(dom::element elem, double& out, std::string_view* out_sv, bool is_price) {
    if (elem.is_string()) {
        std::string_view sv = elem.get_string().value();
        if (!fast_parse::parse_double(sv, out)) return false;
        if (out_sv) *out_sv = sv;
        return true;
    }
    if (elem.is_double()) {
        out = elem.get_double().value();
        if (out_sv) *out_sv = is_price ? fast_fmt::price(out) : fast_fmt::qty(out);
        return true;
    }
    if (elem.is_int64()) {
        int64_t v = elem.get_int64().value();
        out = static_cast<double>(v);
        if (out_sv) *out_sv = fast_fmt::i64(v);
        return true;
    }
    if (elem.is_uint64()) {
        uint64_t v = elem.get_uint64().value();
        out = static_cast<double>(v);
        if (out_sv) *out_sv = fast_fmt::u64(v);
        return true;
    }
    return false;
}

static bool parse_level(dom::element lvl, double& px, double& qty,
                        std::string_view* px_sv, std::string_view* qty_sv) {
    if (!lvl.is_array()) return false;
    dom::array level_arr = lvl.get_array().value();
    if (level_arr.size() < 2) return false;
    dom::element px_elem = level_arr.at(0);
    dom::element qty_elem = level_arr.at(1);
    std::string_view px_tmp;
    std::string_view qty_tmp;
    if (!parse_number_elem(px_elem, px, px_sv ? &px_tmp : nullptr, true)) return false;
    if (!parse_number_elem(qty_elem, qty, qty_sv ? &qty_tmp : nullptr, false)) return false;
    if (px_sv) *px_sv = px_tmp;
    if (qty_sv) *qty_sv = qty_tmp;
    return true;
}

static uint32_t checksum_lower_bound_bid(const KrakenChecksumSide& side, double price) {
    uint32_t lo = 0;
    uint32_t hi = side.count;
    while (lo < hi) {
        uint32_t mid = lo + ((hi - lo) >> 1);
        if (side.levels[mid].price > price) {
            lo = mid + 1;
        } else {
            hi = mid;
        }
    }
    return lo;
}

static uint32_t checksum_lower_bound_ask(const KrakenChecksumSide& side, double price) {
    uint32_t lo = 0;
    uint32_t hi = side.count;
    while (lo < hi) {
        uint32_t mid = lo + ((hi - lo) >> 1);
        if (side.levels[mid].price < price) {
            lo = mid + 1;
        } else {
            hi = mid;
        }
    }
    return lo;
}

static void checksum_erase(KrakenChecksumSide& side, double price) {
    for (uint32_t i = 0; i < side.count; ++i) {
        if (side.levels[i].price == price) {
            if (i + 1 < side.count) {
                std::memmove(&side.levels[i], &side.levels[i + 1],
                             (side.count - i - 1) * sizeof(KrakenChecksumLevel));
            }
            --side.count;
            return;
        }
    }
}

static bool checksum_fill_level(KrakenChecksumLevel& lvl,
                                std::string_view price_sv,
                                std::string_view qty_sv) {
    uint8_t price_len = 0;
    uint8_t qty_len = 0;
    uint8_t price_trim_all = 0;
    uint8_t price_trim_int = 0;
    uint8_t qty_trim_all = 0;
    uint8_t qty_trim_int = 0;
    if (!kraken_digits_no_decimal(price_sv, lvl.price_digits, price_len,
                                  price_trim_all, price_trim_int)) {
        return false;
    }
    if (!kraken_digits_no_decimal(qty_sv, lvl.qty_digits, qty_len,
                                  qty_trim_all, qty_trim_int)) {
        return false;
    }
    lvl.price_len = price_len;
    lvl.qty_len = qty_len;
    lvl.price_trim_all = price_trim_all;
    lvl.price_trim_int = price_trim_int;
    lvl.qty_trim_all = qty_trim_all;
    lvl.qty_trim_int = qty_trim_int;
    return true;
}

static bool checksum_side_set_bid(KrakenChecksumSide& side, double price, double qty,
                                  std::string_view price_sv, std::string_view qty_sv) {
    if (qty <= 0.0) {
        checksum_erase(side, price);
        return true;
    }
    KrakenChecksumLevel lvl{};
    lvl.price = price;
    lvl.qty = qty;
    if (!checksum_fill_level(lvl, price_sv, qty_sv)) return false;
    uint32_t pos = checksum_lower_bound_bid(side, price);
    if (pos < side.count && side.levels[pos].price == price) {
        side.levels[pos] = lvl;
        return true;
    }
    if (side.count < params::buffers::ORDERBOOK_CAPACITY) {
        if (pos < side.count) {
            std::memmove(&side.levels[pos + 1], &side.levels[pos],
                         (side.count - pos) * sizeof(KrakenChecksumLevel));
        }
        side.levels[pos] = lvl;
        ++side.count;
        return true;
    }
    if (pos < side.count) {
        if (pos < side.count - 1) {
            std::memmove(&side.levels[pos + 1], &side.levels[pos],
                         (side.count - pos - 1) * sizeof(KrakenChecksumLevel));
        }
        side.levels[pos] = lvl;
    }
    return true;
}

static bool checksum_side_set_ask(KrakenChecksumSide& side, double price, double qty,
                                  std::string_view price_sv, std::string_view qty_sv) {
    if (qty <= 0.0) {
        checksum_erase(side, price);
        return true;
    }
    KrakenChecksumLevel lvl{};
    lvl.price = price;
    lvl.qty = qty;
    if (!checksum_fill_level(lvl, price_sv, qty_sv)) return false;
    uint32_t pos = checksum_lower_bound_ask(side, price);
    if (pos < side.count && side.levels[pos].price == price) {
        side.levels[pos] = lvl;
        return true;
    }
    if (side.count < params::buffers::ORDERBOOK_CAPACITY) {
        if (pos < side.count) {
            std::memmove(&side.levels[pos + 1], &side.levels[pos],
                         (side.count - pos) * sizeof(KrakenChecksumLevel));
        }
        side.levels[pos] = lvl;
        ++side.count;
        return true;
    }
    if (pos < side.count) {
        if (pos < side.count - 1) {
            std::memmove(&side.levels[pos + 1], &side.levels[pos],
                         (side.count - pos - 1) * sizeof(KrakenChecksumLevel));
        }
        side.levels[pos] = lvl;
    }
    return true;
}

static void checksum_book_clear(KrakenChecksumBook& book) {
    book.bids.count = 0;
    book.asks.count = 0;
    book.have_snapshot = false;
    book.checksum_verified = false;
    book.publish_snapshot = false;
    book.updates_since_checksum = 0;
    book.last_checksum_cycles = 0;
}

static bool checksum_should_run(KrakenChecksumBook& book, uint64_t now_cycles) {
    if (checksum_debug_enabled()) {
        return true;
    }
    uint32_t next = book.updates_since_checksum + 1;
    bool time_due = (book.last_checksum_cycles == 0);
    if (!time_due && now_cycles > book.last_checksum_cycles) {
        uint64_t elapsed_ns = tsc_to_ns(now_cycles - book.last_checksum_cycles);
        time_due = elapsed_ns >= kChecksumMinNs;
    }
    bool due = (next >= kChecksumStride) || time_due;
    book.updates_since_checksum = due ? 0 : next;
    if (due) {
        book.last_checksum_cycles = now_cycles;
    }
    return due;
}

static bool checksum_compute_mode(const KrakenChecksumBook& book, uint32_t* out, int mode) {
    if (!out) return false;
    if (book.bids.count < kChecksumLevels || book.asks.count < kChecksumLevels) return false;
    uint32_t crc = 0xFFFFFFFFu;
    for (size_t i = 0; i < kChecksumLevels; ++i) {
        const auto& lvl = book.asks.levels[i];
        size_t price_off = 0;
        size_t qty_off = 0;
        if (mode == 0) {
            price_off = lvl.price_trim_all;
            qty_off = lvl.qty_trim_all;
        } else if (mode == 2) {
            price_off = lvl.price_trim_int;
            qty_off = lvl.qty_trim_int;
        }
        size_t price_len = lvl.price_len > price_off ? static_cast<size_t>(lvl.price_len - price_off) : 0;
        size_t qty_len = lvl.qty_len > qty_off ? static_cast<size_t>(lvl.qty_len - qty_off) : 0;
        if (price_len == 0 || qty_len == 0) return false;
        crc = crc32_update(crc, lvl.price_digits + price_off, price_len);
        crc = crc32_update(crc, lvl.qty_digits + qty_off, qty_len);
    }
    for (size_t i = 0; i < kChecksumLevels; ++i) {
        const auto& lvl = book.bids.levels[i];
        size_t price_off = 0;
        size_t qty_off = 0;
        if (mode == 0) {
            price_off = lvl.price_trim_all;
            qty_off = lvl.qty_trim_all;
        } else if (mode == 2) {
            price_off = lvl.price_trim_int;
            qty_off = lvl.qty_trim_int;
        }
        size_t price_len = lvl.price_len > price_off ? static_cast<size_t>(lvl.price_len - price_off) : 0;
        size_t qty_len = lvl.qty_len > qty_off ? static_cast<size_t>(lvl.qty_len - qty_off) : 0;
        if (price_len == 0 || qty_len == 0) return false;
        crc = crc32_update(crc, lvl.price_digits + price_off, price_len);
        crc = crc32_update(crc, lvl.qty_digits + qty_off, qty_len);
    }
    *out = crc ^ 0xFFFFFFFFu;
    return true;
}

static bool parse_checksum_field(dom::object& data, uint32_t* out, bool* present) {
    auto elem_res = data["checksum"];
    if (elem_res.error()) {
        elem_res = data["c"];
        if (elem_res.error()) {
            if (present) *present = false;
            return false;
        }
    }
    if (present) *present = true;
    dom::element elem = elem_res.value();
    uint64_t val = 0;
    if (elem.is_uint64()) {
        val = elem.get_uint64().value();
    } else if (elem.is_int64()) {
        int64_t v = elem.get_int64().value();
        if (v < 0) return false;
        val = static_cast<uint64_t>(v);
    } else if (elem.is_string()) {
        std::string_view sv = elem.get_string().value();
        if (!fast_parse::parse_uint64(sv, val)) return false;
    } else {
        return false;
    }
    if (val > 0xFFFFFFFFULL) return false;
    if (out) *out = static_cast<uint32_t>(val);
    return true;
}

static bool checksum_debug_enabled() {
    const char* env = std::getenv("KRAKEN_CHECKSUM_DEBUG");
    return env && *env && std::strcmp(env, "0") != 0;
}

static int& checksum_debug_left() {
    static thread_local int left = -1;
    if (left < 0) {
        left = checksum_debug_enabled() ? 1 : 0;
    }
    return left;
}

static void checksum_append_levels(std::string& out, const KrakenChecksumSide& side, size_t levels, int mode) {
    size_t limit = std::min(levels, static_cast<size_t>(side.count));
    for (size_t i = 0; i < limit; ++i) {
        const auto& lvl = side.levels[i];
        size_t price_off = 0;
        size_t qty_off = 0;
        if (mode == 0) {
            price_off = lvl.price_trim_all;
            qty_off = lvl.qty_trim_all;
        } else if (mode == 2) {
            price_off = lvl.price_trim_int;
            qty_off = lvl.qty_trim_int;
        }
        size_t price_len = lvl.price_len > price_off ? static_cast<size_t>(lvl.price_len - price_off) : 0;
        size_t qty_len = lvl.qty_len > qty_off ? static_cast<size_t>(lvl.qty_len - qty_off) : 0;
        out.append(lvl.price_digits + price_off, price_len);
        out.append(lvl.qty_digits + qty_off, qty_len);
    }
}

static void checksum_append_levels_debug(std::string& out, const KrakenChecksumSide& side, size_t levels) {
    size_t limit = std::min(levels, static_cast<size_t>(side.count));
    out.push_back('[');
    for (size_t i = 0; i < limit; ++i) {
        if (i) out.append(",");
        const auto& lvl = side.levels[i];
        out.append(lvl.price_digits, lvl.price_len);
        out.push_back(':');
        out.append(lvl.qty_digits, lvl.qty_len);
    }
    out.push_back(']');
}

} // namespace

uint64_t KrakenWsIn::resync_count() {
    return g_resync_count.load(std::memory_order_relaxed);
}

uint64_t KrakenWsIn::checksum_ok() {
    return g_checksum_ok.load(std::memory_order_relaxed);
}

uint64_t KrakenWsIn::checksum_fail() {
    return g_checksum_fail.load(std::memory_order_relaxed);
}

uint64_t KrakenWsIn::checksum_seen() {
    return g_checksum_seen.load(std::memory_order_relaxed);
}

uint32_t KrakenWsIn::truncation_depth() {
    return g_trunc_depth.load(std::memory_order_relaxed);
}

void KrakenWsIn::handle_event(KrakenAdapter& /*adapter*/, dom::element& doc) {
    std::string_view event_sv;
    auto event = doc["event"];
    if (!event.error() && event.is_string()) {
        event_sv = event.get_string().value();
    }

    if (event_sv == "subscriptionStatus") {
        log_subscription_status(doc);
        return;
    }
    if (event_sv == "heartbeat") {
        return;
    }
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        if (!event_sv.empty()) {
            log_event("kraken", "event", "type=%.*s",
                      (int)event_sv.size(), event_sv.data());
        }
    }
}

void KrakenWsIn::handle_message(KrakenAdapter& adapter, std::string_view msg) {
    adapter.record_activity();
    const uint64_t now_cycles = tsc_cycles();
    if constexpr (params::apps::ENABLE_HOT_LOGGING) {
        TRACE_ONCE("ws_handle_message", "adapter=kraken");
    }

    adapter.emit_ws_message(msg);

    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    auto parse_result = parser.parse(buf, msg.size());
    if (parse_result.error()) [[unlikely]] return;
    doc = parse_result.value();

    if (doc.is_object()) [[unlikely]] {
        KrakenWsIn::handle_event(adapter, doc);
        return;
    }

    if (!doc.is_array()) [[unlikely]] return;
    dom::array arr = doc.get_array().value();

    const size_t arr_size = arr.size();
    if (arr_size < 3) [[unlikely]] return;

    dom::element last_elem = arr.at(arr_size - 1);
    if (!last_elem.is_string()) [[unlikely]] return;
    std::string_view pair_sv = last_elem.get_string().value();
    if (pair_sv.empty()) [[unlikely]] return;

    dom::element channel_elem = arr.at(arr_size - 2);
    std::string_view channel_sv;
    if (channel_elem.is_string()) [[likely]] {
        channel_sv = channel_elem.get_string().value();
    }

    const auto* entry = adapter.state_.sym_cache.lookup(pair_sv);
    // HOT PATH: Use string_view directly (transparent hash lookup, no allocation)

    if (channel_sv == "ticker" && adapter.state_.cb_quote) [[likely]] {
        dom::element data_elem = arr.at(1);
        if (!data_elem.is_object()) [[unlikely]] return;
        dom::object data = data_elem.get_object().value();

        venue_quote_t quote{};
        adapter.init_quote(quote, pair_sv, entry);
        quote.source = VENUE_QUOTE_SOURCE_WS;

        auto b_result = data["b"];
        if (!b_result.error() && b_result.is_array()) [[likely]] {
            auto b_arr = b_result.get_array().value();
            auto it = b_arr.begin();
            if (it != b_arr.end()) [[likely]] {
                if ((*it).is_string()) [[likely]] {
                    fast_parse::parse_double((*it).get_string().value(), quote.bid);
                } else if ((*it).is_double()) {
                    quote.bid = (*it).get_double().value();
                }
                ++it;
                ++it;
                if (it != b_arr.end()) [[likely]] {
                    if ((*it).is_string()) [[likely]] {
                        fast_parse::parse_double((*it).get_string().value(), quote.bid_size);
                    } else if ((*it).is_double()) {
                        quote.bid_size = (*it).get_double().value();
                    }
                }
            }
        }

        auto a_result = data["a"];
        if (!a_result.error() && a_result.is_array()) [[likely]] {
            auto a_arr = a_result.get_array().value();
            auto it = a_arr.begin();
            if (it != a_arr.end()) [[likely]] {
                if ((*it).is_string()) [[likely]] {
                    fast_parse::parse_double((*it).get_string().value(), quote.ask);
                } else if ((*it).is_double()) {
                    quote.ask = (*it).get_double().value();
                }
                ++it;
                ++it;
                if (it != a_arr.end()) [[likely]] {
                    if ((*it).is_string()) [[likely]] {
                        fast_parse::parse_double((*it).get_string().value(), quote.ask_size);
                    } else if ((*it).is_double()) {
                        quote.ask_size = (*it).get_double().value();
                    }
                }
            }
        }

        if (quote.bid <= 0.0 || quote.ask <= 0.0) return;
        quote.ts_local_cycles = now_cycles;
        adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        return;
    }

    if (channel_sv == "trade" && adapter.state_.cb_trade) [[likely]] {
        dom::element data_elem = arr.at(1);
        if (!data_elem.is_array()) [[unlikely]] return;

        for (auto trade_arr : data_elem.get_array().value()) {
            if (!trade_arr.is_array()) [[unlikely]] continue;
            auto fields = trade_arr.get_array().value();
            if (fields.size() < 4) [[unlikely]] continue;

            venue_trade_t trade{};
            adapter.init_trade(trade, pair_sv, entry);

            auto it = fields.begin();
            if ((*it).is_string()) fast_parse::parse_double((*it).get_string().value(), trade.price);
            ++it;
            if ((*it).is_string()) fast_parse::parse_double((*it).get_string().value(), trade.size);
            ++it;
            ++it;
            if ((*it).is_string()) {
                std::string_view side = (*it).get_string().value();
                trade.is_buy = (side == "b") ? 1 : 0;
            }

            trade.ts_local_cycles = now_cycles;
            adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
        }
        return;
    }

    if (channel_sv.size() >= 4 && channel_sv.substr(0, 4) == "book") {
        venue_quote_t quote{};
        venue_depth_t depth{};
        bool emit_quote = false;
        bool emit_depth = false;
        bool need_resync = false;
        bool checksum_present = false;
        bool checksum_parsed = false;
        uint32_t checksum_val = 0;
        bool saw_snapshot = false;
        bool saw_update = false;

        int dbg_idx = 0;
        bool dbg_book = false;
        std::string dbg_payload;
        int& dbg_left = kraken_book_debug_left();
        if (dbg_left > 0) {
            dbg_idx = kBookDebugFrames - dbg_left + 1;
            dbg_payload = truncate_one_line(msg, 200);
            dbg_book = true;
            --dbg_left;
        }

        // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
        hft::HftOrderBook* book_ptr = nullptr;
        if (entry) [[likely]] {
            book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
        }
        if (!book_ptr) [[unlikely]] {
            return;
        }
        auto& book = *book_ptr;
        KrakenChecksumBook* cbook = nullptr;
        if (entry && entry->instrument_id >= 0 &&
            static_cast<size_t>(entry->instrument_id) < adapter.checksum_books_.size()) {
            cbook = &adapter.checksum_books_[static_cast<size_t>(entry->instrument_id)];
        }

        size_t max_levels = static_cast<size_t>(adapter.depth_levels_);
        if (max_levels > params::buffers::ORDERBOOK_CAPACITY) {
            max_levels = params::buffers::ORDERBOOK_CAPACITY;
        }
        if (g_trunc_depth.load(std::memory_order_relaxed) == 0) {
            g_trunc_depth.store(static_cast<uint32_t>(max_levels), std::memory_order_relaxed);
        }

        {

            // Check if we need snapshot before modifying
            const auto& front = book.front();
            bool was_ready = front.ready;

            auto& back = book.begin_write();

            auto fill_side = [max_levels](dom::array arr,
                                          hft::ob::ScratchSide& side,
                                          KrakenChecksumSide* cside,
                                          bool is_bid,
                                          bool cap_levels,
                                          bool skip_zero) -> bool {
                for (dom::element lvl : arr) {
                    if (cap_levels && side.count >= max_levels) break;
                    double px = 0.0, qty = 0.0;
                    std::string_view px_sv;
                    std::string_view qty_sv;
                    if (!parse_level(lvl, px, qty,
                                     cside ? &px_sv : nullptr,
                                     cside ? &qty_sv : nullptr)) {
                        return false;
                    }
                    if (skip_zero && qty <= 0.0) continue;
                    if (!side.push(px, qty)) {
                        return false;
                    }
                    if (cside) {
                        bool ok = is_bid
                            ? checksum_side_set_bid(*cside, px, qty, px_sv, qty_sv)
                            : checksum_side_set_ask(*cside, px, qty, px_sv, qty_sv);
                        if (!ok) return false;
                    }
                }
                return true;
            };

            for (size_t i = 1; i < arr_size - 2; ++i) {
                dom::element data_elem = arr.at(i);
                if (!data_elem.is_object()) [[unlikely]] continue;
                dom::object data = data_elem.get_object().value();

                bool checksum_field = false;
                uint32_t parsed_checksum = 0;
                bool parsed_ok = parse_checksum_field(data, &parsed_checksum, &checksum_field);
                if (checksum_field) {
                    checksum_present = true;
                    checksum_parsed = parsed_ok;
                    if (parsed_ok) {
                        checksum_val = parsed_checksum;
                    }
                }

                auto as_result = data["as"];
                auto bs_result = data["bs"];
                if (!as_result.error() || !bs_result.error()) [[unlikely]] {
                    hft::ob::ScratchBook snap;
                    snap.reset();
                    if (!as_result.error() && as_result.is_array()) {
                        if (cbook) {
                            checksum_book_clear(*cbook);
                            cbook->have_snapshot = true;
                        }
                        if (!fill_side(as_result.get_array().value(), snap.asks,
                                       cbook ? &cbook->asks : nullptr,
                                       false, true, true)) {
                            need_resync = true;
                            break;
                        }
                    }
                    if (!bs_result.error() && bs_result.is_array()) {
                        if (cbook && !cbook->have_snapshot) {
                            checksum_book_clear(*cbook);
                            cbook->have_snapshot = true;
                        }
                        if (!fill_side(bs_result.get_array().value(), snap.bids,
                                       cbook ? &cbook->bids : nullptr,
                                       true, true, true)) {
                            need_resync = true;
                            break;
                        }
                    }
                    back.clear();
                    back.apply_snapshot(snap);
                    back.ready = (snap.bids.count > 0 && snap.asks.count > 0);
                    saw_snapshot = true;
                }

                auto a_result = data["a"];
                if (!a_result.error() && a_result.is_array()) [[likely]] {
                    hft::ob::ScratchBook delta;
                    delta.reset();
                    if (!fill_side(a_result.get_array().value(), delta.asks,
                                   cbook ? &cbook->asks : nullptr,
                                   false, false, false)) {
                        need_resync = true;
                        break;
                    }
                    back.apply_delta(delta);
                    saw_update = true;
                }
                auto b_result = data["b"];
                if (!b_result.error() && b_result.is_array()) [[likely]] {
                    hft::ob::ScratchBook delta;
                    delta.reset();
                    if (!fill_side(b_result.get_array().value(), delta.bids,
                                   cbook ? &cbook->bids : nullptr,
                                   true, false, false)) {
                        need_resync = true;
                        break;
                    }
                    back.apply_delta(delta);
                    saw_update = true;
                }
            }

            if (checksum_present && !checksum_parsed) {
                need_resync = true;
            }

            if (back.bids.count > max_levels) back.bids.count = static_cast<uint32_t>(max_levels);
            if (back.asks.count > max_levels) back.asks.count = static_cast<uint32_t>(max_levels);
            if (cbook) {
                if (cbook->bids.count > max_levels) {
                    cbook->bids.count = static_cast<uint32_t>(max_levels);
                }
                if (cbook->asks.count > max_levels) {
                    cbook->asks.count = static_cast<uint32_t>(max_levels);
                }
            }

            if (saw_update && !was_ready && !saw_snapshot) {
                back.clear();
                back.ready = false;
                back.update_id = 0;
                if (cbook) {
                    checksum_book_clear(*cbook);
                }
                book.end_write();
                return;
            }
            if (back.ready && !CommonState::validate_book(back)) {
                need_resync = true;
            }
            if (!need_resync && checksum_present && cbook &&
                cbook->bids.count >= kChecksumLevels &&
                cbook->asks.count >= kChecksumLevels) {
                if (checksum_should_run(*cbook, now_cycles)) {
                    uint32_t computed = 0;
                    uint32_t trim_val = 0;
                    uint32_t raw_val = 0;
                    uint32_t int_val = 0;
                    bool ok = false;
                    int mode = g_checksum_mode.load(std::memory_order_relaxed);
                    if (checksum_parsed) {
                        if (mode < 0) {
                            bool ok_trim = checksum_compute_mode(*cbook, &trim_val, 0) &&
                                           trim_val == checksum_val;
                            bool ok_raw = checksum_compute_mode(*cbook, &raw_val, 1) &&
                                          raw_val == checksum_val;
                            bool ok_int = checksum_compute_mode(*cbook, &int_val, 2) &&
                                          int_val == checksum_val;
                            if (ok_trim || ok_raw) {
                                mode = ok_trim ? 0 : 1;
                                g_checksum_mode.store(mode, std::memory_order_relaxed);
                                computed = ok_trim ? trim_val : raw_val;
                                ok = true;
                                if (checksum_debug_enabled()) {
                                    std::fprintf(stderr,
                                                 "[kraken-checksum-debug] mode=%s\n",
                                                 mode == 0 ? "trim" : "raw");
                                }
                            } else if (ok_int) {
                                mode = 2;
                                g_checksum_mode.store(mode, std::memory_order_relaxed);
                                computed = int_val;
                                ok = true;
                                if (checksum_debug_enabled()) {
                                    std::fprintf(stderr,
                                                 "[kraken-checksum-debug] mode=trim_int\n");
                                }
                            }
                        } else {
                            ok = checksum_compute_mode(*cbook, &computed, mode) &&
                                 computed == checksum_val;
                        }
                    }
                    if (!ok) {
                        int& dbg_left = checksum_debug_left();
                        if (dbg_left > 0) {
                            if (checksum_parsed) {
                                checksum_compute_mode(*cbook, &trim_val, 0);
                                checksum_compute_mode(*cbook, &raw_val, 1);
                                checksum_compute_mode(*cbook, &int_val, 2);
                                if (mode >= 0) {
                                    checksum_compute_mode(*cbook, &computed, mode);
                                }
                            }
                            const char* mode_name = "auto";
                            if (mode == 0) mode_name = "trim";
                            else if (mode == 1) mode_name = "raw";
                            else if (mode == 2) mode_name = "trim_int";
                            std::string checksum_trim;
                            std::string checksum_raw;
                            std::string checksum_int;
                            checksum_trim.reserve(128);
                            checksum_raw.reserve(128);
                            checksum_int.reserve(128);
                            checksum_append_levels(checksum_trim, cbook->asks, kChecksumLevels, 0);
                            checksum_append_levels(checksum_trim, cbook->bids, kChecksumLevels, 0);
                            checksum_append_levels(checksum_raw, cbook->asks, kChecksumLevels, 1);
                            checksum_append_levels(checksum_raw, cbook->bids, kChecksumLevels, 1);
                            checksum_append_levels(checksum_int, cbook->asks, kChecksumLevels, 2);
                            checksum_append_levels(checksum_int, cbook->bids, kChecksumLevels, 2);
                            std::string asks_raw;
                            std::string bids_raw;
                            asks_raw.reserve(128);
                            bids_raw.reserve(128);
                            checksum_append_levels_debug(asks_raw, cbook->asks, kChecksumLevels);
                            checksum_append_levels_debug(bids_raw, cbook->bids, kChecksumLevels);
                            std::fprintf(stderr,
                                         "[kraken-checksum-debug] expected=%u mode=%s computed=%u trim=%u raw=%u trim_int=%u checksum_trim=%s checksum_raw=%s checksum_trim_int=%s asks_raw=%s bids_raw=%s\n",
                                         checksum_val, mode_name, computed, trim_val, raw_val, int_val,
                                         checksum_trim.c_str(), checksum_raw.c_str(), checksum_int.c_str(),
                                         asks_raw.c_str(), bids_raw.c_str());
                            --dbg_left;
                        }
                        g_checksum_fail.fetch_add(1, std::memory_order_relaxed);
                        cbook->checksum_verified = false;
                        cbook->publish_snapshot = false;
                        book.set_checksum_ok(false);
                        need_resync = true;
                    } else {
                        g_checksum_ok.fetch_add(1, std::memory_order_relaxed);
                        cbook->checksum_verified = true;
                        cbook->publish_snapshot = cbook->have_snapshot;
                        book.set_checksum_ok(true);
                    }
                }
            }
            if (need_resync) {
                back.clear();
                back.ready = false;
                back.update_id = 0;
                book.mark_gap(now_cycles);
            } else if (saw_snapshot || saw_update) {
                back.update_id++;
            }
            book.end_write();
            if (!need_resync) {
                if (saw_snapshot) {
                    book.mark_snapshot(0, now_cycles);
                } else if (saw_update) {
                    book.mark_delta(0, now_cycles);
                }
            }

            const auto& updated = book.front();
            if (!need_resync && adapter.state_.cb_quote && !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                adapter.init_quote(quote, pair_sv, entry);
                quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                quote.bid = updated.best_bid();
                quote.bid_size = updated.best_bid_size();
                quote.ask = updated.best_ask();
                quote.ask_size = updated.best_ask_size();
                quote.ts_local_cycles = now_cycles;
                if (quote.bid > 0.0 && quote.ask > 0.0) {
                    emit_quote = true;
                }
            }

            if (!need_resync && adapter.state_.cb_depth) [[likely]] {
                adapter.init_depth(depth, pair_sv, entry);
                int snapshot_flag = saw_snapshot ? 1 : 0;
                uint64_t depth_update_id = back.update_id;
                if (cbook && !cbook->checksum_verified) {
                    depth_update_id = 0;
                }
                depth.is_snapshot = snapshot_flag;
                depth.update_id = depth_update_id;
                depth.n_bids = updated.bids.count;
                depth.n_asks = updated.asks.count;
                depth.ts_local_cycles = now_cycles;
                emit_depth = true;
            }
            if (dbg_book) {
                std::fprintf(stderr,
                             "[kraken-book-debug] idx=%d snapshot=%d payload=%s\n",
                             dbg_idx, saw_snapshot ? 1 : 0, dbg_payload.c_str());
            }
        }

        if (checksum_present) {
            g_checksum_seen.fetch_add(1, std::memory_order_relaxed);
        }

        if (need_resync) {
            // Cold path: only allocate string when c_str() is needed
            if (cbook) {
                checksum_book_clear(*cbook);
            }
            g_resync_count.fetch_add(1, std::memory_order_relaxed);
            adapter.request_book_resync("kraken_book_gap", std::string(pair_sv).c_str());
            return;
        }

        if (emit_quote) [[likely]] {
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        }
        if (emit_depth) {
            adapter.state_.cb_depth(&depth, adapter.state_.cb_depth_user);
        }
    }
}

} // namespace adapter
