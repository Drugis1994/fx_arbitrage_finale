#include "kraken_ws_input.h"
#include "kraken_adapter.h"
#include "parsing/fast_parser.h"
#include "parsing/parsing_utils.h"
#include "kraken_ws_protocol.h"
#include "kraken_constants.h"
#include "orderbook/orderbook_checksum.h"
#include "utils/logger.h"
#include "utils/timer.h"

#include <simdjson.h>
#include <utility>

using namespace simdjson;

namespace adapter {

namespace {

// =============================================================================
// DOM helpers (for legacy v1 array format and complex nested structures)
// =============================================================================

bool parse_double_elem(dom::element elem, double* out) {
    if (!out) return false;
    double d = 0.0;
    if (!elem.get_double().get(d)) {
        *out = d;
        return true;
    }
    uint64_t u = 0;
    if (!elem.get_uint64().get(u)) {
        *out = static_cast<double>(u);
        return true;
    }
    int64_t i = 0;
    if (!elem.get_int64().get(i)) {
        *out = static_cast<double>(i);
        return true;
    }
    std::string_view sv;
    if (!elem.get_string().get(sv)) {
        return fast_parse::parse_double(sv, *out);
    }
    return false;
}

bool parse_seconds_ns(dom::element elem, uint64_t* out_ns) {
    if (!out_ns) return false;
    double sec = 0.0;
    if (!parse_double_elem(elem, &sec)) return false;
    if (sec <= 0.0) return false;
    *out_ns = static_cast<uint64_t>(sec * static_cast<double>(params::timing::NS_PER_SEC));
    return true;
}

// =============================================================================
// ONDEMAND helpers for v2 format (hot path)
// =============================================================================

[[gnu::hot, gnu::always_inline]]
inline bool parse_double_ondemand(ondemand::value val, double* out) noexcept {
    if (!out) return false;
    double d;
    if (val.get_double().get(d) == SUCCESS) {
        *out = d;
        return true;
    }
    std::string_view sv;
    if (val.get_string().get(sv) == SUCCESS) {
        return fast_parse::parse_double(sv, *out);
    }
    return false;
}

[[gnu::hot, gnu::always_inline]]
inline bool parse_int64_ondemand(ondemand::value val, int64_t* out) noexcept {
    if (!out) return false;
    int64_t v;
    if (val.get_int64().get(v) == SUCCESS) {
        *out = v;
        return true;
    }
    uint64_t u;
    if (val.get_uint64().get(u) == SUCCESS) {
        *out = static_cast<int64_t>(u);
        return true;
    }
    std::string_view sv;
    if (val.get_string().get(sv) == SUCCESS) {
        return fast_parse::parse_int64(sv, *out);
    }
    return false;
}

// =============================================================================
// Message classification for routing (lightweight, no parsing)
// =============================================================================
enum class MsgFormat : uint8_t {
    V1Array,      // [channel_id, data, channel_name, pair]
    V2Object,     // {"channel": "...", "data": [...]}
    Unknown
};

[[gnu::hot]]
inline MsgFormat classify_msg_format(std::string_view msg) noexcept {
    if (msg.empty()) return MsgFormat::Unknown;
    // v1 arrays start with '[', v2 objects start with '{'
    const char first = msg[0];
    if (first == '[') return MsgFormat::V1Array;
    if (first == '{') return MsgFormat::V2Object;
    return MsgFormat::Unknown;
}

// =============================================================================
// FIX #4: Optimized ISO8601 timestamp parsing for hot path
// =============================================================================
// Inline helpers with branch hints for typical Kraken timestamps

[[gnu::always_inline]]
inline int parse_two_digits(const char* p) noexcept {
    // Most timestamps are valid, hint the common case
    const unsigned d0 = static_cast<unsigned>(p[0] - '0');
    const unsigned d1 = static_cast<unsigned>(p[1] - '0');
    if (__builtin_expect(d0 > 9 || d1 > 9, 0)) return -1;
    return static_cast<int>(d0 * 10 + d1);
}

[[gnu::always_inline]]
inline int parse_four_digits(const char* p) noexcept {
    const unsigned d0 = static_cast<unsigned>(p[0] - '0');
    const unsigned d1 = static_cast<unsigned>(p[1] - '0');
    const unsigned d2 = static_cast<unsigned>(p[2] - '0');
    const unsigned d3 = static_cast<unsigned>(p[3] - '0');
    if (__builtin_expect(d0 > 9 || d1 > 9 || d2 > 9 || d3 > 9, 0)) return -1;
    return static_cast<int>(d0 * 1000 + d1 * 100 + d2 * 10 + d3);
}

[[gnu::always_inline]]
inline int64_t days_from_civil(int y, unsigned m, unsigned d) noexcept {
    // Howard Hinnant's algorithm - optimal for arbitrary dates
    y -= m <= 2;
    const int era = (y >= 0 ? y : y - 399) / 400;
    const unsigned yoe = static_cast<unsigned>(y - era * 400);
    const unsigned doy = (153 * (m + (m > 2 ? -3 : 9)) + 2) / 5 + d - 1;
    const unsigned doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
    return static_cast<int64_t>(era * 146097 + static_cast<int>(doe) - 719468);
}

int parse_side_flag(std::string_view side) noexcept {
    if (side.empty()) return -1;
    const char c = side[0];
    if (c == 'b' || c == 'B') return 1;
    if (c == 's' || c == 'S') return 0;
    return -1;
}

[[gnu::hot]]
bool parse_iso8601_ns(std::string_view sv, uint64_t* out_ns) {
    if (__builtin_expect(!out_ns, 0)) return false;
    if (__builtin_expect(sv.size() < 20, 0)) return false;
    // Format: YYYY-MM-DDTHH:MM:SS[.fff...]Z
    // Check separator positions (most messages are valid)
    if (__builtin_expect(sv[4] != '-' || sv[7] != '-' || sv[10] != 'T' ||
                         sv[13] != ':' || sv[16] != ':', 0)) {
        return false;
    }

    const char* p = sv.data();
    const int year = parse_four_digits(p);
    const int month = parse_two_digits(p + 5);
    const int day = parse_two_digits(p + 8);
    const int hour = parse_two_digits(p + 11);
    const int minute = parse_two_digits(p + 14);
    const int second = parse_two_digits(p + 17);
    if (year < 1970 || month < 1 || month > 12 || day < 1 || day > 31 ||
        hour < 0 || hour > 23 || minute < 0 || minute > 59 || second < 0 || second > 60) {
        return false;
    }

    size_t pos = 19;
    uint64_t frac_ns = 0;
    if (pos < sv.size() && sv[pos] == '.') {
        ++pos;
        int digits = 0;
        while (pos < sv.size() && sv[pos] >= '0' && sv[pos] <= '9' && digits < 9) {
            frac_ns = frac_ns * 10 + static_cast<uint64_t>(sv[pos] - '0');
            ++pos;
            ++digits;
        }
        while (digits < 9) {
            frac_ns *= 10;
            ++digits;
        }
        while (pos < sv.size() && sv[pos] >= '0' && sv[pos] <= '9') {
            ++pos;
        }
    }
    if (pos < sv.size() && sv[pos] == 'Z') {
        ++pos;
    }
    if (pos != sv.size()) return false;

    const int64_t days = days_from_civil(year, static_cast<unsigned>(month), static_cast<unsigned>(day));
    if (days < 0) return false;
    const int64_t sec = days * 86400 + hour * 3600 + minute * 60 + second;
    if (sec < 0) return false;

    *out_ns = static_cast<uint64_t>(sec) * params::timing::NS_PER_SEC + frac_ns;
    return true;
}

const CommonState::InstrumentMeta* find_meta(CommonState& state, std::string_view symbol) {
    if (state.meta_sealed.load(std::memory_order_acquire)) {
        auto it = state.meta.find(symbol);
        return it != state.meta.end() ? &it->second : nullptr;
    }
    std::lock_guard<std::mutex> lock(state.meta_mtx);
    auto it = state.meta.find(symbol);
    return it != state.meta.end() ? &it->second : nullptr;
}

void apply_meta_decimals(CommonState& state, std::string_view symbol,
                         int& price_decimals, int& qty_decimals) {
    const auto* meta = find_meta(state, symbol);
    if (!meta) return;
    if (meta->price_tick > 0.0) {
        price_decimals = count_decimals(meta->price_tick);
    }
    if (meta->lot_step > 0.0) {
        qty_decimals = count_decimals(meta->lot_step);
    }
}

// =============================================================================
// ONDEMAND V2 MESSAGE HANDLER (hot path for modern Kraken WS v2)
// =============================================================================
// Processes v2 format messages with simdjson ondemand for minimal overhead.
// Returns true if message was handled, false if it should fall through to DOM.

[[gnu::hot]]
bool handle_v2_ondemand(KrakenAdapter& adapter, std::string_view msg) {
    auto& state = adapter.get_state();
    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);

    ondemand::document doc;
    if (parser.iterate(buf, msg.size(), msg.size() + SIMDJSON_PADDING).get(doc) != SUCCESS) {
        return false;
    }

    // Extract top-level fields in document order
    std::string_view channel_sv;
    std::string_view type_sv;
    std::string_view method_sv;

    // Try to get channel first (data messages)
    if (doc["channel"].get_string().get(channel_sv) != SUCCESS) {
        // Try method (control messages like subscribe ack, pong)
        if (doc["method"].get_string().get(method_sv) == SUCCESS) {
            // Control message - handle heartbeats/pongs inline, others via DOM
            if (method_sv == kraken::kWsMethodPong ||
                method_sv == kraken::kWsMethodPing ||
                method_sv == kraken::kWsChannelHeartbeat) {
                return true;  // Handled - skip
            }
            return false;  // Fall through to DOM for subscribe acks etc.
        }
        return false;  // Unknown format
    }

    // Parse channel type
    const auto channel_type = kraken::ws::parse_channel(channel_sv);
    if (channel_type == kraken::ws::Channel::Heartbeat) {
        return true;  // Skip heartbeats
    }

    // Get type (snapshot/update) - optional
    (void)doc["type"].get_string().get(type_sv);

    // Get data array
    ondemand::array data_arr;
    if (doc["data"].get_array().get(data_arr) != SUCCESS) {
        return false;
    }

    // =============================================================================
    // TICKER (BBO updates) - most frequent
    // =============================================================================
    if (channel_type == kraken::ws::Channel::Ticker && state.cb_quote) [[likely]] {
        for (auto item : data_arr) {
            ondemand::object obj;
            if (item.get_object().get(obj) != SUCCESS) continue;

            std::string_view symbol_sv;
            if (obj["symbol"].get_string().get(symbol_sv) != SUCCESS) continue;

            const auto* entry = state.sym_cache.lookup(symbol_sv);

            venue_quote_t quote{};
            adapter.init_quote(quote, symbol_sv, entry);
            quote.source = VENUE_QUOTE_SOURCE_WS;

            ondemand::value bid_val, ask_val, bid_qty_val, ask_qty_val;
            if (obj["bid"].get(bid_val) == SUCCESS) parse_double_ondemand(bid_val, &quote.bid);
            if (obj["bid_qty"].get(bid_qty_val) == SUCCESS) parse_double_ondemand(bid_qty_val, &quote.bid_size);
            if (obj["ask"].get(ask_val) == SUCCESS) parse_double_ondemand(ask_val, &quote.ask);
            if (obj["ask_qty"].get(ask_qty_val) == SUCCESS) parse_double_ondemand(ask_qty_val, &quote.ask_size);

            quote.ts_local = tsc_cycles();
            state.cb_quote(&quote, state.cb_quote_user);
        }
        return true;
    }

    // =============================================================================
    // TRADES
    // =============================================================================
    if (channel_type == kraken::ws::Channel::Trade && state.cb_trade) [[likely]] {
        for (auto item : data_arr) {
            ondemand::object obj;
            if (item.get_object().get(obj) != SUCCESS) continue;

            std::string_view symbol_sv;
            if (obj["symbol"].get_string().get(symbol_sv) != SUCCESS) continue;

            const auto* entry = state.sym_cache.lookup(symbol_sv);

            venue_trade_t trade{};
            adapter.init_trade(trade, symbol_sv, entry);

            std::string_view side_sv;
            if (obj["side"].get_string().get(side_sv) == SUCCESS) {
                trade.is_buy = parse_side_flag(side_sv);
            }

            ondemand::value price_val, qty_val;
            if (obj["price"].get(price_val) == SUCCESS) parse_double_ondemand(price_val, &trade.price);
            if (obj["qty"].get(qty_val) == SUCCESS) parse_double_ondemand(qty_val, &trade.size);

            std::string_view ts_sv;
            if (obj["timestamp"].get_string().get(ts_sv) == SUCCESS) {
                uint64_t ts_ns = 0;
                if (parse_iso8601_ns(ts_sv, &ts_ns)) {
                    trade.ts_exchange = ts_ns;
                }
            }

            trade.ts_local = tsc_cycles();
            state.cb_trade(&trade, state.cb_trade_user);
        }
        return true;
    }

    // =============================================================================
    // BOOK (depth updates) - complex, use DOM for reliable parsing
    // =============================================================================
    if (channel_type == kraken::ws::Channel::Book) {
        // Book updates are complex with nested structures and checksum validation.
        // Fall through to DOM handler for correctness.
        return false;
    }

    return false;  // Unknown channel - fall through
}

void log_subscription_status(dom::element& doc) {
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
}

} // namespace

bool KrakenWsIn::handle_event(KrakenAdapter& /*adapter*/, dom::element& doc) {
    std::string_view event_sv;
    auto event = doc["event"];
    if (!event.error() && event.is_string()) {
        event_sv = event.get_string().value();
    }

    std::string_view err_sv;
    auto err = doc["Error"];
    if (!err.error() && err.is_string()) {
        err_sv = err.get_string().value();
    } else {
        auto err_msg = doc["errorMessage"];
        if (!err_msg.error() && err_msg.is_string()) {
            err_sv = err_msg.get_string().value();
        }
    }
    if (!err_sv.empty()) {
        if (err_sv.find("Exceeded msg rate") != std::string_view::npos) {
            log_event("kraken", "ws_rate_limit", "msg=%.*s",
                      (int)err_sv.size(), err_sv.data());
        } else {
            log_event("kraken", "ws_error", "msg=%.*s",
                      (int)err_sv.size(), err_sv.data());
        }
        return true;
    }

    if (event_sv == "subscriptionStatus") {
        log_subscription_status(doc);
        return true;
    }
    if (event_sv == "heartbeat") {
        return true;
    }
    if (event_sv == "pong") {
        return true;
    }
    if (!event_sv.empty()) {
        log_event("kraken", "event", "type=%.*s",
                  (int)event_sv.size(), event_sv.data());
        return true;
    }
    return false;
}

bool handle_v2_control(dom::element& doc) {
    std::string_view method_sv;
    auto method = doc[kraken::kJsonFieldMethod];
    if (!method.error() && method.is_string()) {
        method_sv = method.get_string().value();
    } else {
        return false;
    }

    if (method_sv == kraken::kWsMethodPing ||
        method_sv == kraken::kWsMethodPong ||
        method_sv == kraken::kWsChannelHeartbeat) {
        return true;
    }

    std::string_view err_sv;
    auto err = doc[kraken::kJsonFieldError];
    if (!err.error() && err.is_string()) {
        err_sv = err.get_string().value();
    } else {
        auto err_msg = doc["errorMessage"];
        if (!err_msg.error() && err_msg.is_string()) {
            err_sv = err_msg.get_string().value();
        } else {
            auto err_alt = doc["Error"];
            if (!err_alt.error() && err_alt.is_string()) {
                err_sv = err_alt.get_string().value();
            }
        }
    }

    bool success = true;
    auto success_elem = doc[kraken::kJsonFieldSuccess];
    if (!success_elem.error() && success_elem.is_bool()) {
        success = success_elem.get_bool().value();
    }

    if (!success || !err_sv.empty()) {
        log_event("kraken", "ws_control_error", "method=%.*s msg=%.*s",
                  (int)method_sv.size(), method_sv.data(),
                  (int)err_sv.size(), err_sv.data());
    } else {
        log_event("kraken", "ws_control_ok", "method=%.*s",
                  (int)method_sv.size(), method_sv.data());
    }
    return true;
}

void handle_v2_channel(KrakenAdapter& adapter, dom::element& doc) {
    auto& state = adapter.get_state();

    std::string_view channel_sv;
    auto channel = doc[kraken::kJsonFieldChannel];
    if (!channel.error() && channel.is_string()) {
        channel_sv = channel.get_string().value();
    } else {
        return;
    }

    const auto channel_type = kraken::ws::parse_channel(channel_sv);
    if (channel_type == kraken::ws::Channel::Heartbeat) {
        return;
    }

    std::string_view type_sv;
    auto type = doc[kraken::kJsonFieldType];
    if (!type.error() && type.is_string()) {
        type_sv = type.get_string().value();
    }

    auto data_elem = doc[kraken::kJsonFieldData];
    if (data_elem.error() || !data_elem.is_array()) return;
    dom::array data_arr = data_elem.get_array().value();

    if (channel_type == kraken::ws::Channel::Ticker && state.cb_quote) [[likely]] {
        for (auto item : data_arr) {
            if (!item.is_object()) continue;
            dom::object obj = item.get_object().value();

            std::string_view symbol_sv;
            auto sym = obj[kraken::kJsonFieldSymbol];
            if (!sym.error() && sym.is_string()) {
                symbol_sv = sym.get_string().value();
            }
            if (symbol_sv.empty()) continue;

            const auto* entry = state.sym_cache.lookup(symbol_sv);

            venue_quote_t quote{};
            adapter.init_quote(quote, symbol_sv, entry);
            quote.source = VENUE_QUOTE_SOURCE_WS;

            auto bid_elem = obj["bid"];
            if (!bid_elem.error()) parse_double_elem(bid_elem.value_unsafe(), &quote.bid);
            auto bid_qty_elem = obj["bid_qty"];
            if (!bid_qty_elem.error()) parse_double_elem(bid_qty_elem.value_unsafe(), &quote.bid_size);
            auto ask_elem = obj["ask"];
            if (!ask_elem.error()) parse_double_elem(ask_elem.value_unsafe(), &quote.ask);
            auto ask_qty_elem = obj["ask_qty"];
            if (!ask_qty_elem.error()) parse_double_elem(ask_qty_elem.value_unsafe(), &quote.ask_size);

            quote.ts_local = tsc_cycles();
            state.cb_quote(&quote, state.cb_quote_user);
        }
        return;
    }

    if (channel_type == kraken::ws::Channel::Trade && state.cb_trade) [[likely]] {
        for (auto item : data_arr) {
            if (!item.is_object()) continue;
            dom::object obj = item.get_object().value();

            std::string_view symbol_sv;
            auto sym = obj[kraken::kJsonFieldSymbol];
            if (!sym.error() && sym.is_string()) {
                symbol_sv = sym.get_string().value();
            }
            if (symbol_sv.empty()) continue;

            const auto* entry = state.sym_cache.lookup(symbol_sv);

            venue_trade_t trade{};
            adapter.init_trade(trade, symbol_sv, entry);

            auto side_elem = obj["side"];
            if (!side_elem.error() && side_elem.is_string()) {
                trade.is_buy = parse_side_flag(side_elem.get_string().value());
            }

            auto price_elem = obj[kraken::kJsonFieldPrice];
            if (!price_elem.error()) parse_double_elem(price_elem.value_unsafe(), &trade.price);
            auto qty_elem = obj[kraken::kJsonFieldQty];
            if (!qty_elem.error()) parse_double_elem(qty_elem.value_unsafe(), &trade.size);

            auto ts_elem = obj["timestamp"];
            if (!ts_elem.error() && ts_elem.is_string()) {
                std::string_view ts_sv = ts_elem.get_string().value();
                uint64_t ts_ns = 0;
                if (parse_iso8601_ns(ts_sv, &ts_ns)) {
                    trade.ts_exchange = ts_ns;
                }
            }

            trade.ts_local = tsc_cycles();
            state.cb_trade(&trade, state.cb_trade_user);
        }
        return;
    }

    if (channel_type == kraken::ws::Channel::Book) {
        auto parse_level = [](dom::element lvl) {
            double px = 0.0, qty = 0.0;
            if (!lvl.is_object()) return std::pair<double, double>{0.0, 0.0};
            dom::object o = lvl.get_object().value();
            auto price_elem = o[kraken::kJsonFieldPrice];
            if (!price_elem.error()) parse_double_elem(price_elem.value_unsafe(), &px);
            auto qty_elem = o[kraken::kJsonFieldQty];
            if (!qty_elem.error()) parse_double_elem(qty_elem.value_unsafe(), &qty);
            return std::pair<double, double>{px, qty};
        };

        for (auto item : data_arr) {
            if (!item.is_object()) continue;
            dom::object obj = item.get_object().value();

            std::string_view symbol_sv;
            auto sym = obj[kraken::kJsonFieldSymbol];
            if (!sym.error() && sym.is_string()) {
                symbol_sv = sym.get_string().value();
            }
            if (symbol_sv.empty()) continue;

            const auto* entry = state.sym_cache.lookup(symbol_sv);

            venue_quote_t quote{};
            venue_depth_t depth{};
            bool emit_quote = false;
            bool emit_depth = false;
            bool need_resync = false;
            uint64_t ts_exchange_ns = 0;

            auto ts_elem = obj["timestamp"];
            if (!ts_elem.error() && ts_elem.is_string()) {
                std::string_view ts_sv = ts_elem.get_string().value();
                parse_iso8601_ns(ts_sv, &ts_exchange_ns);
            }

            hft::HftOrderBook* book_ptr = nullptr;
            if (entry) [[likely]] {
                book_ptr = state.get_book_fast(entry->instrument_id);
            }
            if (!book_ptr) [[unlikely]] {
                std::lock_guard<std::mutex> lock(state.books_mtx);
                book_ptr = &state.get_or_create_book(symbol_sv);
            }
            auto& book = *book_ptr;

            {
                bool saw_snapshot = false;
                bool saw_update = false;
                const auto& front = book.front();
                bool was_ready = front.ready;

                auto& back = book.begin_write();

                auto apply_bids = [&back, &parse_level](dom::array arr) {
                    for (dom::element lvl : arr) {
                        auto [px, qty] = parse_level(lvl);
                        back.set_bid(px, qty);
                    }
                };
                auto apply_asks = [&back, &parse_level](dom::array arr) {
                    for (dom::element lvl : arr) {
                        auto [px, qty] = parse_level(lvl);
                        back.set_ask(px, qty);
                    }
                };

                auto parse_checksum = [](dom::element elem, int64_t* out) -> bool {
                    if (!out) return false;
                    int64_t v = 0;
                    if (!elem.get_int64().get(v)) {
                        *out = v;
                        return true;
                    }
                    uint64_t u = 0;
                    if (!elem.get_uint64().get(u)) {
                        *out = static_cast<int64_t>(u);
                        return true;
                    }
                    std::string_view sv;
                    if (!elem.get_string().get(sv) && fast_parse::parse_int64(sv, v)) {
                        *out = v;
                        return true;
                    }
                    return false;
                };

                int64_t checksum_val = 0;
                bool have_checksum = false;
                auto checksum_elem = obj[kraken::kJsonFieldChecksum];
                if (!checksum_elem.error()) {
                    have_checksum = parse_checksum(checksum_elem.value_unsafe(), &checksum_val);
                }

                const bool is_snapshot = (type_sv == "snapshot");

                auto bids_elem = obj[kraken::kJsonFieldBids];
                auto asks_elem = obj[kraken::kJsonFieldAsks];
                if (is_snapshot) {
                    back.clear();
                    if (!asks_elem.error() && asks_elem.is_array()) {
                        back.load_sorted_asks(asks_elem.get_array().value(), parse_level);
                    }
                    if (!bids_elem.error() && bids_elem.is_array()) {
                        back.load_sorted_bids(bids_elem.get_array().value(), parse_level);
                    }
                    back.ready = true;
                    saw_snapshot = true;
                } else {
                    if (!asks_elem.error() && asks_elem.is_array()) {
                        apply_asks(asks_elem.get_array().value());
                        saw_update = true;
                    }
                    if (!bids_elem.error() && bids_elem.is_array()) {
                        apply_bids(bids_elem.get_array().value());
                        saw_update = true;
                    }
                }

                if (have_checksum && back.ready &&
                    back.bid_count > 0 && back.ask_count > 0) [[unlikely]] {
                    int price_decimals = params::venues::kraken::DEFAULT_PRICE_DECIMALS;
                    int qty_decimals = params::venues::kraken::DEFAULT_QTY_DECIMALS;
                    apply_meta_decimals(state, symbol_sv, price_decimals, qty_decimals);
                    int32_t computed = orderbook_checksum::kraken_checksum(
                        back, price_decimals, qty_decimals);
                    if (computed != static_cast<int32_t>(checksum_val)) {
                        log_event("kraken", "checksum_mismatch",
                                  "pair=%.*s exp=%d got=%d",
                                  (int)symbol_sv.size(), symbol_sv.data(),
                                  (int)checksum_val, (int)computed);
                        need_resync = true;
                    }
                }

                if (saw_update && !was_ready && !saw_snapshot) {
                    need_resync = true;
                }
                if (back.ready && !CommonState::validate_book(back)) {
                    need_resync = true;
                }
                if (need_resync) {
                    back.clear();
                    back.ready = false;
                    back.update_id = 0;
                }
                book.end_write();

                const auto& updated = book.front();
                if (!need_resync && state.cb_quote && !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                    adapter.init_quote(quote, symbol_sv, entry);
                    quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                    quote.bid = updated.best_bid();
                    quote.bid_size = updated.best_bid_size();
                    quote.ask = updated.best_ask();
                    quote.ask_size = updated.best_ask_size();
                    quote.ts_exchange = ts_exchange_ns;
                    quote.ts_local = tsc_cycles();
                    emit_quote = true;
                }

                if (!need_resync && state.cb_depth) [[likely]] {
                    adapter.init_depth(depth, symbol_sv, entry);
                    depth.is_snapshot = is_snapshot ? 1 : 0;
                    depth.n_bids = updated.bid_count;
                    depth.n_asks = updated.ask_count;
                    depth.ts_exchange = ts_exchange_ns;
                    depth.ts_local = tsc_cycles();
                    emit_depth = true;
                }
            }

            if (need_resync) {
                KrakenWsIn::request_book_resync(adapter, "kraken_book_gap", std::string(symbol_sv).c_str());
                continue;
            }

            if (emit_quote) [[likely]] {
                state.cb_quote(&quote, state.cb_quote_user);
            }
            if (emit_depth) {
                state.cb_depth(&depth, state.cb_depth_user);
            }
        }
    }
}

void KrakenWsIn::handle_message(KrakenAdapter& adapter, std::string_view msg) {
    adapter.record_activity();

    if (adapter.state_.cb_message) [[unlikely]] {
        std::string msg_copy(msg);
        adapter.state_.cb_message(adapter.state_.venue_id, msg_copy.c_str(), adapter.state_.cb_message_user);
    }

    // =============================================================================
    // FIX #6: Route v2 objects through ondemand parser for lower latency
    // =============================================================================
    const MsgFormat format = classify_msg_format(msg);

    if (format == MsgFormat::V2Object) [[likely]] {
        // Try ondemand first for ticker/trades (hot path)
        if (handle_v2_ondemand(adapter, msg)) {
            return;
        }
        // Fall through to DOM for complex messages (book, control, subscribe acks)
    }

    // DOM parsing for v1 arrays and complex v2 messages
    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    auto parse_result = parser.parse(buf, msg.size());
    if (parse_result.error()) [[unlikely]] return;
    doc = parse_result.value();

    if (doc.is_object()) [[unlikely]] {
        if (KrakenWsIn::handle_event(adapter, doc)) return;
        if (handle_v2_control(doc)) return;
        handle_v2_channel(adapter, doc);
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

    if (channel_sv == kraken::kWsChannelSpread && adapter.state_.cb_quote) [[likely]] {
        dom::element data_elem = arr.at(1);
        if (!data_elem.is_array()) [[unlikely]] return;
        dom::array data = data_elem.get_array().value();
        if (data.size() < 5) [[unlikely]] return;

        venue_quote_t quote{};
        adapter.init_quote(quote, pair_sv, entry);
        quote.source = VENUE_QUOTE_SOURCE_WS;

        parse_double_elem(data.at(0), &quote.bid);
        parse_double_elem(data.at(1), &quote.ask);
        parse_double_elem(data.at(3), &quote.bid_size);
        parse_double_elem(data.at(4), &quote.ask_size);

        uint64_t ts_ns = 0;
        if (parse_seconds_ns(data.at(2), &ts_ns)) {
            quote.ts_exchange = ts_ns;
        }
        quote.ts_local = tsc_cycles();
        adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        return;
    }

    if (channel_sv == kraken::kWsChannelTicker && adapter.state_.cb_quote) [[likely]] {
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
                parse_double_elem(*it, &quote.bid);
                ++it;
                ++it;
                if (it != b_arr.end()) [[likely]] {
                    parse_double_elem(*it, &quote.bid_size);
                }
            }
        }

        auto a_result = data["a"];
        if (!a_result.error() && a_result.is_array()) [[likely]] {
            auto a_arr = a_result.get_array().value();
            auto it = a_arr.begin();
            if (it != a_arr.end()) [[likely]] {
                parse_double_elem(*it, &quote.ask);
                ++it;
                ++it;
                if (it != a_arr.end()) [[likely]] {
                    parse_double_elem(*it, &quote.ask_size);
                }
            }
        }

        quote.ts_local = tsc_cycles();
        adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        return;
    }

    if (channel_sv == kraken::kWsChannelTrade && adapter.state_.cb_trade) [[likely]] {
        dom::element data_elem = arr.at(1);
        if (!data_elem.is_array()) [[unlikely]] return;

        for (auto trade_arr : data_elem.get_array().value()) {
            if (!trade_arr.is_array()) [[unlikely]] continue;
            auto fields = trade_arr.get_array().value();
            if (fields.size() < 4) [[unlikely]] continue;

            venue_trade_t trade{};
            adapter.init_trade(trade, pair_sv, entry);

            auto it = fields.begin();
            if (it != fields.end()) {
                parse_double_elem(*it, &trade.price);
            }
            ++it;
            if (it != fields.end()) {
                parse_double_elem(*it, &trade.size);
            }
            ++it;
            if (it != fields.end()) {
                uint64_t ts_ns = 0;
                if (parse_seconds_ns(*it, &ts_ns)) {
                    trade.ts_exchange = ts_ns;
                }
            }
            ++it;
            if (it != fields.end() && (*it).is_string()) {
                std::string_view side = (*it).get_string().value();
                trade.is_buy = parse_side_flag(side);
            }

            if (fields.size() >= 7) {
                auto id_elem = fields.at(6);
                if (id_elem.is_string()) {
                    fast_parse::copy_to_buffer(id_elem.get_string().value(),
                                               trade.trade_id, sizeof(trade.trade_id));
                }
            }

            trade.ts_local = tsc_cycles();
            adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
        }
        return;
    }

    if (channel_sv.size() >= 4 && channel_sv.substr(0, 4) == kraken::kWsChannelBook) {
        venue_quote_t quote{};
        venue_depth_t depth{};
        bool emit_quote = false;
        bool emit_depth = false;
        bool need_resync = false;

        // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
        hft::HftOrderBook* book_ptr = nullptr;
        if (entry) [[likely]] {
            book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
        }
        if (!book_ptr) [[unlikely]] {
            std::lock_guard<std::mutex> lock(adapter.state_.books_mtx);
            book_ptr = &adapter.state_.get_or_create_book(pair_sv);
        }
        auto& book = *book_ptr;

        {
            bool saw_snapshot = false;
            bool saw_update = false;

            // Check if we need snapshot before modifying
            const auto& front = book.front();
            bool was_ready = front.ready;

            auto& back = book.begin_write();

            auto parse_level = [](dom::element lvl) {
                dom::array level_arr = lvl.get_array().value();
                if (level_arr.size() < 2) return std::pair<double, double>{0.0, 0.0};
                double px = 0.0, qty = 0.0;
                auto px_elem = level_arr.at(0);
                auto qty_elem = level_arr.at(1);
                if (px_elem.is_string()) fast_parse::parse_double(px_elem.get_string().value(), px);
                else if (px_elem.is_double()) px = px_elem.get_double().value();
                if (qty_elem.is_string()) fast_parse::parse_double(qty_elem.get_string().value(), qty);
                else if (qty_elem.is_double()) qty = qty_elem.get_double().value();
                return std::pair<double, double>{px, qty};
            };

            // Lambda to apply book updates using SoA interface
            auto apply_bids = [&back, &parse_level](dom::array arr) {
                for (dom::element lvl : arr) {
                    auto [px, qty] = parse_level(lvl);
                    back.set_bid(px, qty);  // SoA: handles qty=0 as erase
                }
            };
            auto apply_asks = [&back, &parse_level](dom::array arr) {
                for (dom::element lvl : arr) {
                    auto [px, qty] = parse_level(lvl);
                    back.set_ask(px, qty);  // SoA: handles qty=0 as erase
                }
            };

            auto parse_checksum = [](dom::element elem, int64_t* out) -> bool {
                if (!out) return false;
                int64_t v = 0;
                if (!elem.get_int64().get(v)) {
                    *out = v;
                    return true;
                }
                uint64_t u = 0;
                if (!elem.get_uint64().get(u)) {
                    *out = static_cast<int64_t>(u);
                    return true;
                }
                std::string_view sv;
                if (!elem.get_string().get(sv) && fast_parse::parse_int64(sv, v)) {
                    *out = v;
                    return true;
                }
                return false;
            };

            for (size_t i = 1; i < arr_size - 2; ++i) {
                dom::element data_elem = arr.at(i);
                if (!data_elem.is_object()) [[unlikely]] continue;
                dom::object data = data_elem.get_object().value();

                int64_t checksum_val = 0;
                bool have_checksum = false;
                auto c_result = data["c"];
                if (!c_result.error()) {
                    have_checksum = parse_checksum(c_result.value_unsafe(), &checksum_val);
                } else {
                    auto checksum_result = data[kraken::kJsonFieldChecksum];
                    if (!checksum_result.error()) {
                        have_checksum = parse_checksum(checksum_result.value_unsafe(), &checksum_val);
                    }
                }

                auto as_result = data["as"];
                auto bs_result = data["bs"];
                if (!as_result.error() || !bs_result.error()) [[unlikely]] {
                    back.clear();
                    if (!as_result.error() && as_result.is_array()) {
                        // Snapshot arrays are sorted; load directly into SoA.
                        back.load_sorted_asks(as_result.get_array().value(), parse_level);
                    }
                    if (!bs_result.error() && bs_result.is_array()) {
                        back.load_sorted_bids(bs_result.get_array().value(), parse_level);
                    }
                    back.ready = true;
                    saw_snapshot = true;
                }

                auto a_result = data["a"];
                if (!a_result.error() && a_result.is_array()) [[likely]] {
                    apply_asks(a_result.get_array().value());
                    saw_update = true;
                }
                auto b_result = data["b"];
                if (!b_result.error() && b_result.is_array()) [[likely]] {
                    apply_bids(b_result.get_array().value());
                    saw_update = true;
                }

                if (have_checksum && back.ready &&
                    back.bid_count > 0 && back.ask_count > 0) [[unlikely]] {
                    int price_decimals = params::venues::kraken::DEFAULT_PRICE_DECIMALS;
                    int qty_decimals = params::venues::kraken::DEFAULT_QTY_DECIMALS;
                    apply_meta_decimals(adapter.state_, pair_sv, price_decimals, qty_decimals);
                    int32_t computed = orderbook_checksum::kraken_checksum(
                        back, price_decimals, qty_decimals);
                    if (computed != static_cast<int32_t>(checksum_val)) {
                        log_event("kraken", "checksum_mismatch",
                                  "pair=%.*s exp=%d got=%d",
                                  (int)pair_sv.size(), pair_sv.data(),
                                  (int)checksum_val, (int)computed);
                        need_resync = true;
                        break;
                    }
                }
            }

            if (saw_update && !was_ready && !saw_snapshot) {
                need_resync = true;
            }
            if (back.ready && !CommonState::validate_book(back)) {
                need_resync = true;
            }
            if (need_resync) {
                back.clear();
                back.ready = false;
                back.update_id = 0;
            }
            book.end_write();

            const auto& updated = book.front();
            if (!need_resync && adapter.state_.cb_quote && !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                adapter.init_quote(quote, pair_sv, entry);
                quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                quote.bid = updated.best_bid();
                quote.bid_size = updated.best_bid_size();
                quote.ask = updated.best_ask();
                quote.ask_size = updated.best_ask_size();
                quote.ts_local = tsc_cycles();
                emit_quote = true;
            }

            if (!need_resync && adapter.state_.cb_depth) [[likely]] {
                adapter.init_depth(depth, pair_sv, entry);
                depth.is_snapshot = 0;
                depth.n_bids = updated.bid_count;
                depth.n_asks = updated.ask_count;
                depth.ts_local = tsc_cycles();
                emit_depth = true;
            }
        }

        if (need_resync) {
            // Cold path: only allocate string when c_str() is needed
            KrakenWsIn::request_book_resync(adapter, "kraken_book_gap", std::string(pair_sv).c_str());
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

void KrakenWsIn::request_book_resync(KrakenAdapter& adapter, const char* reason, const char* symbol) {
    adapter.request_book_resync(reason, symbol);
}

} // namespace adapter
