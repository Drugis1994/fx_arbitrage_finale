#include "coinbase_ws_input.h"
#include "coinbase_ws_output.h"
#include "coinbase_adapter.h"
#include "coinbase_metrics.h"
#include "parsing/fast_parser.h"
#include "parsing/simdjson_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"

#include <simdjson.h>
#include <atomic>
#include <string>
#include <vector>

using namespace simdjson;

namespace adapter {
namespace {

enum class ChannelKind : uint8_t {
    Unknown,
    Subscriptions,
    Ticker,
    MarketTrades,
    Level2,
    L2Data,
    User
};

enum class TypeKind : uint8_t {
    Unknown,
    Subscriptions,
    Error
};


[[gnu::always_inline]]
inline ChannelKind parse_channel(std::string_view sv) noexcept {
    switch (sv.size()) {
    case 4:
        if (sv == coinbase::kChannelUser) return ChannelKind::User;
        break;
    case 6:
        if (sv == coinbase::kChannelTicker) return ChannelKind::Ticker;
        if (sv == coinbase::kChannelLevel2) return ChannelKind::Level2;
        break;
    case 7:
        if (sv == coinbase::kChannelL2Data) return ChannelKind::L2Data;
        break;
    case 13:
        if (sv[0] == 'm' && sv == coinbase::kChannelMarketTrades) return ChannelKind::MarketTrades;
        if (sv[0] == 's' && sv == coinbase::kChannelSubscriptions) return ChannelKind::Subscriptions;
        break;
    default:
        break;
    }
    return ChannelKind::Unknown;
}

[[gnu::always_inline]]
inline TypeKind parse_type(std::string_view sv) noexcept {
    if (sv.size() == 13 && sv[0] == 's' && sv == coinbase::kTypeSubscriptions) return TypeKind::Subscriptions;
    if (sv.size() == 5 && sv[0] == 'e' && sv == coinbase::kTypeError) return TypeKind::Error;
    return TypeKind::Unknown;
}

[[gnu::always_inline]]
inline int64_t parse_seq_num(ondemand::object& obj) noexcept {
    int64_t seq = -1;
    auto seq_field = obj.find_field_unordered(coinbase::kFieldSequenceNum);
    if (seq_field.error()) return seq;

    auto val = seq_field.value_unsafe();
    auto i64 = val.get_int64();
    if (!i64.error()) return i64.value_unsafe();

    auto u64 = val.get_uint64();
    if (!u64.error()) return static_cast<int64_t>(u64.value_unsafe());

    std::string_view sv;
    if (!val.get_string().get(sv)) {
        fast_parse::parse_int64(sv, seq);
    }
    return seq;
}

[[gnu::always_inline]]
inline MdDiag* get_md_diag(CommonState& state, int32_t instrument_id) noexcept {
    if (instrument_id < 0) return nullptr;
    size_t idx = static_cast<size_t>(instrument_id);
    if (idx >= state.md_diag.size()) return nullptr;
    return &state.md_diag[idx];
}

[[gnu::always_inline]]
inline void md_touch_quote(CommonState& state, int32_t instrument_id, uint64_t now_ns) noexcept {
    if (auto* diag = get_md_diag(state, instrument_id)) {
        diag->last_quote_ns.store(now_ns, std::memory_order_relaxed);
        diag->last_invalid_reason.store(static_cast<uint8_t>(MdInvalidReason::None),
                                        std::memory_order_relaxed);
    }
}

[[gnu::always_inline]]
inline void md_touch_l2(CommonState& state, int32_t instrument_id, uint64_t now_ns) noexcept {
    if (auto* diag = get_md_diag(state, instrument_id)) {
        diag->last_l2_ns.store(now_ns, std::memory_order_relaxed);
    }
}

[[gnu::always_inline]]
inline void md_touch_trade(CommonState& state, int32_t instrument_id, uint64_t now_ns) noexcept {
    if (auto* diag = get_md_diag(state, instrument_id)) {
        diag->last_trade_ns.store(now_ns, std::memory_order_relaxed);
    }
}

[[gnu::always_inline]]
inline void md_set_invalid(CommonState& state, int32_t instrument_id,
                           MdInvalidReason reason,
                           uint64_t now_ns) noexcept {
    if (auto* diag = get_md_diag(state, instrument_id)) {
        diag->last_invalid_reason.store(static_cast<uint8_t>(reason), std::memory_order_relaxed);
        diag->last_invalid_ns.store(now_ns, std::memory_order_relaxed);
    }
}

[[gnu::always_inline]]
inline void md_mark_sub_ack(CommonState& state, int32_t instrument_id,
                            MdSubAckMask mask) noexcept {
    if (auto* diag = get_md_diag(state, instrument_id)) {
        uint8_t old = diag->sub_ack_mask.load(std::memory_order_relaxed);
        diag->sub_ack_mask.store(static_cast<uint8_t>(old | mask), std::memory_order_relaxed);
    }
}

[[gnu::always_inline]]
inline void md_mark_supported(CommonState& state, int32_t instrument_id) noexcept {
    if (auto* diag = get_md_diag(state, instrument_id)) {
        uint8_t cur = diag->md_support.load(std::memory_order_relaxed);
        if (cur != static_cast<uint8_t>(MdSupportState::Unsupported)) {
            diag->md_support.store(static_cast<uint8_t>(MdSupportState::Supported),
                                   std::memory_order_relaxed);
        }
    }
}

[[gnu::always_inline]]
inline bool md_is_unsupported(CommonState& state, int32_t instrument_id) noexcept {
    if (auto* diag = get_md_diag(state, instrument_id)) {
        return diag->md_support.load(std::memory_order_relaxed) ==
               static_cast<uint8_t>(MdSupportState::Unsupported);
    }
    return false;
}

[[gnu::always_inline]]
inline MdSubAckMask sub_ack_mask_for_channel(std::string_view channel) noexcept {
    if (channel == coinbase::kChannelTicker) return MD_SUB_ACK_TICKER;
    if (channel == coinbase::kChannelMarketTrades) return MD_SUB_ACK_TRADES;
    if (channel == coinbase::kChannelLevel2 || channel == coinbase::kChannelL2Data) {
        return MD_SUB_ACK_L2;
    }
    return static_cast<MdSubAckMask>(0);
}

static void record_unknown_product_id(std::string_view channel,
                                      std::string_view product_id) {
    // Strict product_id validation: no USD<->USDC aliasing.
    coinbase_metrics::unknown_product_id.fetch_add(1, std::memory_order_relaxed);
    static std::atomic<uint64_t> last_log_ns{0};
    static std::atomic<uint32_t> suppressed{0};
    constexpr uint64_t kLogEveryNs = 5ULL * params::timing::NS_PER_SEC;

    uint64_t now = mono_ns_fast();
    uint64_t last = last_log_ns.load(std::memory_order_relaxed);
    if (now - last < kLogEveryNs) {
        suppressed.fetch_add(1, std::memory_order_relaxed);
        return;
    }
    if (!last_log_ns.compare_exchange_strong(last, now, std::memory_order_relaxed)) {
        suppressed.fetch_add(1, std::memory_order_relaxed);
        return;
    }
    uint32_t dropped = suppressed.exchange(0, std::memory_order_relaxed);
    log_warn("coinbase", "unknown_product_id",
             "channel=%.*s product_id=%.*s suppressed=%u",
             (int)channel.size(), channel.data(),
             (int)product_id.size(), product_id.data(),
             dropped);
}

static std::string preview_payload(std::string_view payload) {
    const size_t max_len = params::buffers::HTTP_BODY_PREVIEW_CHARS;
    std::string out;
    out.reserve(std::min(payload.size(), max_len));
    for (char c : payload) {
        if (out.size() >= max_len) break;
        if (c == '\n' || c == '\r' || c == '\t') {
            out.push_back(' ');
        } else if (static_cast<unsigned char>(c) >= 32 || c == ' ') {
            out.push_back(c);
        }
    }
    return out;
}

static void log_sub_ack_payload_once(std::string_view raw_msg) {
    static std::atomic<bool> logged{false};
    if (logged.exchange(true, std::memory_order_relaxed)) return;
    std::string preview = preview_payload(raw_msg);
    log_warn("coinbase", "sub_ack_payload", "payload=%s", preview.c_str());
}

static void log_first_l2_payload_once(std::string_view raw_msg) {
    static std::atomic<bool> logged{false};
    if (logged.exchange(true, std::memory_order_relaxed)) return;
    std::string preview = preview_payload(raw_msg);
    log_warn("coinbase", "l2_first_data", "payload=%s", preview.c_str());
}

static void handle_subscriptions_ack(CommonState& state,
                                     ondemand::object& obj,
                                     std::string_view raw_msg) {
    size_t channel_count = 0;
    size_t product_count = 0;
    auto channels_val = obj.find_field_unordered("channels");
    if (!channels_val.error()) {
        auto channels = channels_val.get_array();
        if (!channels.error()) {
            for (auto ch : channels.value_unsafe()) {
                std::string_view name_sv = sj::od_get_string(ch["name"]);
                auto pids = ch["product_ids"].get_array();
                if (pids.error()) continue;
                channel_count++;

                size_t acked = 0;
                size_t unknown = 0;
                size_t duplicates = 0;
                size_t missing_sample_n = 0;
                size_t expected = state.sym_cache.size();
                std::vector<uint8_t> ack_seen;
                ack_seen.resize(state.md_diag.size(), 0);
                MdSubAckMask mask = sub_ack_mask_for_channel(name_sv);
                bool log_l2_once = false;
                std::string l2_sample;
                size_t l2_sample_n = 0;
                if (mask == MD_SUB_ACK_L2) {
                    static std::atomic<bool> logged_l2{false};
                    if (!logged_l2.exchange(true, std::memory_order_relaxed)) {
                        log_l2_once = true;
                    }
                }

                for (auto pid_val : pids.value_unsafe()) {
                    std::string_view product_id = sj::od_get_string(pid_val);
                    if (product_id.empty()) continue;
                    ++product_count;
                    const auto* entry = state.sym_cache.lookup(product_id);
                    if (!entry) {
                        ++unknown;
                        continue;
                    }
                    int32_t instrument_id = entry->instrument_id;
                    if (instrument_id >= 0 &&
                        static_cast<size_t>(instrument_id) < ack_seen.size()) {
                        if (ack_seen[static_cast<size_t>(instrument_id)] == 0) {
                            ack_seen[static_cast<size_t>(instrument_id)] = 1;
                            ++acked;
                            if (mask != 0) {
                                md_mark_sub_ack(state, instrument_id, mask);
                            }
                        } else {
                            ++duplicates;
                        }
                    }
                    if (log_l2_once &&
                        l2_sample_n < params::apps::SUB_PAYLOAD_SAMPLE_LIMIT) {
                        if (!l2_sample.empty()) l2_sample += ", ";
                        l2_sample += product_id;
                        ++l2_sample_n;
                    }
                }

                int sub_idx = coinbase_metrics::sub_channel_index(name_sv);
                if (sub_idx >= 0) {
                    coinbase_metrics::sub_acked[sub_idx].fetch_add(acked, std::memory_order_relaxed);
                }
                size_t missing = (expected > acked) ? (expected - acked) : 0;
                std::string missing_sample;
                if (missing > 0) {
                    const size_t sample_limit = params::apps::NO_QUOTE_SAMPLE_LIMIT;
                    for (size_t i = 0;
                         i < state.sym_cache.size() && missing_sample.size() < sample_limit * 12;
                         ++i) {
                        const auto* entry = state.sym_cache.get(i);
                        if (!entry) continue;
                        int32_t instrument_id = entry->instrument_id;
                        if (instrument_id < 0 ||
                            static_cast<size_t>(instrument_id) >= ack_seen.size()) {
                            continue;
                        }
                        if (ack_seen[static_cast<size_t>(instrument_id)] != 0) continue;
                        if (!missing_sample.empty()) missing_sample += ", ";
                        missing_sample.append(entry->venue_sym, entry->venue_sym_len);
                        if (++missing_sample_n >= sample_limit) break;
                    }
                }
                if (missing_sample.empty()) {
                    log_warn("coinbase", "sub_ack",
                              "channel=%.*s requested=%zu acked=%zu missing=%zu unknown=%zu dup=%zu",
                              (int)name_sv.size(), name_sv.data(),
                              expected, acked, missing, unknown, duplicates);
                } else {
                    log_warn("coinbase", "sub_ack",
                              "channel=%.*s requested=%zu acked=%zu missing=%zu unknown=%zu dup=%zu missing_sample=[%s]",
                              (int)name_sv.size(), name_sv.data(),
                              expected, acked, missing, unknown, duplicates,
                              missing_sample.c_str());
                }
                if (log_l2_once) {
                    log_warn("coinbase", "l2_sub_ack",
                             "channel=%.*s acked=%zu missing=%zu unknown=%zu dup=%zu sample=[%s]",
                             (int)name_sv.size(), name_sv.data(),
                             acked, missing, unknown, duplicates, l2_sample.c_str());
                }
            }
        }
    }

    if (channel_count == 0) {
        static std::atomic<bool> logged_empty{false};
        bool expected = false;
        if (logged_empty.compare_exchange_strong(expected, true, std::memory_order_relaxed)) {
            log_warn("coinbase", "sub_ack", "channels=0 products=%zu (heartbeats-only ack)",
                      product_count);
            if (!raw_msg.empty()) {
                log_sub_ack_payload_once(raw_msg);
            }
        }
        if (!raw_msg.empty()) {
            log_sub_ack_payload_once(raw_msg);
        }
    }
}

} // namespace

void CoinbaseWsIn::handle_cdp_message(CoinbaseAdapter& adapter,
                                      ondemand::object& obj,
                                      std::string_view raw_msg) {
    std::string_view type_sv;
    auto type_field = obj.find_field_unordered(coinbase::kFieldType);
    if (!type_field.error()) {
        (void)type_field.get_string().get(type_sv);
        TypeKind type_kind = parse_type(type_sv);
        if (type_kind == TypeKind::Subscriptions) [[unlikely]] {
            handle_subscriptions_ack(adapter.state_, obj, raw_msg);
            return;
        }
        if (type_kind == TypeKind::Error) [[unlikely]] {
            std::string_view channel_sv;
            auto channel_field = obj.find_field_unordered(coinbase::kFieldChannel);
            if (!channel_field.error()) {
                (void)channel_field.get_string().get(channel_sv);
            }
            int sub_idx = coinbase_metrics::sub_channel_index(channel_sv);
            if (sub_idx >= 0) {
                coinbase_metrics::sub_errors[sub_idx].fetch_add(1, std::memory_order_relaxed);
            }
            std::string_view msg_sv;
            auto msg_field = obj.find_field_unordered(coinbase::kFieldMessage);
            if (!msg_field.error()) {
                (void)msg_field.get_string().get(msg_sv);
            }
            std::string_view reason_sv;
            auto reason_field = obj.find_field_unordered(coinbase::kFieldReason);
            if (!reason_field.error()) {
                (void)reason_field.get_string().get(reason_sv);
            }
            log_event("coinbase", "sub_error", "channel=%.*s msg=%.*s reason=%.*s payload=%.*s",
                      (int)channel_sv.size(), channel_sv.data(),
                      (int)msg_sv.size(), msg_sv.data(),
                      (int)reason_sv.size(), reason_sv.data(),
                      (int)raw_msg.size(), raw_msg.data());
            return;
        }
    }

    std::string_view channel_sv;
    auto channel_field = obj.find_field_unordered(coinbase::kFieldChannel);
    if (!channel_field.error()) {
        (void)channel_field.get_string().get(channel_sv);
    }

    ChannelKind channel = parse_channel(channel_sv);
    if (channel == ChannelKind::Subscriptions) [[unlikely]] {
        handle_subscriptions_ack(adapter.state_, obj, raw_msg);
        return;
    }
    if (channel == ChannelKind::User) [[unlikely]] {
        CoinbaseWsOut::handle_user_channel(adapter, obj);
        return;
    }

    int64_t seq_num = parse_seq_num(obj);

    // === Ticker Channel ===
    if (channel == ChannelKind::Ticker) {
        auto events_result = obj[coinbase::kFieldEvents].get_array();
        if (events_result.error()) [[unlikely]] return;

        for (auto event : events_result.value_unsafe()) {
            auto tickers_result = event["tickers"].get_array();
            if (tickers_result.error()) [[unlikely]] continue;

            uint64_t now_ns = mono_ns_fast();
            for (auto ticker : tickers_result.value_unsafe()) {
                auto pid_val = ticker["product_id"];
                std::string_view product_id = sj::od_get_string(pid_val);
                if (product_id.empty()) [[unlikely]] continue;

                const auto* entry = adapter.state_.sym_cache.lookup(product_id);
                if (!entry) [[unlikely]] {
                    record_unknown_product_id(channel_sv, product_id);
                    md_set_invalid(adapter.state_, -1, MdInvalidReason::NoSymbolMap, now_ns);
                    continue;
                }
                int32_t instrument_id = entry->instrument_id;
                if (md_is_unsupported(adapter.state_, instrument_id)) [[unlikely]] {
                    md_set_invalid(adapter.state_, instrument_id,
                                   MdInvalidReason::Unsupported, now_ns);
                    continue;
                }
                md_mark_supported(adapter.state_, instrument_id);
                adapter.check_md_sequence(instrument_id, seq_num, product_id, channel_sv, false, false);

                if (adapter.state_.cb_quote) [[likely]] {
                    venue_quote_t quote{};
                    adapter.init_quote(quote, product_id, entry);
                    quote.source = VENUE_QUOTE_SOURCE_WS;

                    quote.bid = sj::od_get_double(ticker["best_bid"]);
                    quote.ask = sj::od_get_double(ticker["best_ask"]);
                    quote.bid_size = sj::od_get_double(ticker["best_bid_quantity"]);
                    quote.ask_size = sj::od_get_double(ticker["best_ask_quantity"]);

                    if (quote.bid <= 0.0) {
                        md_set_invalid(adapter.state_, instrument_id,
                                       MdInvalidReason::MissingBid, now_ns);
                    } else if (quote.ask <= 0.0) {
                        md_set_invalid(adapter.state_, instrument_id,
                                       MdInvalidReason::MissingAsk, now_ns);
                    } else {
                        md_touch_quote(adapter.state_, instrument_id, now_ns);
                    }

                    quote.ts_local = tsc_cycles();
                    adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
                }
            }
        }
        return;
    }

    // === Market Trades Channel ===
    if (channel == ChannelKind::MarketTrades) {
        auto events_result = obj["events"].get_array();
        if (events_result.error()) [[unlikely]] return;

        for (auto event : events_result.value_unsafe()) {
            auto trades_result = event["trades"].get_array();
            if (trades_result.error()) [[unlikely]] continue;

            uint64_t now_ns = mono_ns_fast();
            for (auto trade : trades_result.value_unsafe()) {
                auto pid_val = trade["product_id"];
                std::string_view product_id = sj::od_get_string(pid_val);
                if (product_id.empty()) [[unlikely]] continue;

                const auto* entry = adapter.state_.sym_cache.lookup(product_id);
                if (!entry) [[unlikely]] {
                    record_unknown_product_id(channel_sv, product_id);
                    md_set_invalid(adapter.state_, -1, MdInvalidReason::NoSymbolMap, now_ns);
                    continue;
                }
                int32_t instrument_id = entry->instrument_id;
                if (md_is_unsupported(adapter.state_, instrument_id)) [[unlikely]] {
                    md_set_invalid(adapter.state_, instrument_id,
                                   MdInvalidReason::Unsupported, now_ns);
                    continue;
                }
                md_mark_supported(adapter.state_, instrument_id);
                adapter.check_md_sequence(instrument_id, seq_num, product_id, channel_sv, false, false);
                md_touch_trade(adapter.state_, instrument_id, now_ns);

                if (adapter.state_.cb_trade) [[likely]] {
                    venue_trade_t t{};
                    adapter.init_trade(t, product_id, entry);

                    t.price = sj::od_get_double(trade["price"]);
                    t.size = sj::od_get_double(trade["size"]);
                    auto side_val = trade["side"];
                    std::string_view side_sv = sj::od_get_string(side_val);
                    if (!side_sv.empty()) {
                        char c = side_sv[0];
                        t.is_buy = (c == 'B' || c == 'b') ? 1 : 0;
                    }
                    auto trade_id_val = trade["trade_id"];
                    std::string_view trade_id = sj::od_get_string(trade_id_val);
                    if (!trade_id.empty()) {
                        fast_parse::copy_to_buffer(trade_id, t.trade_id, sizeof(t.trade_id));
                    }

                    t.ts_local = tsc_cycles();
                    adapter.state_.cb_trade(&t, adapter.state_.cb_trade_user);
                }
            }
        }
        return;
    }

    // === Level2 Channel ===
    if (channel == ChannelKind::Level2 || channel == ChannelKind::L2Data) {
        if (!raw_msg.empty()) {
            log_first_l2_payload_once(raw_msg);
        }
        auto events_result = obj["events"].get_array();
        if (events_result.error()) [[unlikely]] return;

        for (auto event : events_result.value_unsafe()) {
            auto type_val = event["type"];
            std::string_view type_sv2 = sj::od_get_string(type_val);
            const bool is_snapshot = (type_sv2 == "snapshot");

            auto event_pid_val = event["product_id"];
            std::string_view product_id_sv = sj::od_get_string(event_pid_val);
            auto updates_result = event["updates"].get_array();
            if (updates_result.error()) [[unlikely]] continue;
            auto updates = updates_result.value_unsafe();

            const SymbolEntry* entry = nullptr;
            int32_t instrument_id = -1;
            hft::HftOrderBook* book_ptr = nullptr;
            hft::FullBook* back_ptr = nullptr;
            venue_quote_t quote{};
            bool emit_quote = false;
            bool skip_event = false;
            uint64_t now_ns = mono_ns_fast();

            for (auto update : updates) {
                if (!book_ptr) {
                    if (product_id_sv.empty()) {
                        auto update_pid_val = update["product_id"];
                        product_id_sv = sj::od_get_string(update_pid_val);
                        if (product_id_sv.empty()) [[unlikely]] {
                            continue;
                        }
                    }

                    entry = adapter.state_.sym_cache.lookup(product_id_sv);
                    if (!entry) [[unlikely]] {
                        record_unknown_product_id(channel_sv, product_id_sv);
                        md_set_invalid(adapter.state_, -1, MdInvalidReason::NoSymbolMap, now_ns);
                        skip_event = true;
                        break;
                    }
                    instrument_id = entry->instrument_id;
                    if (md_is_unsupported(adapter.state_, instrument_id)) [[unlikely]] {
                        md_set_invalid(adapter.state_, instrument_id,
                                       MdInvalidReason::Unsupported, now_ns);
                        skip_event = true;
                        break;
                    }
                    md_mark_supported(adapter.state_, instrument_id);
                    adapter.check_md_sequence(instrument_id, seq_num, product_id_sv, channel_sv,
                                              is_snapshot, true);

                    if (adapter.md_gap_active(instrument_id) && !is_snapshot) [[unlikely]] {
                        md_set_invalid(adapter.state_, instrument_id,
                                       MdInvalidReason::GapActive, now_ns);
                        md_touch_l2(adapter.state_, instrument_id, now_ns);
                        skip_event = true;
                        break;
                    }

                    if (entry) [[likely]] {
                        book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
                    }
                    if (!book_ptr) [[unlikely]] {
                        std::lock_guard<std::mutex> lock(adapter.state_.books_mtx);
                        book_ptr = &adapter.state_.get_or_create_book(product_id_sv);
                    }
                    if (!book_ptr) [[unlikely]] {
                        md_set_invalid(adapter.state_, instrument_id,
                                       MdInvalidReason::NoBook, now_ns);
                        skip_event = true;
                        break;
                    }

                    auto& book = *book_ptr;
                    back_ptr = &book.begin_write();
                    if (is_snapshot) [[unlikely]] {
                        back_ptr->clear();
                    }
                }

                auto side_val = update["side"];
                std::string_view side_sv = sj::od_get_string(side_val);
                if (side_sv.empty()) [[unlikely]] {
                    md_set_invalid(adapter.state_, instrument_id,
                                   MdInvalidReason::ParseFail, now_ns);
                    continue;
                }

                double px = sj::od_get_double(update["price_level"]);
                double qty = sj::od_get_double(update["new_quantity"]);

                char c = side_sv[0];
                if (c == 'b') {
                    back_ptr->set_bid(px, qty);
                } else if (c == 'o' || c == 'a') {
                    back_ptr->set_ask(px, qty);
                }
            }

            if (skip_event || !book_ptr) [[unlikely]] {
                if (book_ptr && back_ptr) {
                    book_ptr->end_write();
                }
                continue;
            }

            back_ptr->update_id++;
            if (is_snapshot) {
                back_ptr->ready = true;
            }
            book_ptr->end_write();

            const auto& updated = book_ptr->front();
            if (adapter.state_.cb_quote && updated.ready &&
                !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                adapter.init_quote(quote, product_id_sv, entry);
                quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                quote.bid = updated.best_bid();
                quote.bid_size = updated.best_bid_size();
                quote.ask = updated.best_ask();
                quote.ask_size = updated.best_ask_size();
                quote.ts_local = tsc_cycles();
                emit_quote = true;
                md_touch_quote(adapter.state_, instrument_id, now_ns);
            } else {
                if (!updated.ready) {
                    md_set_invalid(adapter.state_, instrument_id,
                                   MdInvalidReason::NotReady, now_ns);
                } else if (updated.bids_empty()) {
                    md_set_invalid(adapter.state_, instrument_id,
                                   MdInvalidReason::MissingBid, now_ns);
                } else if (updated.asks_empty()) {
                    md_set_invalid(adapter.state_, instrument_id,
                                   MdInvalidReason::MissingAsk, now_ns);
                }
            }
            md_touch_l2(adapter.state_, instrument_id, now_ns);

            if (is_snapshot) {
                adapter.clear_md_gap(instrument_id);
            }

            if (emit_quote) [[likely]] {
                adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
            }
        }
    }
}

void CoinbaseWsIn::handle_message(CoinbaseAdapter& adapter, std::string_view msg) {
    adapter.record_activity();

    if (adapter.state_.cb_message) [[unlikely]] {
        std::string msg_copy(msg);
        adapter.state_.cb_message(adapter.state_.venue_id, msg_copy.c_str(), adapter.state_.cb_message_user);
    }

    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    size_t buf_cap = ws_buf.capacity();
    auto doc_result = parser.iterate(buf, msg.size(), buf_cap);
    if (doc_result.error()) [[unlikely]] return;
    auto doc = std::move(doc_result).value_unsafe();
    auto obj_result = doc.get_object();
    if (obj_result.error()) [[unlikely]] return;

    auto obj = obj_result.value_unsafe();
    CoinbaseWsIn::handle_cdp_message(adapter, obj, msg);
}

} // namespace adapter
