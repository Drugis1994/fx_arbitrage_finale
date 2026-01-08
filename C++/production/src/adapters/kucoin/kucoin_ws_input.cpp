#include "kucoin_ws_input.h"
#include "kucoin_adapter.h"
#include "parsing/fast_parser.h"
#include "utils/timer.h"

#include <simdjson.h>

using namespace simdjson;

namespace adapter {

void KucoinWsIn::handle_message(KucoinAdapter& adapter, std::string_view msg) {
    adapter.record_activity();
    const uint64_t now_cycles = tsc_cycles();

    adapter.emit_ws_message(msg);

    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    auto parse_result = parser.parse(buf, msg.size());
    if (parse_result.error()) [[unlikely]] return;
    doc = parse_result.value();

    if (!doc.is_object()) [[unlikely]] return;

    std::string_view type_sv;
    auto type_result = doc["type"];
    if (!type_result.error() && type_result.is_string()) [[likely]] {
        type_sv = type_result.get_string().value();
    }

    if (type_sv == "pong" || type_sv == "welcome" || type_sv == "ack") [[unlikely]] return;
    if (type_sv == "error") [[unlikely]] {
        auto data_result = doc["data"];
        if (!data_result.error() && data_result.is_string()) {
            std::string err_msg(data_result.get_string().value());
            adapter.emit_error(err_msg.c_str());
        }
        return;
    }
    if (type_sv != "message") [[unlikely]] return;

    std::string_view topic_sv;
    auto topic_result = doc["topic"];
    if (!topic_result.error() && topic_result.is_string()) [[likely]] {
        topic_sv = topic_result.get_string().value();
    }
    if (topic_sv.empty()) [[unlikely]] return;

    auto data_result = doc["data"];
    if (data_result.error() || !data_result.is_object()) [[unlikely]] return;
    dom::object data = data_result.get_object().value();

    static constexpr std::string_view PREFIX_TICKER = "/market/ticker:";
    static constexpr std::string_view PREFIX_MATCH = "/market/match:";
    static constexpr std::string_view PREFIX_DEPTH = "/spotMarket/level2Depth";

    if (topic_sv.size() > PREFIX_TICKER.size() &&
        topic_sv.compare(0, PREFIX_TICKER.size(), PREFIX_TICKER) == 0) {
        if (!adapter.state_.cb_quote) [[unlikely]] return;

        std::string_view sym_sv = topic_sv.substr(PREFIX_TICKER.size());
        const auto* entry = adapter.state_.sym_cache.lookup(sym_sv);

        venue_quote_t quote{};
        adapter.init_quote(quote, sym_sv, entry);
        quote.source = VENUE_QUOTE_SOURCE_WS;
        std::string_view sv;
        if (!data["bestBid"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid);
        if (!data["bestBidSize"].get_string().get(sv)) fast_parse::parse_double(sv, quote.bid_size);
        if (!data["bestAsk"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask);
        if (!data["bestAskSize"].get_string().get(sv)) fast_parse::parse_double(sv, quote.ask_size);
        quote.ts_local_cycles = now_cycles;
        adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
    }
    else if (topic_sv.size() > PREFIX_MATCH.size() &&
             topic_sv.compare(0, PREFIX_MATCH.size(), PREFIX_MATCH) == 0) {
        if (!adapter.state_.cb_trade) [[unlikely]] return;

        std::string_view sym_sv;
        if (data["symbol"].get_string().get(sym_sv)) [[unlikely]] return;
        const auto* entry = adapter.state_.sym_cache.lookup(sym_sv);

        venue_trade_t trade{};
        adapter.init_trade(trade, sym_sv, entry);

        std::string_view sv;
        if (!data["price"].get_string().get(sv)) fast_parse::parse_double(sv, trade.price);
        if (!data["size"].get_string().get(sv)) fast_parse::parse_double(sv, trade.size);
        if (!data["side"].get_string().get(sv)) trade.is_buy = (sv == "buy") ? 1 : 0;
        if (!data["tradeId"].get_string().get(sv)) {
            fast_parse::copy_to_buffer(sv, trade.trade_id, sizeof(trade.trade_id));
        }
        trade.ts_local_cycles = now_cycles;
        adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);
    }
    else if (topic_sv.size() > PREFIX_DEPTH.size() &&
             topic_sv.compare(0, PREFIX_DEPTH.size(), PREFIX_DEPTH) == 0) {
        size_t pos = topic_sv.rfind(':');
        if (pos == std::string_view::npos) [[unlikely]] return;
        std::string_view sym_sv = topic_sv.substr(pos + 1);
        if (sym_sv.empty()) [[unlikely]] return;

        const auto* entry = adapter.state_.sym_cache.lookup(sym_sv);
        // HOT PATH: Use string_view for book lookup (transparent hash, no allocation)
        // Only allocate std::string on cold path (resync) where c_str() is needed

        venue_quote_t quote{};
        venue_depth_t depth{};
        bool emit_quote = false;
        bool emit_depth = false;
        bool need_resync = false;
        size_t depth_bids = 0;
        size_t depth_asks = 0;
        uint64_t seq_end = 0;
        bool have_seq_end = false;

        auto parse_u64 = [](simdjson_result<dom::element> elem, uint64_t* out) -> bool {
            if (elem.error()) return false;
            if (!out) return false;
            uint64_t v = 0;
            auto e = elem.value_unsafe();
            if (!e.get_uint64().get(v)) {
                *out = v;
                return true;
            }
            std::string_view sv;
            if (!e.get_string().get(sv) && fast_parse::parse_uint64(sv, v)) {
                *out = v;
                return true;
            }
            return false;
        };

        // HOT PATH FIX: Minimize mutex scope to only map lookup
        // Uses transparent hash - string_view lookup without allocation
        hft::HftOrderBook* book_ptr = nullptr;
        if (entry) [[likely]] {
            book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
        }
        if (!book_ptr) [[unlikely]] {
            return;
        }
        auto& book = *book_ptr;

        {
            uint64_t seq_start = 0;
            bool have_seq_start = parse_u64(data["sequenceStart"], &seq_start);
            have_seq_end = parse_u64(data["sequenceEnd"], &seq_end);

            const auto& front = book.front();
            if (front.ready && have_seq_start && have_seq_end && front.update_id > 0) {
                if (seq_start > front.update_id + 1) {
                    need_resync = true;
                } else if (seq_end <= front.update_id) {
                    need_resync = true;
                }
            }

            if (need_resync) {
                book.clear();
            } else {
                auto& back = book.begin_write();
                back.clear();

                auto parse_level = [](simdjson::dom::element lvl, double& px, double& qty) -> bool {
                    if (!lvl.is_array()) return false;
                    dom::array level_arr = lvl.get_array().value();
                    if (level_arr.size() < 2) return false;
                    auto px_elem = level_arr.at(0);
                    auto qty_elem = level_arr.at(1);
                    if (!px_elem.is_string() || !qty_elem.is_string()) return false;
                    fast_parse::parse_double(px_elem.get_string().value(), px);
                    fast_parse::parse_double(qty_elem.get_string().value(), qty);
                    return true;
                };

                hft::ob::ScratchBook scratch;
                scratch.reset();

                auto bids_result = data["bids"];
                if (!bids_result.error() && bids_result.is_array()) [[likely]] {
                    for (auto lvl : bids_result.get_array().value()) {
                        double px = 0.0, qty = 0.0;
                        if (!parse_level(lvl, px, qty)) continue;
                        if (qty <= 0.0) continue;
                        if (!scratch.bids.push(px, qty)) {
                            need_resync = true;
                            break;
                        }
                    }
                }
                auto asks_result = data["asks"];
                if (!asks_result.error() && asks_result.is_array() && !need_resync) [[likely]] {
                    for (auto lvl : asks_result.get_array().value()) {
                        double px = 0.0, qty = 0.0;
                        if (!parse_level(lvl, px, qty)) continue;
                        if (qty <= 0.0) continue;
                        if (!scratch.asks.push(px, qty)) {
                            need_resync = true;
                            break;
                        }
                    }
                }

                if (need_resync) {
                    back.clear();
                    back.ready = false;
                    back.update_id = 0;
                    book.end_write();
                    book.mark_gap(now_cycles);
                } else {
                    back.apply_snapshot(scratch);
                    back.ready = (scratch.bids.count > 0 && scratch.asks.count > 0);
                    if (have_seq_end) back.update_id = seq_end;
                    book.end_write();
                    book.mark_snapshot(have_seq_end ? seq_end : 0, now_cycles);

                    depth_bids = scratch.bids.count;
                    depth_asks = scratch.asks.count;

                    const auto& updated = book.front();
                    if (adapter.state_.cb_quote && !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
                        adapter.init_quote(quote, sym_sv, entry);
                        quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
                        quote.bid = updated.best_bid();
                        quote.bid_size = updated.best_bid_size();
                        quote.ask = updated.best_ask();
                        quote.ask_size = updated.best_ask_size();
                        quote.ts_local_cycles = now_cycles;
                        emit_quote = true;
                    }
                }
            }
        }

        if (!need_resync && adapter.state_.cb_depth) [[likely]] {
            adapter.init_depth(depth, sym_sv, entry);
            depth.is_snapshot = 1;
            depth.update_id = have_seq_end ? seq_end : 0;
            depth.ts_local_cycles = now_cycles;
            depth.n_bids = depth_bids;
            depth.n_asks = depth_asks;
            emit_depth = true;
        }

        if (need_resync) {
            // Cold path: only allocate string when c_str() is needed
            adapter.request_book_resync("kucoin_seq_gap", std::string(sym_sv).c_str());
        } else if (emit_quote) [[likely]] {
            adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
        }
        if (emit_depth) {
            adapter.state_.cb_depth(&depth, adapter.state_.cb_depth_user);
        }
    }
}

} // namespace adapter
