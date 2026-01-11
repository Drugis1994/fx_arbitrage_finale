#include "okx_adapter.h"
#include "okx_ws_input.h"
#include "orderbook/orderbook_checksum.h"
#include "test_framework.h"

#include <string>
#include <vector>
#include <cstring>
#include <algorithm>

using namespace adapter;

namespace {

struct QuoteCapture {
    double bid{0.0};
    double ask{0.0};
    double bid_sz{0.0};
    double ask_sz{0.0};
    bool seen{false};
};

void on_quote_capture(const venue_quote_t* quote, void* user) {
    if (!quote || !user) return;
    auto* cap = static_cast<QuoteCapture*>(user);
    cap->bid = quote->bid;
    cap->ask = quote->ask;
    cap->bid_sz = quote->bid_size;
    cap->ask_sz = quote->ask_size;
    cap->seen = true;
}

void init_okx_adapter(OkxAdapter& adapter, const char* symbol) {
    auto& state = adapter.get_state();
    state.venue_id = params::venues::okx::DEFAULT_VENUE_ID;
    state.preallocate_books(1);
    state.sym_cache.add(symbol, symbol, 0, state.venue_id);
    state.link_book_to_symbol(0, symbol);
}

std::string make_books_msg(const char* action,
                           const char* channel,
                           const char* inst_id,
                           int64_t prev_seq,
                           uint64_t seq_id,
                           const char* bids,
                           const char* asks,
                           bool include_checksum,
                           int64_t checksum) {
    char buf[2048];
    if (include_checksum) {
        snprintf(buf, sizeof(buf),
                 R"({"arg":{"channel":"%s","instId":"%s"},"action":"%s","data":[{"bids":%s,"asks":%s,"seqId":"%llu","prevSeqId":"%lld","checksum":"%lld"}]})",
                 channel, inst_id, action, bids, asks,
                 (unsigned long long)seq_id,
                 (long long)prev_seq,
                 (long long)checksum);
    } else {
        snprintf(buf, sizeof(buf),
                 R"({"arg":{"channel":"%s","instId":"%s"},"action":"%s","data":[{"bids":%s,"asks":%s,"seqId":"%llu","prevSeqId":"%lld"}]})",
                 channel, inst_id, action, bids, asks,
                 (unsigned long long)seq_id,
                 (long long)prev_seq);
    }
    return std::string(buf);
}

uint32_t crc32_ref(const uint8_t* data, size_t len) {
    uint32_t crc = 0xFFFFFFFFu;
    for (size_t i = 0; i < len; ++i) {
        crc ^= data[i];
        for (int j = 0; j < 8; ++j) {
            uint32_t mask = -(crc & 1u);
            crc = (crc >> 1) ^ (0xEDB88320u & mask);
        }
    }
    return crc ^ 0xFFFFFFFFu;
}

int32_t okx_checksum_ref(const hft::FullBook& book) {
    const size_t levels = std::min({static_cast<size_t>(book.bid_count),
                                    static_cast<size_t>(book.ask_count),
                                    orderbook_checksum::OKX_CHECKSUM_LEVELS});
    std::string s;
    s.reserve(256);
    bool first = true;

    for (size_t i = 0; i < levels; ++i) {
        auto append_field = [&](std::string_view sv) {
            if (!first) {
                s.push_back(':');
            } else {
                first = false;
            }
            s.append(sv.data(), sv.size());
        };

        append_field(fast_fmt::price(book.bid_prices[i]));
        append_field(fast_fmt::qty(book.bid_qtys[i]));
        append_field(fast_fmt::price(book.ask_prices[i]));
        append_field(fast_fmt::qty(book.ask_qtys[i]));
    }

    uint32_t crc = crc32_ref(reinterpret_cast<const uint8_t*>(s.data()), s.size());
    return static_cast<int32_t>(crc);
}

}  // namespace

int main() {
    TestResults results;
    TEST_HEADER("OKX Order Book Sequencing + Checksum");

    OkxAdapter adapter;
    init_okx_adapter(adapter, "BTC-USDT");

    auto& state = adapter.get_state();
    auto* book = state.get_book_fast(0);
    if (!book) {
        results.fail("book_allocation");
        results.summary();
        return results.exit_code();
    }

    TEST_SECTION("Checksum");
    hft::FullBook tmp;
    tmp.set_bid(100.0, 1.0);
    tmp.set_bid(99.0, 2.0);
    tmp.set_ask(101.0, 1.5);
    tmp.set_ask(102.0, 3.0);
    tmp.ready = true;

    int32_t checksum_fast = orderbook_checksum::okx_checksum(tmp);
    int32_t checksum_ref = okx_checksum_ref(tmp);
    results.check(checksum_fast == checksum_ref, "okx_checksum_matches_reference");

    TEST_SECTION("Sequence Handling");
    const char* bids_snap = R"([["100","1"],["99","2"]])";
    const char* asks_snap = R"([["101","1.5"],["102","3"]])";

    std::string snap = make_books_msg("snapshot", "books", "BTC-USDT", -1, 100,
                                      bids_snap, asks_snap, false, 0);
    OkxWsIn::handle_message(adapter, snap);

    const auto& after_snap = book->front();
    results.check(after_snap.ready, "snapshot_ready");
    results.check(after_snap.update_id == 100, "snapshot_seq_id");
    results.check(after_snap.best_bid() == 100.0 && after_snap.best_ask() == 101.0,
                  "snapshot_top_levels");

    hft::FullBook expected = after_snap;
    expected.set_bid(100.5, 1.2);
    expected.set_ask(101.0, 0.0);
    expected.set_ask(101.2, 1.1);
    expected.ready = true;

    int32_t update_checksum = orderbook_checksum::okx_checksum(expected);
    const char* bids_upd = R"([["100.5","1.2"]])";
    const char* asks_upd = R"([["101.0","0"],["101.2","1.1"]])";
    std::string update = make_books_msg("update", "books", "BTC-USDT", 100, 101,
                                        bids_upd, asks_upd, true, update_checksum);
    OkxWsIn::handle_message(adapter, update);

    const auto& after_update = book->front();
    results.check(after_update.ready, "update_ready");
    results.check(after_update.update_id == 101, "update_seq_id");
    results.check(after_update.best_bid() == 100.5 && after_update.best_ask() == 101.2,
                  "update_top_levels");

    std::string keepalive = make_books_msg("update", "books", "BTC-USDT", 101, 101,
                                           "[]", "[]", false, 0);
    OkxWsIn::handle_message(adapter, keepalive);
    const auto& after_keepalive = book->front();
    results.check(after_keepalive.ready, "keepalive_ready");
    results.check(after_keepalive.update_id == 101, "keepalive_seq_id");

    state.last_md_resync_ns.store(0, std::memory_order_relaxed);
    std::string gap = make_books_msg("update", "books", "BTC-USDT", 99, 102,
                                     bids_upd, asks_upd, false, 0);
    OkxWsIn::handle_message(adapter, gap);
    const auto& after_gap = book->front();
    results.check(!after_gap.ready, "gap_resync_triggers_clear");

    // Re-seed snapshot for reset test
    state.last_md_resync_ns.store(0, std::memory_order_relaxed);
    OkxWsIn::handle_message(adapter, snap);
    const auto& reseeded = book->front();
    results.check(reseeded.ready, "resync_snapshot_ready");

    state.last_md_resync_ns.store(0, std::memory_order_relaxed);
    std::string reset = make_books_msg("update", "books", "BTC-USDT", 200, 199,
                                       bids_upd, asks_upd, false, 0);
    OkxWsIn::handle_message(adapter, reset);
    const auto& after_reset = book->front();
    results.check(!after_reset.ready, "seq_reset_triggers_clear");

    TEST_SECTION("BBO-TBT");
    QuoteCapture cap;
    state.cb_quote = on_quote_capture;
    state.cb_quote_user = &cap;

    const char* bbo_msg =
        R"({"arg":{"channel":"bbo-tbt","instId":"BTC-USDT"},"data":[{"bids":[["100.0","1.0","0","1"]],"asks":[["100.5","2.0","0","1"]],"ts":"1700000000000"}]})";
    OkxWsIn::handle_message(adapter, bbo_msg);
    results.check(cap.seen, "bbo_quote_emitted");
    results.check(cap.bid == 100.0 && cap.ask == 100.5, "bbo_prices");

    results.summary();
    return results.exit_code();
}
