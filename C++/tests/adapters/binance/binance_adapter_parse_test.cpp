#include "binance_adapter.h"

#include <cassert>
#include <string_view>
#include <vector>

using namespace adapter;

namespace {
int g_trade_count = 0;
int g_quote_count = 0;
int g_depth_count = 0;

void on_trade(const venue_trade_t*, void*) { g_trade_count++; }
void on_quote(const venue_quote_t*, void*) { g_quote_count++; }
void on_depth(const venue_depth_t*, void*) { g_depth_count++; }
}  // namespace

int main() {
    BinanceAdapter adapter;
    auto& state = adapter.get_state();
    state.venue_id = 1;
    state.depth_levels = 5;

    state.cb_trade = on_trade;
    state.cb_quote = on_quote;
    state.cb_depth = on_depth;

    state.sym_cache.add("BTC/USDT", "BTCUSDT", 0, state.venue_id);
    state.preallocate_books(1);
    state.link_book_to_symbol(0, "BTCUSDT");

    std::vector<std::string> symbols = {"BTC/USDT"};
    adapter.build_subscribe_payload(symbols, CHANNEL_QUOTES | CHANNEL_TRADES | CHANNEL_DEPTH);

    adapter.handle_ws_message(R"({"stream":"btcusdt@depth5@100ms","data":{"lastUpdateId":123,"bids":[["100.0","1.0"],["99.5","2.0"]],"asks":[["100.5","1.5"],["101.0","0.5"]]}})");
    assert(g_depth_count == 1);

    adapter.handle_ws_message(R"({"e":"depthUpdate","E":123,"s":"BTCUSDT","U":10,"u":11,"b":[["100.0","1.0"]],"a":[["100.5","1.5"]]})");
    assert(g_depth_count == 2);

    adapter.handle_ws_message(R"({"e":"aggTrade","s":"BTCUSDT","p":"100.0","q":"0.1","m":true,"t":123,"T":456})");
    assert(g_trade_count == 1);

    adapter.handle_ws_message(R"({"u":123,"s":"BTCUSDT","b":"100.0","B":"1.0","a":"100.5","A":"2.0","E":456})");
    assert(g_quote_count >= 1);

    return 0;
}
