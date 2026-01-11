#include "kraken_adapter.h"
#include "kraken_ws_utils.h"
#include "kraken_ws_protocol.h"
#include "kraken_ws_user_stream.h"
#include "fast_order_json.h"
#include "core/venue/venue_types.h"
#include "test_framework.h"

#include <cmath>
#include <simdjson.h>

using namespace adapter;

namespace {

struct QuoteCapture {
    venue_quote_t last{};
    int count{0};
};

struct TradeCapture {
    venue_trade_t last{};
    int count{0};
};

void on_quote(const venue_quote_t* q, void* user) {
    auto* cap = static_cast<QuoteCapture*>(user);
    if (!cap || !q) return;
    cap->last = *q;
    cap->count += 1;
}

void on_trade(const venue_trade_t* t, void* user) {
    auto* cap = static_cast<TradeCapture*>(user);
    if (!cap || !t) return;
    cap->last = *t;
    cap->count += 1;
}

} // namespace

int main() {
    TestResults tr;

    KrakenAdapter adapter;
    auto& state = adapter.get_state();
    state.venue_id = 2;
    state.sym_cache.add("BTC/USD", "XBT/USD", 0, state.venue_id);

    // Ping payloads
    tr.check(kraken_ws_ping_payload(kraken_ws_version("wss://ws.kraken.com")) ==
                 std::string_view(R"({"event":"ping"})"),
             "v1 ping payload");
    tr.check(kraken_ws_ping_payload(kraken_ws_version("wss://ws.kraken.com/v2")) ==
                 std::string_view(R"({"method":"ping"})"),
             "v2 ping payload");

    // v1 subscribe payload (spread/book/trade)
    state.ws_url = "wss://ws.kraken.com";
    std::string v1 = adapter.build_subscribe_payload(
        {"BTC/USD"}, CHANNEL_QUOTES | CHANNEL_DEPTH | CHANNEL_TRADES);
    tr.check(v1.find("\"event\":\"subscribe\"") != std::string::npos, "v1 subscribe event");
    tr.check(v1.find("\"name\":\"spread\"") != std::string::npos, "v1 quotes spread");
    tr.check(v1.find("\"name\":\"book\"") != std::string::npos, "v1 depth book");
    tr.check(v1.find("\"name\":\"trade\"") != std::string::npos, "v1 trades");

    // v2 subscribe payload (ticker/book/trade)
    state.ws_url = "wss://ws.kraken.com/v2";
    std::string v2 = adapter.build_subscribe_payload(
        {"BTC/USD"}, CHANNEL_QUOTES | CHANNEL_DEPTH | CHANNEL_TRADES);
    tr.check(v2.find("\"method\":\"subscribe\"") != std::string::npos, "v2 subscribe method");
    tr.check(v2.find("\"channel\":\"ticker\"") != std::string::npos, "v2 quotes ticker");
    tr.check(v2.find("\"event_trigger\":\"bbo\"") != std::string::npos, "v2 bbo trigger");
    tr.check(v2.find("\"channel\":\"book\"") != std::string::npos, "v2 depth book");
    tr.check(v2.find("\"channel\":\"trade\"") != std::string::npos, "v2 trades");

    // v1 spread parsing
    QuoteCapture qc{};
    state.cb_quote = on_quote;
    state.cb_quote_user = &qc;
    adapter.handle_ws_message(
        R"([0,["30000.1","30001.2","1697035850.1234","1.5","2.0"],"spread","XBT/USD"])");
    tr.check(qc.count == 1, "v1 spread quote");
    tr.check(qc.last.bid == 30000.1 && qc.last.ask == 30001.2, "v1 spread prices");
    tr.check(qc.last.bid_size == 1.5 && qc.last.ask_size == 2.0, "v1 spread sizes");
    tr.check(qc.last.ts_exchange > 0, "v1 spread timestamp");

    // v2 ticker parsing (BBO)
    qc = {};
    state.cb_quote_user = &qc;
    adapter.handle_ws_message(
        R"({"channel":"ticker","type":"update","data":[{"symbol":"XBT/USD","bid":30000.1,"bid_qty":0.5,"ask":30001.2,"ask_qty":0.8}]})");
    tr.check(qc.count == 1, "v2 ticker quote");
    tr.check(qc.last.bid == 30000.1 && qc.last.ask == 30001.2, "v2 ticker prices");
    tr.check(qc.last.bid_size == 0.5 && qc.last.ask_size == 0.8, "v2 ticker sizes");

    // v2 trade parsing
    TradeCapture tc{};
    state.cb_trade = on_trade;
    state.cb_trade_user = &tc;
    adapter.handle_ws_message(
        R"({"channel":"trade","type":"update","data":[{"symbol":"XBT/USD","side":"buy","price":30000.5,"qty":0.25,"trade_id":123,"timestamp":"2023-09-25T07:49:37.708706Z"}]})");
    tr.check(tc.count == 1, "v2 trade");
    tr.check(tc.last.price == 30000.5 && tc.last.size == 0.25, "v2 trade fields");
    tr.check(tc.last.is_buy == 1, "v2 trade side");
    tr.check(tc.last.ts_exchange > 0, "v2 trade timestamp");

    TEST_SECTION("Kraken Private WS");
    {
        char buf[params::buffers::FAST_ORDER_JSON_BUFFER];
        int len = fast_json::build_kraken_ioc_order(
            buf,
            42,
            "XBT/USD",
            "buy",
            1.25,
            30000.5,
            "tok",
            "0123456789abcdef"
        );
        std::string_view order_msg(buf, static_cast<size_t>(len));
        tr.check(order_msg == std::string_view(
                     R"({"method":"add_order","params":{"order_type":"limit","side":"buy","order_qty":1.25,"symbol":"XBT/USD","token":"tok","limit_price":30000.5,"time_in_force":"ioc","cl_ord_id":"0123456789abcdef"},"req_id":42})"),
                 "add_order JSON builder");

        len = fast_json::build_kraken_cancel_after(buf, 7, 10, "tok");
        std::string_view cancel_msg(buf, static_cast<size_t>(len));
        tr.check(cancel_msg == std::string_view(
                     R"({"method":"cancel_after","params":{"timeout":10,"token":"tok"},"req_id":7})"),
                 "cancel_after JSON builder");
    }

    TEST_SECTION("Kraken Executions Dispatch");
    {
        KrakenWsUserStream user_stream;
        user_stream.set_venue_id(2);

        async_order_t order{};
        async_order_status_store(&order, ASYNC_ORDER_PENDING);

        bool cb_called = false;
        auto on_done = [](async_order_t*, void* user) {
            *static_cast<bool*>(user) = true;
        };

        user_stream.register_async_order("0123456789abcdef", "XBT/USD", 1,
                                         &order, on_done, &cb_called);

        simdjson::ondemand::parser parser;
        simdjson::padded_string partial_msg(std::string_view(
            R"({"channel":"executions","data":[{"cl_ord_id":"0123456789abcdef","order_id":"OID123","symbol":"XBT/USD","side":"buy","exec_type":"trade","order_status":"partially_filled","last_qty":0.5,"last_price":30000.5,"cum_qty":0.5,"avg_price":30000.5,"fees":[{"asset":"USD","qty":0.1}],"trade_id":"T1"}]})"));
        simdjson::ondemand::document partial_doc;
        auto partial_rc = parser.iterate(partial_msg).get(partial_doc);
        tr.check(partial_rc == simdjson::SUCCESS, "executions parse partial");
        if (partial_rc == simdjson::SUCCESS) {
            user_stream.handle_message(partial_doc);
        }

        tr.check(async_order_status_load(&order) == ASYNC_ORDER_PARTIAL, "executions partial status");
        tr.check(!cb_called, "executions partial callback");
        tr.check(std::fabs(order.fill.size - 0.5) < 1e-9, "executions partial size");
        tr.check(std::fabs(order.fill.price - 30000.5) < 1e-9, "executions partial price");

        simdjson::padded_string filled_msg(std::string_view(
            R"({"channel":"executions","data":[{"cl_ord_id":"0123456789abcdef","order_id":"OID123","symbol":"XBT/USD","side":"buy","exec_type":"filled","order_status":"filled","cum_qty":1.0,"avg_price":30000.25,"fees":[{"asset":"USD","qty":0.2}],"trade_id":"T2"}]})"));
        simdjson::ondemand::document filled_doc;
        auto filled_rc = parser.iterate(filled_msg).get(filled_doc);
        tr.check(filled_rc == simdjson::SUCCESS, "executions parse filled");
        if (filled_rc == simdjson::SUCCESS) {
            user_stream.handle_message(filled_doc);
        }

        tr.check(async_order_status_load(&order) == ASYNC_ORDER_FILLED, "executions filled status");
        tr.check(cb_called, "executions filled callback");
        tr.check(std::fabs(order.fill.size - 1.0) < 1e-9, "executions filled size");
        tr.check(std::fabs(order.fill.price - 30000.25) < 1e-9, "executions filled price");
    }

    TEST_SECTION("Order Correlation");
    {
        kraken::ws::OrderCorrelation corr;
        corr.init(123);
        tr.check(corr.req_id == 123, "correlation req_id");
        auto id = corr.client_id.view();
        tr.check(id.size() == kraken::ws::ClientOrderId::kLen, "correlation id length");
        bool hex = true;
        for (char c : id) {
            if (!((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))) {
                hex = false;
                break;
            }
        }
        tr.check(hex, "correlation id hex");

        kraken::ws::ClientOrderId id2;
        id2.generate();
        tr.check(id2.view() != id, "correlation id unique");
    }

    tr.summary();
    return tr.exit_code();
}
