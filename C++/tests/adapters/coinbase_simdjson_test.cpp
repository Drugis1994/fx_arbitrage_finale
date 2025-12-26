// coinbase_simdjson_test.cpp - Test simdjson parsing for Coinbase adapter
// Refactored to use common test harness (~160 lines, down from 365)

#include "common/simdjson_test_harness.h"

using namespace simdjson;
using namespace simdjson_harness;

// Sample Coinbase WebSocket messages (CDP format)
const std::vector<std::string> TEST_MESSAGES = {
    // CDP ticker update
    R"({"channel":"ticker","events":[{"type":"update","tickers":[{"product_id":"BTC-USD","price":"42150.50","best_bid":"42149.00","best_bid_quantity":"1.5","best_ask":"42151.00","best_ask_quantity":"2.0"}]}]})",
    // CDP trade (market_trades)
    R"({"channel":"market_trades","events":[{"type":"update","trades":[{"product_id":"ETH-USD","price":"2250.75","size":"5.25","side":"BUY","trade_id":"123456789"}]}]})",
    // CDP L2 snapshot
    R"({"channel":"l2_data","events":[{"type":"snapshot","product_id":"BTC-USD","updates":[{"side":"bid","price_level":"42149.00","new_quantity":"1.5"},{"side":"ask","price_level":"42151.00","new_quantity":"2.0"}]}]})",
    // CDP L2 update
    R"({"channel":"l2_data","events":[{"type":"update","product_id":"BTC-USD","updates":[{"side":"bid","price_level":"42148.00","new_quantity":"0.75"}]}]})",
};

const char* MSG_TYPES[] = {"CDP ticker", "CDP trade", "CDP L2 snapshot", "CDP L2 update"};

struct CoinbaseData {
    std::string channel, type, product_id;
    double price = 0, bid = 0, bid_size = 0, ask = 0, ask_size = 0;
    double trade_price = 0, trade_size = 0;
    std::string trade_side, trade_id;
    std::vector<std::tuple<std::string, double, double>> book_updates; // side, price, qty
    bool is_snapshot = false;
};

struct CoinbaseParser {
    void parse_nlohmann(const std::string& msg, CoinbaseData& out) {
        auto j = json::parse(msg);

        if (j.contains("channel") && j.contains("events")) {
            out.channel = j["channel"].get<std::string>();
            auto& events = j["events"];
            if (events.empty()) return;
            auto& event = events[0];
            if (event.contains("type")) {
                out.type = event["type"].get<std::string>();
                out.is_snapshot = (out.type == "snapshot");
            }

            if (out.channel == "ticker" && event.contains("tickers") && !event["tickers"].empty()) {
                auto& ticker = event["tickers"][0];
                out.product_id = ticker["product_id"].get<std::string>();
                out.price = std::stod(ticker["price"].get<std::string>());
                out.bid = std::stod(ticker["best_bid"].get<std::string>());
                out.bid_size = std::stod(ticker["best_bid_quantity"].get<std::string>());
                out.ask = std::stod(ticker["best_ask"].get<std::string>());
                out.ask_size = std::stod(ticker["best_ask_quantity"].get<std::string>());
            } else if (out.channel == "market_trades" && event.contains("trades") && !event["trades"].empty()) {
                auto& trade = event["trades"][0];
                out.product_id = trade["product_id"].get<std::string>();
                out.trade_price = std::stod(trade["price"].get<std::string>());
                out.trade_size = std::stod(trade["size"].get<std::string>());
                out.trade_side = trade["side"].get<std::string>();
                out.trade_id = trade["trade_id"].get<std::string>();
            } else if (out.channel == "l2_data" && event.contains("updates")) {
                if (event.contains("product_id")) out.product_id = event["product_id"].get<std::string>();
                for (auto& upd : event["updates"]) {
                    out.book_updates.push_back({upd["side"].get<std::string>(),
                        std::stod(upd["price_level"].get<std::string>()),
                        std::stod(upd["new_quantity"].get<std::string>())});
                }
            }
        }
    }

    void parse_simdjson(const std::string& msg, CoinbaseData& out) {
        auto& parser = get_dom_parser();
        auto parse_result = parser.parse(msg);
        if (parse_result.error()) return;
        dom::element doc = parse_result.value();

        std::string_view sv;
        auto channel_r = doc["channel"];

        if (!channel_r.error() && channel_r.is_string()) {
            out.channel = std::string(channel_r.get_string().value());
            auto events_r = doc["events"];
            if (events_r.error() || !events_r.is_array()) return;
            dom::array events = events_r.get_array().value();
            if (events.size() == 0) return;

            dom::element event_elem = *events.begin();
            if (!event_elem.is_object()) return;
            dom::object event = event_elem.get_object().value();

            if (!event["type"].get_string().get(sv)) {
                out.type = std::string(sv);
                out.is_snapshot = (sv == "snapshot");
            }

            if (out.channel == "ticker") {
                auto tickers_r = event["tickers"];
                if (tickers_r.error() || !tickers_r.is_array()) return;
                dom::array tickers = tickers_r.get_array().value();
                if (tickers.size() == 0) return;
                dom::object ticker = (*tickers.begin()).get_object().value();
                if (!ticker["product_id"].get_string().get(sv)) out.product_id = std::string(sv);
                if (!ticker["price"].get_string().get(sv)) fast_parse::parse_double(sv, out.price);
                if (!ticker["best_bid"].get_string().get(sv)) fast_parse::parse_double(sv, out.bid);
                if (!ticker["best_bid_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, out.bid_size);
                if (!ticker["best_ask"].get_string().get(sv)) fast_parse::parse_double(sv, out.ask);
                if (!ticker["best_ask_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, out.ask_size);
            } else if (out.channel == "market_trades") {
                auto trades_r = event["trades"];
                if (trades_r.error() || !trades_r.is_array()) return;
                dom::array trades = trades_r.get_array().value();
                if (trades.size() == 0) return;
                dom::object trade = (*trades.begin()).get_object().value();
                if (!trade["product_id"].get_string().get(sv)) out.product_id = std::string(sv);
                if (!trade["price"].get_string().get(sv)) fast_parse::parse_double(sv, out.trade_price);
                if (!trade["size"].get_string().get(sv)) fast_parse::parse_double(sv, out.trade_size);
                if (!trade["side"].get_string().get(sv)) out.trade_side = std::string(sv);
                if (!trade["trade_id"].get_string().get(sv)) out.trade_id = std::string(sv);
            } else if (out.channel == "l2_data") {
                if (!event["product_id"].get_string().get(sv)) out.product_id = std::string(sv);
                auto updates_r = event["updates"];
                if (updates_r.error() || !updates_r.is_array()) return;
                for (dom::element upd_elem : updates_r.get_array().value()) {
                    if (!upd_elem.is_object()) continue;
                    dom::object upd = upd_elem.get_object().value();
                    std::string side; double px = 0, qty = 0;
                    if (!upd["side"].get_string().get(sv)) side = std::string(sv);
                    if (!upd["price_level"].get_string().get(sv)) fast_parse::parse_double(sv, px);
                    if (!upd["new_quantity"].get_string().get(sv)) fast_parse::parse_double(sv, qty);
                    out.book_updates.push_back({side, px, qty});
                }
            }
        }
    }

    bool compare(const CoinbaseData& a, const CoinbaseData& b) {
        bool match = a.channel == b.channel && a.type == b.type && a.product_id == b.product_id && a.is_snapshot == b.is_snapshot;
        match = match && approx_eq(a.price, b.price) && approx_eq(a.bid, b.bid) && approx_eq(a.ask, b.ask);
        match = match && approx_eq(a.bid_size, b.bid_size) && approx_eq(a.ask_size, b.ask_size);
        match = match && approx_eq(a.trade_price, b.trade_price) && approx_eq(a.trade_size, b.trade_size);
        match = match && a.trade_side == b.trade_side && a.trade_id == b.trade_id;
        if (a.book_updates.size() != b.book_updates.size()) return false;
        for (size_t i = 0; i < a.book_updates.size(); i++) {
            auto& [as, apx, aqty] = a.book_updates[i];
            auto& [bs, bpx, bqty] = b.book_updates[i];
            if (as != bs || !approx_eq(apx, bpx) || !approx_eq(aqty, bqty)) return false;
        }
        return match;
    }

    const char* describe_message(size_t idx) { return MSG_TYPES[idx]; }
    void print_mismatch(const CoinbaseData& nl, const CoinbaseData& sj) {
        printf("    nlohmann: channel=%s type=%s product=%s\n", nl.channel.c_str(), nl.type.c_str(), nl.product_id.c_str());
        printf("    simdjson: channel=%s type=%s product=%s\n", sj.channel.c_str(), sj.type.c_str(), sj.product_id.c_str());
    }
};

int main() {
    return run_test<CoinbaseData>("Coinbase", TEST_MESSAGES, CoinbaseParser{});
}
