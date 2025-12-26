// gateio_simdjson_test.cpp - Test simdjson parsing for Gate.io adapter
// Refactored to use common test harness (~95 lines, down from 294)

#include "common/simdjson_test_harness.h"

using namespace simdjson;
using namespace simdjson_harness;

// Sample Gate.io WebSocket messages
const std::vector<std::string> TEST_MESSAGES = {
    R"({"event":"pong"})",
    R"({"event":"subscribe","channel":"spot.tickers"})",
    R"({"channel":"spot.tickers","event":"update","result":{"currency_pair":"BTC_USDT","highest_bid":"42150.00","lowest_ask":"42151.50","last":"42150.75"}})",
    R"({"channel":"spot.trades","event":"update","result":{"currency_pair":"ETH_USDT","price":"2250.75","amount":"5.25","side":"buy","id":123456789,"create_time_ms":1702700000001}})",
    R"({"channel":"spot.order_book","event":"all","result":{"s":"BTC_USDT","bids":[["42149.00","1.5"],["42148.00","2.0"]],"asks":[["42151.00","1.0"],["42152.00","2.5"]],"u":123456}})",
    R"({"channel":"spot.order_book_update","event":"update","result":{"s":"BTC_USDT","bids":[["42147.00","0.75"]],"asks":[["42153.00","1.25"]],"u":123457}})",
};

const char* MSG_TYPES[] = {"pong", "subscribe", "ticker", "trade", "book snapshot", "book update"};

struct GateioData {
    std::string event;
    std::string channel;
    std::string currency_pair;
    double bid = 0, ask = 0;
    double trade_price = 0, trade_size = 0;
    std::string trade_side;
    int64_t trade_id = 0;
    std::vector<std::pair<double, double>> bids;
    std::vector<std::pair<double, double>> asks;
    uint64_t update_id = 0;
    bool is_snapshot = false;
};

struct GateioParser {
    void parse_nlohmann(const std::string& msg, GateioData& out) {
        auto j = json::parse(msg);
        if (j.contains("event")) out.event = j["event"].get<std::string>();
        if (j.contains("channel")) out.channel = j["channel"].get<std::string>();
        if (out.event == "pong" || out.event == "subscribe") return;
        if (!j.contains("result") || j["result"].is_null()) return;
        auto& data = j["result"];
        out.is_snapshot = (out.event == "all" || out.event == "snapshot");

        if (out.channel == "spot.tickers") {
            out.currency_pair = data["currency_pair"].get<std::string>();
            out.bid = std::stod(data["highest_bid"].get<std::string>());
            out.ask = std::stod(data["lowest_ask"].get<std::string>());
        } else if (out.channel == "spot.trades") {
            out.currency_pair = data["currency_pair"].get<std::string>();
            out.trade_price = std::stod(data["price"].get<std::string>());
            out.trade_size = std::stod(data["amount"].get<std::string>());
            out.trade_side = data["side"].get<std::string>();
            if (data.contains("id")) out.trade_id = data["id"].get<int64_t>();
        } else if (out.channel == "spot.order_book" || out.channel == "spot.order_book_update") {
            out.currency_pair = data["s"].get<std::string>();
            if (data.contains("u")) out.update_id = data["u"].get<uint64_t>();
            for (auto& lvl : data["bids"]) out.bids.push_back({std::stod(lvl[0].get<std::string>()), std::stod(lvl[1].get<std::string>())});
            for (auto& lvl : data["asks"]) out.asks.push_back({std::stod(lvl[0].get<std::string>()), std::stod(lvl[1].get<std::string>())});
        }
    }

    void parse_simdjson(const std::string& msg, GateioData& out) {
        auto& parser = get_dom_parser();
        auto parse_result = parser.parse(msg);
        if (parse_result.error()) return;
        dom::element doc = parse_result.value();

        auto event_r = doc["event"];
        if (!event_r.error() && event_r.is_string()) out.event = std::string(event_r.get_string().value());
        auto channel_r = doc["channel"];
        if (!channel_r.error() && channel_r.is_string()) out.channel = std::string(channel_r.get_string().value());
        if (out.event == "pong" || out.event == "subscribe") return;

        auto result_r = doc["result"];
        if (result_r.error() || result_r.is_null() || !result_r.is_object()) return;
        dom::object data = result_r.get_object().value();
        out.is_snapshot = (out.event == "all" || out.event == "snapshot");

        std::string_view sv;
        if (out.channel == "spot.tickers") {
            if (!data["currency_pair"].get_string().get(sv)) out.currency_pair = std::string(sv);
            if (!data["highest_bid"].get_string().get(sv)) fast_parse::parse_double(sv, out.bid);
            if (!data["lowest_ask"].get_string().get(sv)) fast_parse::parse_double(sv, out.ask);
        } else if (out.channel == "spot.trades") {
            if (!data["currency_pair"].get_string().get(sv)) out.currency_pair = std::string(sv);
            if (!data["price"].get_string().get(sv)) fast_parse::parse_double(sv, out.trade_price);
            if (!data["amount"].get_string().get(sv)) fast_parse::parse_double(sv, out.trade_size);
            if (!data["side"].get_string().get(sv)) out.trade_side = std::string(sv);
            (void)data["id"].get_int64().get(out.trade_id);
        } else if (out.channel == "spot.order_book" || out.channel == "spot.order_book_update") {
            if (!data["s"].get_string().get(sv)) out.currency_pair = std::string(sv);
            (void)data["u"].get_uint64().get(out.update_id);

            auto bids_result = data["bids"];
            if (!bids_result.error() && bids_result.is_array()) {
                for (dom::element lvl : bids_result.get_array().value()) {
                    if (!lvl.is_array()) continue;
                    dom::array a = lvl.get_array().value();
                    if (a.size() < 2) continue;
                    double px = 0, qty = 0;
                    if (a.at(0).is_string()) fast_parse::parse_double(a.at(0).get_string().value(), px);
                    if (a.at(1).is_string()) fast_parse::parse_double(a.at(1).get_string().value(), qty);
                    out.bids.push_back({px, qty});
                }
            }
            auto asks_result = data["asks"];
            if (!asks_result.error() && asks_result.is_array()) {
                for (dom::element lvl : asks_result.get_array().value()) {
                    if (!lvl.is_array()) continue;
                    dom::array a = lvl.get_array().value();
                    if (a.size() < 2) continue;
                    double px = 0, qty = 0;
                    if (a.at(0).is_string()) fast_parse::parse_double(a.at(0).get_string().value(), px);
                    if (a.at(1).is_string()) fast_parse::parse_double(a.at(1).get_string().value(), qty);
                    out.asks.push_back({px, qty});
                }
            }
        }
    }

    bool compare(const GateioData& a, const GateioData& b) {
        return a.event == b.event && a.channel == b.channel && a.currency_pair == b.currency_pair &&
               a.is_snapshot == b.is_snapshot && approx_eq(a.bid, b.bid) && approx_eq(a.ask, b.ask) &&
               approx_eq(a.trade_price, b.trade_price) && approx_eq(a.trade_size, b.trade_size) &&
               a.trade_side == b.trade_side && a.trade_id == b.trade_id && a.update_id == b.update_id &&
               compare_price_levels(a.bids, b.bids) && compare_price_levels(a.asks, b.asks);
    }

    const char* describe_message(size_t idx) { return MSG_TYPES[idx]; }
    void print_mismatch(const GateioData& nl, const GateioData& sj) {
        printf("    nlohmann: event=%s channel=%s pair=%s\n", nl.event.c_str(), nl.channel.c_str(), nl.currency_pair.c_str());
        printf("    simdjson: event=%s channel=%s pair=%s\n", sj.event.c_str(), sj.channel.c_str(), sj.currency_pair.c_str());
    }
};

int main() {
    return run_test<GateioData>("Gate.io", TEST_MESSAGES, GateioParser{});
}
