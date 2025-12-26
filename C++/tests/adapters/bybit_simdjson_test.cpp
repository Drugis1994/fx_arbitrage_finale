// bybit_simdjson_test.cpp - Test simdjson parsing for Bybit adapter
// Refactored to use common test harness (~110 lines, down from 250)
// Note: Uses simdjson ondemand API (not DOM) for better performance

#include "common/simdjson_test_harness.h"

using namespace simdjson;
using namespace simdjson_harness;

// Sample Bybit WebSocket messages
const std::vector<std::string> TEST_MESSAGES = {
    // Orderbook snapshot
    R"({"topic":"orderbook.1.BTCUSDT","type":"snapshot","ts":1672304486868,"data":{"s":"BTCUSDT","b":[["16500.00","1.5"],["16499.50","2.0"]],"a":[["16500.50","1.0"],["16501.00","3.0"]],"u":18521288}})",
    // Orderbook delta
    R"({"topic":"orderbook.1.BTCUSDT","type":"delta","ts":1672304486900,"data":{"s":"BTCUSDT","b":[["16499.00","5.5"]],"a":[["16502.00","0.5"]],"u":18521289}})",
    // Ticker
    R"({"topic":"tickers.BTCUSDT","type":"snapshot","ts":1672304486900,"data":{"symbol":"BTCUSDT","bid1Price":"16500.00","bid1Size":"1.5","ask1Price":"16500.50","ask1Size":"1.0"}})",
};

const char* MSG_TYPES[] = {"orderbook snapshot", "orderbook delta", "ticker"};

struct BybitData {
    std::string topic;
    bool is_snapshot = false;
    std::vector<std::pair<double, double>> bids;
    std::vector<std::pair<double, double>> asks;
};

struct BybitParser {
    // Thread-local ondemand parser for simdjson
    static ondemand::parser& get_ondemand_parser() {
        thread_local ondemand::parser parser;
        return parser;
    }

    void parse_nlohmann(const std::string& msg, BybitData& out) {
        auto j = json::parse(msg);
        if (!j.contains("topic")) return;

        out.topic = j["topic"].get<std::string>();
        out.is_snapshot = j.contains("type") && j["type"].get<std::string>() == "snapshot";

        if (!j.contains("data")) return;
        auto& data = j["data"];

        // Handle orderbook
        if (out.topic.find("orderbook.") == 0) {
            if (data.contains("b")) {
                for (auto& lvl : data["b"]) {
                    double px, qty;
                    fast_parse::parse_double(lvl[0].get<std::string>(), px);
                    fast_parse::parse_double(lvl[1].get<std::string>(), qty);
                    out.bids.push_back({px, qty});
                }
            }
            if (data.contains("a")) {
                for (auto& lvl : data["a"]) {
                    double px, qty;
                    fast_parse::parse_double(lvl[0].get<std::string>(), px);
                    fast_parse::parse_double(lvl[1].get<std::string>(), qty);
                    out.asks.push_back({px, qty});
                }
            }
        }
        // Handle ticker
        else if (out.topic.find("tickers.") == 0) {
            if (data.contains("bid1Price") && data.contains("ask1Price")) {
                double bid, ask;
                fast_parse::parse_double(data["bid1Price"].get<std::string>(), bid);
                fast_parse::parse_double(data["ask1Price"].get<std::string>(), ask);
                out.bids.push_back({bid, 0});
                out.asks.push_back({ask, 0});
            }
        }
    }

    void parse_simdjson(const std::string& msg, BybitData& out) {
        auto& parser = get_ondemand_parser();
        padded_string padded = padded_string(msg);
        auto doc_result = parser.iterate(padded);
        if (doc_result.error()) return;
        auto doc = std::move(doc_result).value_unsafe();

        auto topic_result = doc["topic"];
        if (topic_result.error()) return;
        out.topic = std::string(topic_result.get_string().value_unsafe());

        auto type_result = doc["type"];
        if (!type_result.error()) {
            auto type_str = type_result.get_string();
            if (!type_str.error()) out.is_snapshot = (type_str.value_unsafe() == "snapshot");
        }

        auto data_result = doc["data"];
        if (data_result.error()) return;

        // Handle orderbook
        if (out.topic.rfind("orderbook.", 0) == 0) {
            auto data = data_result.get_object();
            if (data.error()) return;
            auto data_obj = data.value_unsafe();

            auto b_arr = data_obj["b"].get_array();
            if (!b_arr.error()) {
                for (auto lvl : b_arr.value_unsafe()) {
                    auto lvl_arr = lvl.get_array();
                    if (lvl_arr.error()) continue;
                    auto it = lvl_arr.value_unsafe().begin();
                    double px = 0.0, qty = 0.0;
                    fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), px);
                    ++it;
                    fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), qty);
                    out.bids.push_back({px, qty});
                }
            }

            auto a_arr = data_obj["a"].get_array();
            if (!a_arr.error()) {
                for (auto lvl : a_arr.value_unsafe()) {
                    auto lvl_arr = lvl.get_array();
                    if (lvl_arr.error()) continue;
                    auto it = lvl_arr.value_unsafe().begin();
                    double px = 0.0, qty = 0.0;
                    fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), px);
                    ++it;
                    fast_parse::parse_double((*it).value_unsafe().get_string().value_unsafe(), qty);
                    out.asks.push_back({px, qty});
                }
            }
        }
        // Handle ticker
        else if (out.topic.rfind("tickers.", 0) == 0) {
            auto data = data_result.get_object();
            if (data.error()) return;
            auto data_obj = data.value_unsafe();

            auto bid1 = data_obj["bid1Price"];
            auto ask1 = data_obj["ask1Price"];
            if (!bid1.error() && !ask1.error()) {
                double bid = 0.0, ask = 0.0;
                fast_parse::parse_double(bid1.get_string().value_unsafe(), bid);
                fast_parse::parse_double(ask1.get_string().value_unsafe(), ask);
                out.bids.push_back({bid, 0});
                out.asks.push_back({ask, 0});
            }
        }
    }

    bool compare(const BybitData& a, const BybitData& b) {
        return a.topic == b.topic && a.is_snapshot == b.is_snapshot &&
               compare_price_levels(a.bids, b.bids) && compare_price_levels(a.asks, b.asks);
    }

    const char* describe_message(size_t idx) { return MSG_TYPES[idx]; }
    void print_mismatch(const BybitData& nl, const BybitData& sj) {
        printf("    nlohmann: topic=%s snap=%d bids=%zu asks=%zu\n", nl.topic.c_str(), nl.is_snapshot, nl.bids.size(), nl.asks.size());
        printf("    simdjson: topic=%s snap=%d bids=%zu asks=%zu\n", sj.topic.c_str(), sj.is_snapshot, sj.bids.size(), sj.asks.size());
    }
};

int main() {
    return run_test<BybitData>("Bybit", TEST_MESSAGES, BybitParser{});
}
