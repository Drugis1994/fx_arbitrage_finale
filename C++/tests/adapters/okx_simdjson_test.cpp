// okx_simdjson_test.cpp - Test simdjson parsing for OKX adapter
// Refactored to use common test harness (~100 lines, down from 281)

#include "common/simdjson_test_harness.h"

using namespace simdjson;
using namespace simdjson_harness;

// Sample OKX WebSocket messages
const std::vector<std::string> TEST_MESSAGES = {
    R"({"arg":{"channel":"tickers","instId":"BTC-USDT"},"data":[{"bidPx":"30000.50","bidSz":"1.5","askPx":"30001.00","askSz":"2.0","ts":"1702700000000"}]})",
    R"({"arg":{"channel":"trades","instId":"ETH-USDT"},"data":[{"px":"2000.25","sz":"5.5","side":"buy","tradeId":"12345","ts":"1702700000001"}]})",
    R"({"arg":{"channel":"books5","instId":"BTC-USDT"},"action":"snapshot","data":[{"bids":[["30000.00","1.0"],["29999.00","2.5"]],"asks":[["30001.00","1.5"],["30002.00","3.0"]],"seqId":"123456"}]})",
    R"({"arg":{"channel":"books5","instId":"BTC-USDT"},"action":"update","data":[{"bids":[["29998.00","0.5"]],"asks":[["30003.00","2.0"]],"seqId":"123457"}]})",
};

const char* MSG_TYPES[] = {"ticker", "trade", "book snapshot", "book update"};

struct OkxData {
    std::string channel;
    std::string instId;
    double bid = 0, bid_size = 0, ask = 0, ask_size = 0;
    double price = 0, size = 0;
    bool is_buy = false;
    std::string trade_id;
    std::vector<std::pair<double, double>> bids;
    std::vector<std::pair<double, double>> asks;
    bool is_snapshot = false;
};

struct OkxParser {
    void parse_nlohmann(const std::string& msg, OkxData& out) {
        auto j = json::parse(msg);
        if (!j.contains("arg") || !j.contains("data")) return;

        out.channel = j["arg"]["channel"].get<std::string>();
        out.instId = j["arg"]["instId"].get<std::string>();

        if (out.channel == "tickers" && !j["data"].empty()) {
            auto& data = j["data"][0];
            out.bid = std::stod(data["bidPx"].get<std::string>());
            out.bid_size = std::stod(data["bidSz"].get<std::string>());
            out.ask = std::stod(data["askPx"].get<std::string>());
            out.ask_size = std::stod(data["askSz"].get<std::string>());
        } else if (out.channel == "trades" && !j["data"].empty()) {
            auto& data = j["data"][0];
            out.price = std::stod(data["px"].get<std::string>());
            out.size = std::stod(data["sz"].get<std::string>());
            out.is_buy = data["side"].get<std::string>() == "buy";
            out.trade_id = data["tradeId"].get<std::string>();
        } else if (out.channel.find("books") == 0 && !j["data"].empty()) {
            out.is_snapshot = j.contains("action") && j["action"].get<std::string>() == "snapshot";
            auto& data = j["data"][0];
            if (data.contains("bids")) {
                for (auto& lvl : data["bids"]) out.bids.push_back({std::stod(lvl[0].get<std::string>()), std::stod(lvl[1].get<std::string>())});
            }
            if (data.contains("asks")) {
                for (auto& lvl : data["asks"]) out.asks.push_back({std::stod(lvl[0].get<std::string>()), std::stod(lvl[1].get<std::string>())});
            }
        }
    }

    void parse_simdjson(const std::string& msg, OkxData& out) {
        auto& parser = get_dom_parser();
        auto parse_result = parser.parse(msg);
        if (parse_result.error()) return;
        dom::element doc = parse_result.value();

        auto arg_result = doc["arg"];
        if (arg_result.error() || !arg_result.is_object()) return;
        dom::object arg = arg_result.get_object().value();

        auto data_result = doc["data"];
        if (data_result.error() || !data_result.is_array()) return;
        dom::array data_arr = data_result.get_array().value();
        if (data_arr.size() == 0) return;

        std::string_view sv;
        if (!arg["channel"].get_string().get(sv)) out.channel = std::string(sv);
        if (!arg["instId"].get_string().get(sv)) out.instId = std::string(sv);

        dom::element elem = *data_arr.begin();
        if (!elem.is_object()) return;
        dom::object data = elem.get_object().value();

        if (out.channel == "tickers") {
            if (!data["bidPx"].get_string().get(sv)) fast_parse::parse_double(sv, out.bid);
            if (!data["bidSz"].get_string().get(sv)) fast_parse::parse_double(sv, out.bid_size);
            if (!data["askPx"].get_string().get(sv)) fast_parse::parse_double(sv, out.ask);
            if (!data["askSz"].get_string().get(sv)) fast_parse::parse_double(sv, out.ask_size);
        } else if (out.channel == "trades") {
            if (!data["px"].get_string().get(sv)) fast_parse::parse_double(sv, out.price);
            if (!data["sz"].get_string().get(sv)) fast_parse::parse_double(sv, out.size);
            if (!data["side"].get_string().get(sv)) out.is_buy = (sv == "buy");
            if (!data["tradeId"].get_string().get(sv)) out.trade_id = std::string(sv);
        } else if (out.channel.find("books") == 0) {
            auto action_result = doc["action"];
            if (!action_result.error() && action_result.is_string()) {
                out.is_snapshot = (action_result.get_string().value() == "snapshot");
            }

            auto parse_levels = [](dom::object& obj, const char* key, std::vector<std::pair<double, double>>& levels) {
                auto arr_result = obj[key];
                if (!arr_result.error() && arr_result.is_array()) {
                    for (dom::element lvl : arr_result.get_array().value()) {
                        dom::array a = lvl.get_array().value();
                        if (a.size() < 2) continue;
                        double px = 0, qty = 0;
                        if (a.at(0).is_string()) fast_parse::parse_double(a.at(0).get_string().value(), px);
                        if (a.at(1).is_string()) fast_parse::parse_double(a.at(1).get_string().value(), qty);
                        levels.push_back({px, qty});
                    }
                }
            };
            parse_levels(data, "bids", out.bids);
            parse_levels(data, "asks", out.asks);
        }
    }

    bool compare(const OkxData& a, const OkxData& b) {
        bool match = a.channel == b.channel && a.instId == b.instId && a.is_snapshot == b.is_snapshot;
        if (a.channel == "tickers") {
            match = match && approx_eq(a.bid, b.bid) && approx_eq(a.bid_size, b.bid_size) &&
                    approx_eq(a.ask, b.ask) && approx_eq(a.ask_size, b.ask_size);
        } else if (a.channel == "trades") {
            match = match && approx_eq(a.price, b.price) && approx_eq(a.size, b.size) &&
                    a.is_buy == b.is_buy && a.trade_id == b.trade_id;
        } else {
            match = match && compare_price_levels(a.bids, b.bids) && compare_price_levels(a.asks, b.asks);
        }
        return match;
    }

    const char* describe_message(size_t idx) { return MSG_TYPES[idx]; }
    void print_mismatch(const OkxData& nl, const OkxData& sj) {
        printf("    nlohmann: channel=%s instId=%s\n", nl.channel.c_str(), nl.instId.c_str());
        printf("    simdjson: channel=%s instId=%s\n", sj.channel.c_str(), sj.instId.c_str());
    }
};

int main() {
    return run_test<OkxData>("OKX", TEST_MESSAGES, OkxParser{});
}
