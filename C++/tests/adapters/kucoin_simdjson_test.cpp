// kucoin_simdjson_test.cpp - Test simdjson parsing for KuCoin adapter
// Refactored to use common test harness (~150 lines, down from 383)

#include "common/simdjson_test_harness.h"
#include <cstring>

using namespace simdjson;
using namespace simdjson_harness;

// Sample KuCoin WebSocket messages
const std::vector<std::string> TEST_MESSAGES = {
    R"({"type":"pong"})",
    R"({"type":"welcome","id":"welcome123"})",
    R"({"type":"ack","id":"sub123"})",
    R"({"type":"message","topic":"/market/ticker:BTC-USDT","subject":"trade.ticker","data":{"bestBid":"42150.00","bestBidSize":"1.5","bestAsk":"42151.50","bestAskSize":"2.0","time":1702700000000}})",
    R"({"type":"message","topic":"/market/match:BTC-USDT","subject":"trade.l3match","data":{"symbol":"BTC-USDT","price":"42150.75","size":"0.5","side":"buy","tradeId":"123456789","time":"1702700000001"}})",
    R"({"type":"message","topic":"/market/level2:BTC-USDT","subject":"trade.l2update","data":{"sequenceStart":100,"sequenceEnd":101,"symbol":"BTC-USDT","changes":{"bids":[["42149.00","1.5","100"]],"asks":[["42152.00","2.0","100"]]}}})",
    R"({"type":"message","topic":"/spotMarket/level2Depth5:BTC-USDT","subject":"level2","data":{"bids":[["42149.00","1.5"],["42148.00","2.0"]],"asks":[["42151.00","1.0"],["42152.00","2.5"]],"sequenceEnd":200}})",
};

const char* MSG_TYPES[] = {"pong", "welcome", "ack", "ticker", "match/trade", "L2 update", "L2 snapshot"};

struct KucoinData {
    std::string type, topic, subject, symbol;
    double bid = 0, bid_size = 0, ask = 0, ask_size = 0;
    double trade_price = 0, trade_size = 0;
    std::string trade_side, trade_id;
    std::vector<std::pair<double, double>> bids, asks;
    uint64_t sequence_end = 0;
    bool is_snapshot = false;
};

struct KucoinParser {
    void parse_nlohmann(const std::string& msg, KucoinData& out) {
        auto j = json::parse(msg);
        if (j.contains("type")) out.type = j["type"].get<std::string>();
        if (out.type == "pong" || out.type == "welcome" || out.type == "ack") return;
        if (out.type != "message") return;

        if (j.contains("topic")) out.topic = j["topic"].get<std::string>();
        if (j.contains("subject")) out.subject = j["subject"].get<std::string>();
        if (!j.contains("data") || j["data"].is_null()) return;
        auto& data = j["data"];

        out.is_snapshot = (out.subject == "level2" || out.topic.find("Depth") != std::string::npos);

        if (out.topic.find("/market/ticker:") == 0) {
            out.symbol = out.topic.substr(strlen("/market/ticker:"));
            out.bid = std::stod(data["bestBid"].get<std::string>());
            out.bid_size = std::stod(data["bestBidSize"].get<std::string>());
            out.ask = std::stod(data["bestAsk"].get<std::string>());
            out.ask_size = std::stod(data["bestAskSize"].get<std::string>());
        } else if (out.topic.find("/market/match:") == 0) {
            out.symbol = data["symbol"].get<std::string>();
            out.trade_price = std::stod(data["price"].get<std::string>());
            out.trade_size = std::stod(data["size"].get<std::string>());
            out.trade_side = data["side"].get<std::string>();
            if (data.contains("tradeId")) out.trade_id = data["tradeId"].get<std::string>();
        } else if (out.topic.find("/market/level2:") == 0 || out.topic.find("/spotMarket/level2Depth") == 0) {
            if (data.contains("symbol")) out.symbol = data["symbol"].get<std::string>();
            else { size_t pos = out.topic.rfind(':'); if (pos != std::string::npos) out.symbol = out.topic.substr(pos + 1); }
            if (data.contains("sequenceEnd")) out.sequence_end = data["sequenceEnd"].get<uint64_t>();

            auto parse_levels = [](const json& arr, std::vector<std::pair<double, double>>& levels) {
                for (auto& lvl : arr) levels.push_back({std::stod(lvl[0].get<std::string>()), std::stod(lvl[1].get<std::string>())});
            };
            if (data.contains("changes")) {
                if (data["changes"].contains("bids")) parse_levels(data["changes"]["bids"], out.bids);
                if (data["changes"].contains("asks")) parse_levels(data["changes"]["asks"], out.asks);
            } else {
                if (data.contains("bids")) parse_levels(data["bids"], out.bids);
                if (data.contains("asks")) parse_levels(data["asks"], out.asks);
            }
        }
    }

    void parse_simdjson(const std::string& msg, KucoinData& out) {
        auto& parser = get_dom_parser();
        auto parse_result = parser.parse(msg);
        if (parse_result.error()) return;
        dom::element doc = parse_result.value();

        std::string_view sv;
        auto type_r = doc["type"];
        if (!type_r.error() && type_r.is_string()) out.type = std::string(type_r.get_string().value());
        if (out.type == "pong" || out.type == "welcome" || out.type == "ack" || out.type != "message") return;

        if (!doc["topic"].get_string().get(sv)) out.topic = std::string(sv);
        if (!doc["subject"].get_string().get(sv)) out.subject = std::string(sv);

        auto data_r = doc["data"];
        if (data_r.error() || data_r.is_null() || !data_r.is_object()) return;
        dom::object data = data_r.get_object().value();

        out.is_snapshot = (out.subject == "level2" || out.topic.find("Depth") != std::string::npos);

        if (out.topic.find("/market/ticker:") == 0) {
            out.symbol = out.topic.substr(strlen("/market/ticker:"));
            if (!data["bestBid"].get_string().get(sv)) fast_parse::parse_double(sv, out.bid);
            if (!data["bestBidSize"].get_string().get(sv)) fast_parse::parse_double(sv, out.bid_size);
            if (!data["bestAsk"].get_string().get(sv)) fast_parse::parse_double(sv, out.ask);
            if (!data["bestAskSize"].get_string().get(sv)) fast_parse::parse_double(sv, out.ask_size);
        } else if (out.topic.find("/market/match:") == 0) {
            if (!data["symbol"].get_string().get(sv)) out.symbol = std::string(sv);
            if (!data["price"].get_string().get(sv)) fast_parse::parse_double(sv, out.trade_price);
            if (!data["size"].get_string().get(sv)) fast_parse::parse_double(sv, out.trade_size);
            if (!data["side"].get_string().get(sv)) out.trade_side = std::string(sv);
            if (!data["tradeId"].get_string().get(sv)) out.trade_id = std::string(sv);
        } else if (out.topic.find("/market/level2:") == 0 || out.topic.find("/spotMarket/level2Depth") == 0) {
            if (!data["symbol"].get_string().get(sv)) out.symbol = std::string(sv);
            else { size_t pos = out.topic.rfind(':'); if (pos != std::string::npos) out.symbol = out.topic.substr(pos + 1); }
            (void)data["sequenceEnd"].get_uint64().get(out.sequence_end);

            auto parse_levels = [](dom::array& arr, std::vector<std::pair<double, double>>& levels) {
                for (dom::element lvl : arr) {
                    if (!lvl.is_array()) continue;
                    dom::array a = lvl.get_array().value();
                    if (a.size() < 2) continue;
                    double px = 0, qty = 0;
                    if (a.at(0).is_string()) fast_parse::parse_double(a.at(0).get_string().value(), px);
                    if (a.at(1).is_string()) fast_parse::parse_double(a.at(1).get_string().value(), qty);
                    levels.push_back({px, qty});
                }
            };

            auto changes_r = data["changes"];
            if (!changes_r.error() && changes_r.is_object()) {
                dom::object changes = changes_r.get_object().value();
                auto br = changes["bids"]; if (!br.error() && br.is_array()) { dom::array a = br.get_array().value(); parse_levels(a, out.bids); }
                auto ar = changes["asks"]; if (!ar.error() && ar.is_array()) { dom::array a = ar.get_array().value(); parse_levels(a, out.asks); }
            } else {
                auto br = data["bids"]; if (!br.error() && br.is_array()) { dom::array a = br.get_array().value(); parse_levels(a, out.bids); }
                auto ar = data["asks"]; if (!ar.error() && ar.is_array()) { dom::array a = ar.get_array().value(); parse_levels(a, out.asks); }
            }
        }
    }

    bool compare(const KucoinData& a, const KucoinData& b) {
        bool match = a.type == b.type && a.topic == b.topic && a.subject == b.subject &&
                     a.symbol == b.symbol && a.is_snapshot == b.is_snapshot && a.sequence_end == b.sequence_end;
        if (a.bid > 0) match = match && approx_eq(a.bid, b.bid) && approx_eq(a.bid_size, b.bid_size) && approx_eq(a.ask, b.ask) && approx_eq(a.ask_size, b.ask_size);
        if (a.trade_price > 0) match = match && approx_eq(a.trade_price, b.trade_price) && approx_eq(a.trade_size, b.trade_size) && a.trade_side == b.trade_side && a.trade_id == b.trade_id;
        return match && compare_price_levels(a.bids, b.bids) && compare_price_levels(a.asks, b.asks);
    }

    const char* describe_message(size_t idx) { return MSG_TYPES[idx]; }
    void print_mismatch(const KucoinData& nl, const KucoinData& sj) {
        printf("    nlohmann: type=%s topic=%s symbol=%s\n", nl.type.c_str(), nl.topic.c_str(), nl.symbol.c_str());
        printf("    simdjson: type=%s topic=%s symbol=%s\n", sj.type.c_str(), sj.topic.c_str(), sj.symbol.c_str());
    }
};

int main() {
    return run_test<KucoinData>("KuCoin", TEST_MESSAGES, KucoinParser{});
}
