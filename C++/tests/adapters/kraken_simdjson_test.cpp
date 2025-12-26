// kraken_simdjson_test.cpp - Test simdjson parsing for Kraken adapter
// Refactored to use common test harness (~100 lines, down from 300)

#include "common/simdjson_test_harness.h"

using namespace simdjson;
using namespace simdjson_harness;

// Sample Kraken WebSocket messages (v1 format)
const std::vector<std::string> TEST_MESSAGES = {
    R"([0,{"as":[["30000.00","1.5"],["30001.00","2.0"]],"bs":[["29999.00","1.0"],["29998.00","3.0"]]},"XBT/USD"])",
    R"([0,{"a":[["30002.00","0.5"]],"b":[["29997.00","2.0"]]},"XBT/USD"])",
    R"([0,{"a":[["30000.00","0"]],"b":[["29995.00","5.5"]]},"XBT/USD"])",
};

const char* MSG_TYPES[] = {"book snapshot", "book update 1", "book update 2"};

struct KrakenData {
    std::string pair;
    std::vector<std::pair<double, double>> bids;
    std::vector<std::pair<double, double>> asks;
};

struct KrakenParser {
    void parse_nlohmann(const std::string& msg, KrakenData& out) {
        auto j = json::parse(msg);
        if (!j.is_array() || j.size() < 2) return;

        out.pair = j.back().get<std::string>();

        for (size_t i = 1; i + 1 < j.size(); i++) {
            const auto& data = j[i];
            auto process = [&](const char* key, std::vector<std::pair<double, double>>& levels) {
                if (data.contains(key)) {
                    for (const auto& lvl : data[key]) {
                        levels.push_back({std::stod(lvl[0].get<std::string>()), std::stod(lvl[1].get<std::string>())});
                    }
                }
            };
            process("as", out.asks);
            process("bs", out.bids);
            process("a", out.asks);
            process("b", out.bids);
        }
    }

    void parse_simdjson(const std::string& msg, KrakenData& out) {
        auto& parser = get_dom_parser();
        auto parse_result = parser.parse(msg);
        if (parse_result.error()) return;
        dom::element doc = parse_result.value();

        if (!doc.is_array()) return;
        dom::array arr = doc.get_array().value();
        size_t arr_size = arr.size();
        if (arr_size < 3) return;

        dom::element last_elem = arr.at(arr_size - 1);
        if (!last_elem.is_string()) return;
        out.pair = std::string(last_elem.get_string().value());

        auto process_levels = [](dom::object& data, const char* key, std::vector<std::pair<double, double>>& levels) {
            auto field = data[key];
            if (!field.error() && field.is_array()) {
                for (dom::element lvl : field.get_array().value()) {
                    dom::array level_arr = lvl.get_array().value();
                    if (level_arr.size() < 2) continue;
                    double px = 0.0, qty = 0.0;
                    auto px_elem = level_arr.at(0);
                    auto qty_elem = level_arr.at(1);
                    if (px_elem.is_string()) fast_parse::parse_double(px_elem.get_string().value(), px);
                    if (qty_elem.is_string()) fast_parse::parse_double(qty_elem.get_string().value(), qty);
                    levels.push_back({px, qty});
                }
            }
        };

        for (size_t i = 1; i < arr_size - 1; ++i) {
            dom::element data_elem = arr.at(i);
            if (!data_elem.is_object()) continue;
            dom::object data = data_elem.get_object().value();
            process_levels(data, "as", out.asks);
            process_levels(data, "bs", out.bids);
            process_levels(data, "a", out.asks);
            process_levels(data, "b", out.bids);
        }
    }

    bool compare(const KrakenData& a, const KrakenData& b) {
        return a.pair == b.pair &&
               compare_price_levels(a.bids, b.bids) &&
               compare_price_levels(a.asks, b.asks);
    }

    const char* describe_message(size_t idx) { return MSG_TYPES[idx]; }
    void print_mismatch(const KrakenData& nl, const KrakenData& sj) {
        printf("    nlohmann: pair=%s bids=%zu asks=%zu\n", nl.pair.c_str(), nl.bids.size(), nl.asks.size());
        printf("    simdjson: pair=%s bids=%zu asks=%zu\n", sj.pair.c_str(), sj.bids.size(), sj.asks.size());
    }
};

int main() {
    return run_test<KrakenData>("Kraken", TEST_MESSAGES, KrakenParser{});
}
