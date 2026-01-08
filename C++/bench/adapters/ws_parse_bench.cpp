// ws_parse_bench.cpp - Offline WS payload -> tick parse benchmark (simdjson only)
//
// Input format: repeated [uint32_t len][payload bytes] (little-endian length)
// Captured via WS_CAPTURE_* in WsClientAsync.

#include <algorithm>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>
#include <string_view>
#include <vector>
#include <filesystem>
#include <system_error>

#include "parsing/fast_parser.h"
#include "utils/ticks.h"
#include "tsc_timer.h"

using namespace simdjson;

struct MessageView {
    const char* data{nullptr};
    uint32_t len{0};
};

struct Tick {
    double bid{0.0};
    double ask{0.0};
    double bid_size{0.0};
    double ask_size{0.0};
};

static bool load_capture_file(const std::string& path,
                              std::vector<char>& storage,
                              std::vector<MessageView>& out) {
    std::error_code ec;
    auto size = std::filesystem::file_size(path, ec);
    if (ec || size == 0) return false;

    storage.resize(static_cast<size_t>(size));
    std::FILE* fp = std::fopen(path.c_str(), "rb");
    if (!fp) return false;
    size_t read = std::fread(storage.data(), 1, storage.size(), fp);
    std::fclose(fp);
    if (read != storage.size()) return false;

    size_t off = 0;
    while (off + sizeof(uint32_t) <= storage.size()) {
        uint32_t len = 0;
        std::memcpy(&len, storage.data() + off, sizeof(uint32_t));
        off += sizeof(uint32_t);
        if (len == 0) continue;
        if (off + len > storage.size()) break;
        out.push_back({storage.data() + off, len});
        off += len;
    }
    return !out.empty();
}

static inline bool parse_double_od(ondemand::value v, double* out) {
    if (!out) return false;
    auto d = v.get_double();
    if (!d.error()) {
        *out = d.value_unsafe();
        return true;
    }
    auto s = v.get_string();
    if (!s.error()) {
        return fast_parse::parse_double(s.value_unsafe(), *out);
    }
    return false;
}

static inline bool parse_double_dom(dom::element elem, double* out) {
    if (!out) return false;
    if (elem.is_double()) {
        *out = elem.get_double().value();
        return true;
    }
    if (elem.is_int64()) {
        *out = static_cast<double>(elem.get_int64().value());
        return true;
    }
    if (elem.is_uint64()) {
        *out = static_cast<double>(elem.get_uint64().value());
        return true;
    }
    if (elem.is_string()) {
        return fast_parse::parse_double(elem.get_string().value(), *out);
    }
    return false;
}

static inline bool parse_double_dom_result(simdjson_result<dom::element> res, double* out) {
    if (res.error()) return false;
    return parse_double_dom(res.value_unsafe(), out);
}

static size_t parse_binance(std::string_view msg, Tick* out) {
    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    auto doc_result = parser.iterate(buf, msg.size(), ws_buf.capacity());
    if (doc_result.error()) return 0;
    auto doc = std::move(doc_result).value_unsafe();
    ondemand::object obj;
    if (doc.get_object().get(obj)) return 0;

    ondemand::object data_obj;
    auto data_val = obj["data"];
    if (!data_val.error()) {
        auto data_obj_res = data_val.get_object();
        if (data_obj_res.error()) return 0;
        data_obj = data_obj_res.value_unsafe();
    } else {
        data_obj = obj;
    }

    auto bid_val = data_obj["b"];
    auto ask_val = data_obj["a"];
    if (bid_val.error() || ask_val.error()) return 0;

    double bid = 0.0, ask = 0.0, bid_sz = 0.0, ask_sz = 0.0;
    if (!parse_double_od(bid_val.value_unsafe(), &bid)) return 0;
    if (!parse_double_od(ask_val.value_unsafe(), &ask)) return 0;

    auto bid_sz_val = data_obj["B"];
    if (!bid_sz_val.error()) parse_double_od(bid_sz_val.value_unsafe(), &bid_sz);
    auto ask_sz_val = data_obj["A"];
    if (!ask_sz_val.error()) parse_double_od(ask_sz_val.value_unsafe(), &ask_sz);

    if (bid <= 0.0 || ask <= 0.0) return 0;
    if (out) {
        out->bid = bid;
        out->ask = ask;
        out->bid_size = bid_sz;
        out->ask_size = ask_sz;
    }
    return 1;
}

static size_t parse_bybit(std::string_view msg, Tick* out) {
    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    auto doc_result = parser.iterate(buf, msg.size(), ws_buf.capacity());
    if (doc_result.error()) return 0;
    auto doc = std::move(doc_result).value_unsafe();
    ondemand::object obj;
    if (doc.get_object().get(obj)) return 0;

    auto topic_val = obj["topic"].get_string();
    if (topic_val.error()) return 0;
    std::string_view topic = topic_val.value_unsafe();

    auto data_val = obj["data"];
    auto data_obj_res = data_val.get_object();
    if (data_obj_res.error()) return 0;
    auto data_obj = data_obj_res.value_unsafe();

    double bid = 0.0, ask = 0.0, bid_sz = 0.0, ask_sz = 0.0;

    if (topic.rfind("orderbook.", 0) == 0) {
        auto b_arr = data_obj["b"].get_array();
        if (!b_arr.error()) {
            auto it = b_arr.value_unsafe().begin();
            if (it != b_arr.value_unsafe().end()) {
                auto lvl = (*it).value_unsafe().get_array();
                if (!lvl.error()) {
                    auto lit = lvl.value_unsafe().begin();
                    if (lit != lvl.value_unsafe().end()) {
                        auto px = (*lit).value_unsafe();
                        ++lit;
                        if (lit != lvl.value_unsafe().end()) {
                            auto qty = (*lit).value_unsafe();
                            parse_double_od(px, &bid);
                            parse_double_od(qty, &bid_sz);
                        }
                    }
                }
            }
        }
        auto a_arr = data_obj["a"].get_array();
        if (!a_arr.error()) {
            auto it = a_arr.value_unsafe().begin();
            if (it != a_arr.value_unsafe().end()) {
                auto lvl = (*it).value_unsafe().get_array();
                if (!lvl.error()) {
                    auto lit = lvl.value_unsafe().begin();
                    if (lit != lvl.value_unsafe().end()) {
                        auto px = (*lit).value_unsafe();
                        ++lit;
                        if (lit != lvl.value_unsafe().end()) {
                            auto qty = (*lit).value_unsafe();
                            parse_double_od(px, &ask);
                            parse_double_od(qty, &ask_sz);
                        }
                    }
                }
            }
        }
    } else if (topic.rfind("tickers.", 0) == 0) {
        auto bid_val = data_obj["bid1Price"];
        auto ask_val = data_obj["ask1Price"];
        if (!bid_val.error() && !ask_val.error()) {
            if (!parse_double_od(bid_val.value_unsafe(), &bid)) return 0;
            if (!parse_double_od(ask_val.value_unsafe(), &ask)) return 0;
            auto bid_sz_val = data_obj["bid1Size"];
            if (!bid_sz_val.error()) parse_double_od(bid_sz_val.value_unsafe(), &bid_sz);
            auto ask_sz_val = data_obj["ask1Size"];
            if (!ask_sz_val.error()) parse_double_od(ask_sz_val.value_unsafe(), &ask_sz);
        } else {
            auto last_val = data_obj["lastPrice"];
            if (last_val.error()) return 0;
            if (!parse_double_od(last_val.value_unsafe(), &bid)) return 0;
            ask = bid;
        }
    } else {
        return 0;
    }

    if (bid <= 0.0 || ask <= 0.0) return 0;
    if (out) {
        out->bid = bid;
        out->ask = ask;
        out->bid_size = bid_sz;
        out->ask_size = ask_sz;
    }
    return 1;
}

static size_t parse_okx(std::string_view msg, Tick* out) {
    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    if (parser.parse(buf, msg.size()).get(doc)) return 0;

    std::string_view channel;
    auto arg = doc["arg"];
    if (arg.error()) return 0;
    if (arg["channel"].get_string().get(channel)) return 0;
    if (channel != "bbo-tbt" && channel != "books5" && channel != "books") return 0;

    auto data = doc["data"];
    if (data.error() || !data.is_array()) return 0;

    size_t count = 0;
    for (auto item : data.get_array().value()) {
        double bid = 0.0, ask = 0.0, bid_sz = 0.0, ask_sz = 0.0;

        auto bids = item["bids"];
        if (!bids.error() && bids.is_array()) {
            for (auto lvl : bids.get_array().value()) {
                if (!lvl.is_array()) continue;
                auto arr = lvl.get_array().value();
                auto it = arr.begin();
                if (it != arr.end()) {
                    parse_double_dom(*it, &bid);
                    ++it;
                    if (it != arr.end()) parse_double_dom(*it, &bid_sz);
                }
                break;
            }
        }

        auto asks = item["asks"];
        if (!asks.error() && asks.is_array()) {
            for (auto lvl : asks.get_array().value()) {
                if (!lvl.is_array()) continue;
                auto arr = lvl.get_array().value();
                auto it = arr.begin();
                if (it != arr.end()) {
                    parse_double_dom(*it, &ask);
                    ++it;
                    if (it != arr.end()) parse_double_dom(*it, &ask_sz);
                }
                break;
            }
        }

        if (bid > 0.0 && ask > 0.0) {
            if (out) {
                out->bid = bid;
                out->ask = ask;
                out->bid_size = bid_sz;
                out->ask_size = ask_sz;
            }
            ++count;
        }
    }
    return count;
}

static size_t parse_coinbase(std::string_view msg, Tick* out) {
    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    if (parser.parse(buf, msg.size()).get(doc)) return 0;

    std::string_view channel;
    if (doc["channel"].get_string().get(channel)) return 0;
    if (channel != "ticker") return 0;

    auto events = doc["events"];
    if (events.error() || !events.is_array()) return 0;

    size_t count = 0;
    for (auto event : events.get_array().value()) {
        auto tickers = event["tickers"];
        if (tickers.error() || !tickers.is_array()) continue;

        for (auto ticker : tickers.get_array().value()) {
            double bid = 0.0, ask = 0.0, bid_sz = 0.0, ask_sz = 0.0;
            parse_double_dom_result(ticker["best_bid"], &bid);
            parse_double_dom_result(ticker["best_ask"], &ask);
            parse_double_dom_result(ticker["best_bid_quantity"], &bid_sz);
            parse_double_dom_result(ticker["best_ask_quantity"], &ask_sz);

            if (bid > 0.0 && ask > 0.0) {
                if (out) {
                    out->bid = bid;
                    out->ask = ask;
                    out->bid_size = bid_sz;
                    out->ask_size = ask_sz;
                }
                ++count;
            }
        }
    }
    return count;
}

static size_t parse_kraken(std::string_view msg, Tick* out) {
    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    if (parser.parse(buf, msg.size()).get(doc)) return 0;
    if (!doc.is_array()) return 0;

    auto arr = doc.get_array().value();
    if (arr.size() < 3) return 0;

    auto channel_elem = arr.at(arr.size() - 2);
    if (!channel_elem.is_string()) return 0;
    std::string_view channel = channel_elem.get_string().value();
    if (channel != "ticker") return 0;

    auto data_elem = arr.at(1);
    if (!data_elem.is_object()) return 0;
    auto data = data_elem.get_object().value();

    double bid = 0.0, ask = 0.0, bid_sz = 0.0, ask_sz = 0.0;
    auto b_result = data["b"];
    if (!b_result.error() && b_result.is_array()) {
        auto b_arr = b_result.get_array().value();
        auto it = b_arr.begin();
        if (it != b_arr.end()) {
            parse_double_dom(*it, &bid);
            ++it;
            ++it;
            if (it != b_arr.end()) parse_double_dom(*it, &bid_sz);
        }
    }

    auto a_result = data["a"];
    if (!a_result.error() && a_result.is_array()) {
        auto a_arr = a_result.get_array().value();
        auto it = a_arr.begin();
        if (it != a_arr.end()) {
            parse_double_dom(*it, &ask);
            ++it;
            ++it;
            if (it != a_arr.end()) parse_double_dom(*it, &ask_sz);
        }
    }

    if (bid <= 0.0 || ask <= 0.0) return 0;
    if (out) {
        out->bid = bid;
        out->ask = ask;
        out->bid_size = bid_sz;
        out->ask_size = ask_sz;
    }
    return 1;
}

static size_t parse_gateio(std::string_view msg, Tick* out) {
    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    auto doc_result = parser.iterate(buf, msg.size(), ws_buf.capacity());
    if (doc_result.error()) return 0;
    auto doc = std::move(doc_result).value_unsafe();
    ondemand::object obj;
    if (doc.get_object().get(obj)) return 0;

    auto channel_val = obj["channel"].get_string();
    if (channel_val.error()) return 0;
    if (channel_val.value_unsafe() != "spot.book_ticker") return 0;
    auto event_val = obj["event"].get_string();
    if (event_val.error()) return 0;
    if (event_val.value_unsafe() != "update") return 0;

    auto result_val = obj["result"];
    auto result_obj_res = result_val.get_object();
    if (result_obj_res.error()) return 0;
    auto result = result_obj_res.value_unsafe();

    double bid = 0.0, ask = 0.0, bid_sz = 0.0, ask_sz = 0.0;
    auto b_val = result["b"];
    if (!b_val.error()) parse_double_od(b_val.value_unsafe(), &bid);
    auto a_val = result["a"];
    if (!a_val.error()) parse_double_od(a_val.value_unsafe(), &ask);
    auto B_val = result["B"];
    if (!B_val.error()) parse_double_od(B_val.value_unsafe(), &bid_sz);
    auto A_val = result["A"];
    if (!A_val.error()) parse_double_od(A_val.value_unsafe(), &ask_sz);

    if (bid <= 0.0 || ask <= 0.0) return 0;
    if (out) {
        out->bid = bid;
        out->ask = ask;
        out->bid_size = bid_sz;
        out->ask_size = ask_sz;
    }
    return 1;
}

static size_t parse_kucoin(std::string_view msg, Tick* out) {
    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    if (parser.parse(buf, msg.size()).get(doc)) return 0;

    std::string_view type;
    if (doc["type"].get_string().get(type)) return 0;
    if (type != "message") return 0;

    std::string_view topic;
    if (doc["topic"].get_string().get(topic)) return 0;
    if (topic.rfind("/market/ticker:", 0) != 0) return 0;

    auto data = doc["data"];
    if (data.error() || !data.is_object()) return 0;

    double bid = 0.0, ask = 0.0, bid_sz = 0.0, ask_sz = 0.0;
    parse_double_dom_result(data["bestBid"], &bid);
    parse_double_dom_result(data["bestAsk"], &ask);
    parse_double_dom_result(data["bestBidSize"], &bid_sz);
    parse_double_dom_result(data["bestAskSize"], &ask_sz);

    if (bid <= 0.0 || ask <= 0.0) return 0;
    if (out) {
        out->bid = bid;
        out->ask = ask;
        out->bid_size = bid_sz;
        out->ask_size = ask_sz;
    }
    return 1;
}

using ParseFn = size_t(*)(std::string_view, Tick*);

struct VenueParser {
    const char* name;
    ParseFn fn;
};

static const VenueParser kParsers[] = {
    {"binance", parse_binance},
    {"bybit", parse_bybit},
    {"okx", parse_okx},
    {"coinbase", parse_coinbase},
    {"kraken", parse_kraken},
    {"gateio", parse_gateio},
    {"kucoin", parse_kucoin},
};

static const VenueParser* find_parser(const std::string& name) {
    for (const auto& p : kParsers) {
        if (name == p.name) return &p;
    }
    return nullptr;
}

static void print_usage(const char* argv0) {
    std::printf("Usage: %s --venue <name> --input <file> [--input <file> ...] [--iters N] [--warmup N]\n", argv0);
    std::printf("Venues: binance bybit okx coinbase kraken gateio kucoin\n");
}

int main(int argc, char** argv) {
#if !HAVE_SIMDJSON
    std::fprintf(stderr, "simdjson not available in this build\n");
    return 1;
#endif

    std::string venue;
    std::vector<std::string> inputs;
    int iters = 1;
    int warmup = 1000;

    for (int i = 1; i < argc; ++i) {
        const char* arg = argv[i];
        if (std::strcmp(arg, "--venue") == 0 && i + 1 < argc) {
            venue = argv[++i];
        } else if (std::strcmp(arg, "--input") == 0 && i + 1 < argc) {
            inputs.emplace_back(argv[++i]);
        } else if (std::strcmp(arg, "--iters") == 0 && i + 1 < argc) {
            iters = std::max(1, std::atoi(argv[++i]));
        } else if (std::strcmp(arg, "--warmup") == 0 && i + 1 < argc) {
            warmup = std::max(0, std::atoi(argv[++i]));
        } else if (std::strcmp(arg, "--help") == 0) {
            print_usage(argv[0]);
            return 0;
        } else {
            print_usage(argv[0]);
            return 1;
        }
    }

    if (venue.empty() || inputs.empty()) {
        print_usage(argv[0]);
        return 1;
    }

    const auto* parser = find_parser(venue);
    if (!parser) {
        std::fprintf(stderr, "Unknown venue: %s\n", venue.c_str());
        return 1;
    }

    if (tsc_init() != 0) {
        std::fprintf(stderr, "Warning: tsc_init failed; cycles->ns conversion may be invalid\n");
    }

    std::vector<MessageView> messages;
    std::vector<std::vector<char>> storage;
    storage.reserve(inputs.size());

    for (const auto& path : inputs) {
        storage.emplace_back();
        if (!load_capture_file(path, storage.back(), messages)) {
            std::fprintf(stderr, "Failed to load capture: %s\n", path.c_str());
            return 1;
        }
    }

    if (messages.empty()) {
        std::fprintf(stderr, "No messages loaded\n");
        return 1;
    }

    int warmup_n = std::min<int>(warmup, static_cast<int>(messages.size()));
    Tick tick{};
    for (int i = 0; i < warmup_n; ++i) {
        parser->fn(std::string_view(messages[i].data, messages[i].len), &tick);
    }

    std::vector<uint64_t> latencies;
    latencies.reserve(static_cast<size_t>(messages.size()) * iters);
    uint64_t total_ticks = 0;
    volatile double sink = 0.0;

    uint64_t t_start = ticks_now_cycles();
    for (int it = 0; it < iters; ++it) {
        for (const auto& m : messages) {
            Tick local{};
            uint64_t t0 = ticks_now_cycles();
            size_t n = parser->fn(std::string_view(m.data, m.len), &local);
            uint64_t t1 = ticks_now_cycles();
            latencies.push_back(t1 - t0);
            total_ticks += static_cast<uint64_t>(n);
            if (n > 0) {
                sink += local.bid + local.ask;
            }
        }
    }
    uint64_t t_end = ticks_now_cycles();
    (void)sink;

    std::sort(latencies.begin(), latencies.end());
    auto pct = [&](double p) -> uint64_t {
        if (latencies.empty()) return 0;
        size_t idx = static_cast<size_t>(latencies.size() * p);
        if (idx >= latencies.size()) idx = latencies.size() - 1;
        return latencies[idx];
    };

    uint64_t total_msgs = static_cast<uint64_t>(messages.size()) * static_cast<uint64_t>(iters);
    uint64_t total_cycles = t_end - t_start;
    double total_ns = static_cast<double>(tsc_to_ns_fast(total_cycles));
    double secs = total_ns / 1e9;
    double msgs_per_sec = secs > 0.0 ? (static_cast<double>(total_msgs) / secs) : 0.0;
    double ticks_per_sec = secs > 0.0 ? (static_cast<double>(total_ticks) / secs) : 0.0;

    uint64_t p50 = pct(0.50);
    uint64_t p95 = pct(0.95);
    uint64_t p99 = pct(0.99);
    uint64_t p999 = pct(0.999);
    uint64_t min = latencies.front();
    uint64_t max = latencies.back();
    double mean = 0.0;
    for (auto v : latencies) mean += static_cast<double>(v);
    mean /= static_cast<double>(latencies.size());

    std::printf("\nWS Parse Bench (%s)\n", venue.c_str());
    std::printf("messages=%llu iters=%d ticks=%llu\n",
                (unsigned long long)messages.size(), iters, (unsigned long long)total_ticks);
    std::printf("total_msgs=%llu total_cycles=%llu\n",
                (unsigned long long)total_msgs, (unsigned long long)total_cycles);
    std::printf("throughput: %.2f msg/s | %.2f tick/s\n", msgs_per_sec, ticks_per_sec);
    std::printf("latency (cycles): mean=%.1f p50=%llu p95=%llu p99=%llu p999=%llu min=%llu max=%llu\n",
                mean,
                (unsigned long long)p50,
                (unsigned long long)p95,
                (unsigned long long)p99,
                (unsigned long long)p999,
                (unsigned long long)min,
                (unsigned long long)max);
    double mean_ns = static_cast<double>(tsc_to_ns_fast(static_cast<uint64_t>(mean)));
    std::printf("latency (ns): mean=%.1f p50=%llu p99=%llu\n",
                mean_ns,
                (unsigned long long)tsc_to_ns_fast(p50),
                (unsigned long long)tsc_to_ns_fast(p99));
    return 0;
}
