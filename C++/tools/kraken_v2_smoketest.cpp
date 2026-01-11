#include "kraken_constants.h"
#include "kraken_ws_auth.h"
#include "fast_order_json.h"
#include "config/config_dotenv.h"
#include "infra/tsc_timer.h"
#include "utils/timer.h"
#include "kraken/kraken_ws_client_usocket.h"

#include <simdjson.h>

#include <atomic>
#include <algorithm>
#include <chrono>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <string>
#include <thread>
#include <vector>

#include <sys/resource.h>

namespace {

constexpr int kDefaultDurationSec = 10;

uint64_t process_cpu_ns() {
    struct rusage ru {};
    if (getrusage(RUSAGE_SELF, &ru) != 0) return 0;
    const uint64_t user_ns =
        static_cast<uint64_t>(ru.ru_utime.tv_sec) * 1000000000ULL +
        static_cast<uint64_t>(ru.ru_utime.tv_usec) * 1000ULL;
    const uint64_t sys_ns =
        static_cast<uint64_t>(ru.ru_stime.tv_sec) * 1000000000ULL +
        static_cast<uint64_t>(ru.ru_stime.tv_usec) * 1000ULL;
    return user_ns + sys_ns;
}

struct Args {
    std::string symbol{"XBT/USD"};
    int duration_sec{kDefaultDurationSec};
    bool private_mode{false};
};

Args parse_args(int argc, char** argv) {
    Args args;
    for (int i = 1; i < argc; ++i) {
        const std::string_view arg(argv[i]);
        if (arg == "--symbol" && i + 1 < argc) {
            args.symbol = argv[++i];
        } else if (arg == "--duration" && i + 1 < argc) {
            args.duration_sec = std::max(1, std::atoi(argv[++i]));
        } else if (arg == "--private") {
            args.private_mode = true;
        }
    }
    return args;
}

std::string build_public_subscribe(const std::string& symbol, std::string_view channel) {
    std::string msg;
    msg.reserve(160 + symbol.size());
    msg.append("{\"").append(adapter::kraken::kJsonFieldMethod).append("\":\"")
       .append(adapter::kraken::kWsMethodSubscribe).append("\",\"")
       .append(adapter::kraken::kJsonFieldParams).append("\":{\"")
       .append(adapter::kraken::kJsonFieldChannel).append("\":\"")
       .append(channel.data(), channel.size()).append("\",\"")
       .append(adapter::kraken::kJsonFieldSymbol).append("\":[\"")
       .append(symbol).append("\"]}}");
    return msg;
}

} // namespace

int main(int argc, char** argv) {
    dotenv::load();
    tsc_init();

    const Args args = parse_args(argc, argv);

    const std::string subscribe = build_public_subscribe(args.symbol, adapter::kraken::kWsChannelTrades);
    auto ws = std::make_shared<adapter::KrakenWsClientUsocket>();
    ws->set_ping_interval_ms(params::venues::kraken::WS_PING_SEC * 1000);
    ws->set_app_ping_payload(std::string(adapter::kraken::kWsPingPayloadV2));
    ws->set_write_payload(subscribe);

    std::vector<uint32_t> lat_us;
    lat_us.reserve(500000);
    uint64_t msg_count = 0;
    uint64_t parse_errors = 0;

    simdjson::ondemand::parser parser;
    adapter::KrakenWsClientUsocket* ws_ptr = ws.get();

    const auto on_msg = [&](std::string_view msg) {
        ++msg_count;
        const uint64_t rx_ns = ws_ptr->last_rx_ns();
        if (rx_ns != 0) {
            const uint64_t now_ns = timer::mono_ns();
            lat_us.push_back(static_cast<uint32_t>((now_ns - rx_ns) / 1000ULL));
        }
        simdjson::padded_string padded(msg.data(), msg.size());
        if (parser.iterate(padded).error()) {
            ++parse_errors;
        }
    };

    const auto on_err = [](std::string_view err) {
        if (!err.empty()) {
            std::fprintf(stderr, "ws_error: %.*s\n", static_cast<int>(err.size()), err.data());
        }
    };

    if (!ws->connect(adapter::kraken::kWsPublicV2,
                     []() {},
                     on_msg,
                     [](int /*code*/) {},
                     on_err)) {
        std::fprintf(stderr, "kraken_v2_smoketest: failed to start public WS\n");
        return 1;
    }

    const uint64_t wall_start_ns = timer::mono_ns();
    const uint64_t cpu_start_ns = process_cpu_ns();

    std::this_thread::sleep_for(std::chrono::seconds(args.duration_sec));

    ws->close();
    ws->stop();

    const uint64_t wall_end_ns = timer::mono_ns();
    const uint64_t cpu_end_ns = process_cpu_ns();

    const double wall_sec = static_cast<double>(wall_end_ns - wall_start_ns) / 1e9;
    const double cpu_sec = static_cast<double>(cpu_end_ns - cpu_start_ns) / 1e9;
    const double cpu_pct = (wall_sec > 0.0) ? (cpu_sec / wall_sec * 100.0) : 0.0;
    const double msgs_per_sec = (wall_sec > 0.0) ? (static_cast<double>(msg_count) / wall_sec) : 0.0;

    uint32_t p50 = 0;
    uint32_t p99 = 0;
    if (!lat_us.empty()) {
        std::sort(lat_us.begin(), lat_us.end());
        const size_t n = lat_us.size();
        p50 = lat_us[(n * 50) / 100];
        p99 = lat_us[(n * 99) / 100];
    }

    const auto stats = ws->stats();
    std::printf("kraken_v2_smoketest (public)\n");
    std::printf("  symbol=%s channel=trades duration_sec=%d\n",
                args.symbol.c_str(), args.duration_sec);
    std::printf("  messages=%llu parse_errors=%llu msgs_per_sec=%.2f cpu_pct=%.2f\n",
                static_cast<unsigned long long>(msg_count),
                static_cast<unsigned long long>(parse_errors),
                msgs_per_sec, cpu_pct);
    std::printf("  p50_us=%u p99_us=%u samples=%zu\n", p50, p99, lat_us.size());
    std::printf("  ping_sent=%llu pong_received=%llu close_frames=%llu send_drops=%llu reconnects=%llu\n",
                static_cast<unsigned long long>(stats.ping_sent),
                static_cast<unsigned long long>(stats.pong_received),
                static_cast<unsigned long long>(stats.close_received),
                static_cast<unsigned long long>(stats.send_queue_drops),
                static_cast<unsigned long long>(stats.reconnects));

    if (!args.private_mode) {
        return 0;
    }

    const char* api_key = std::getenv("KRAKEN_API_KEY");
    const char* api_secret = std::getenv("KRAKEN_API_SECRET");
    if (!api_key || !api_secret || !*api_key || !*api_secret) {
        std::fprintf(stderr, "kraken_v2_smoketest: missing KRAKEN_API_KEY/KRAKEN_API_SECRET\n");
        return 0;
    }

    adapter::KrakenWsAuth auth(api_key, api_secret, adapter::kraken::kRestBaseUrl);
    if (!auth.fetch_ws_token()) {
        std::fprintf(stderr, "kraken_v2_smoketest: failed to fetch WS token\n");
        return 1;
    }
    auto token = auth.token_view();
    if (!token) {
        std::fprintf(stderr, "kraken_v2_smoketest: token missing\n");
        return 1;
    }

    char buf[params::buffers::FAST_ORDER_JSON_BUFFER];
    int len = fast_json::build_kraken_subscribe_executions(
        buf, 1, token.view, false, true, true);
    std::string exec_msg(buf, static_cast<size_t>(len));
    len = fast_json::build_kraken_subscribe_balances(buf, 2, token.view, true);
    std::string bal_msg(buf, static_cast<size_t>(len));

    auto ws_priv = std::make_shared<adapter::KrakenWsClientUsocket>();
    ws_priv->set_ping_interval_ms(params::venues::kraken::WS_PING_SEC * 1000);
    ws_priv->set_app_ping_payload(std::string(adapter::kraken::kWsPingPayloadV2));
    ws_priv->set_write_payload(exec_msg);
    ws_priv->add_write_payload(bal_msg);

    uint64_t priv_msgs = 0;
    uint64_t priv_parse_errors = 0;
    uint64_t priv_acks = 0;
    std::vector<uint32_t> priv_lat_us;
    priv_lat_us.reserve(200000);

    std::atomic<bool> balances_ack{false};
    std::atomic<bool> executions_ack{false};
    std::atomic<bool> balances_snapshot{false};

    simdjson::dom::parser priv_parser;
    adapter::KrakenWsClientUsocket* ws_priv_ptr = ws_priv.get();
    const auto on_priv_msg = [&](std::string_view msg) {
        ++priv_msgs;
        const uint64_t rx_ns = ws_priv_ptr->last_rx_ns();
        if (rx_ns != 0) {
            const uint64_t now_ns = timer::mono_ns();
            priv_lat_us.push_back(static_cast<uint32_t>((now_ns - rx_ns) / 1000ULL));
        }
        simdjson::padded_string padded(msg.data(), msg.size());
        simdjson::dom::element doc;
        if (priv_parser.parse(padded).get(doc) != simdjson::SUCCESS) {
            ++priv_parse_errors;
            return;
        }

        std::string_view method_sv;
        auto method_elem = doc[adapter::kraken::kJsonFieldMethod];
        auto method_res = method_elem.get_string();
        if (!method_res.error()) {
            method_sv = method_res.value();
            if (method_sv == adapter::kraken::kWsMethodSubscribe) {
                bool success = false;
                auto success_res = doc[adapter::kraken::kJsonFieldSuccess].get_bool();
                if (!success_res.error()) success = success_res.value();

                std::string_view channel_sv;
                auto result_elem = doc["result"];
                simdjson::dom::object result_obj;
                if (result_elem.get_object().get(result_obj) == simdjson::SUCCESS) {
                    auto ch_res = result_obj[adapter::kraken::kJsonFieldChannel].get_string();
                    if (!ch_res.error()) channel_sv = ch_res.value();
                }
                if (channel_sv.empty()) {
                    auto params_elem = doc[adapter::kraken::kJsonFieldParams];
                    simdjson::dom::object params_obj;
                    if (params_elem.get_object().get(params_obj) == simdjson::SUCCESS) {
                        auto ch_res = params_obj[adapter::kraken::kJsonFieldChannel].get_string();
                        if (!ch_res.error()) channel_sv = ch_res.value();
                    }
                }

                if (success) ++priv_acks;
                if (channel_sv == adapter::kraken::kWsChannelBalances) {
                    balances_ack.store(success, std::memory_order_relaxed);
                } else if (channel_sv == adapter::kraken::kWsChannelExecutions) {
                    executions_ack.store(success, std::memory_order_relaxed);
                }
            }
        }

        std::string_view channel_sv;
        auto channel_elem = doc[adapter::kraken::kJsonFieldChannel];
        auto channel_res = channel_elem.get_string();
        if (!channel_res.error()) {
            channel_sv = channel_res.value();
        }
        if (channel_sv == adapter::kraken::kWsChannelBalances) {
            std::string_view type_sv;
            auto type_res = doc[adapter::kraken::kJsonFieldType].get_string();
            if (!type_res.error()) type_sv = type_res.value();
            if (type_sv.empty() || type_sv == "snapshot") {
                balances_snapshot.store(true, std::memory_order_relaxed);
            }
        }
    };

    if (!ws_priv->connect(adapter::kraken::kWsPrivateV2,
                          []() {},
                          on_priv_msg,
                          [](int /*code*/) {},
                          on_err)) {
        std::fprintf(stderr, "kraken_v2_smoketest: failed to start private WS\n");
        return 1;
    }

    const uint64_t wait_start_ms = timer::mono_ms();
    while (!balances_snapshot.load(std::memory_order_relaxed) &&
           (timer::mono_ms() - wait_start_ms) < 2000) {
        std::this_thread::sleep_for(std::chrono::milliseconds(10));
    }
    if (!balances_snapshot.load(std::memory_order_relaxed)) {
        std::fprintf(stderr, "kraken_v2_smoketest: balances snapshot not received within 2s\n");
    }

    std::this_thread::sleep_for(std::chrono::seconds(args.duration_sec));

    ws_priv->close();
    ws_priv->stop();

    uint32_t priv_p50 = 0;
    uint32_t priv_p99 = 0;
    if (!priv_lat_us.empty()) {
        std::sort(priv_lat_us.begin(), priv_lat_us.end());
        const size_t n = priv_lat_us.size();
        priv_p50 = priv_lat_us[(n * 50) / 100];
        priv_p99 = priv_lat_us[(n * 99) / 100];
    }

    const auto priv_stats = ws_priv->stats();
    std::printf("kraken_v2_smoketest (private)\n");
    std::printf("  balances_ack=%s executions_ack=%s snapshot=%s acks=%llu messages=%llu parse_errors=%llu\n",
                balances_ack.load(std::memory_order_relaxed) ? "true" : "false",
                executions_ack.load(std::memory_order_relaxed) ? "true" : "false",
                balances_snapshot.load(std::memory_order_relaxed) ? "true" : "false",
                static_cast<unsigned long long>(priv_acks),
                static_cast<unsigned long long>(priv_msgs),
                static_cast<unsigned long long>(priv_parse_errors));
    std::printf("  p50_us=%u p99_us=%u samples=%zu\n",
                priv_p50, priv_p99, priv_lat_us.size());
    std::printf("  ping_sent=%llu pong_received=%llu close_frames=%llu send_drops=%llu reconnects=%llu\n",
                static_cast<unsigned long long>(priv_stats.ping_sent),
                static_cast<unsigned long long>(priv_stats.pong_received),
                static_cast<unsigned long long>(priv_stats.close_received),
                static_cast<unsigned long long>(priv_stats.send_queue_drops),
                static_cast<unsigned long long>(priv_stats.reconnects));
    return 0;
}
