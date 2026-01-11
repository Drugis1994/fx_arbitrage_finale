#include "config/config_dotenv.h"
#include "utils/timer.h"
#include "websocket/ws_client_async.h"

#include <boost/asio/io_context.hpp>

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
    std::string symbol{"BTC-USDT"};
    std::string channel{"bbo-tbt"};
    std::string ws_url{"wss://wseea.okx.com:8443/ws/v5/public"};
    int duration_sec{kDefaultDurationSec};
};

Args parse_args(int argc, char** argv) {
    Args args;
    for (int i = 1; i < argc; ++i) {
        const std::string_view arg(argv[i]);
        if (arg == "--symbol" && i + 1 < argc) {
            args.symbol = argv[++i];
        } else if (arg == "--channel" && i + 1 < argc) {
            args.channel = argv[++i];
        } else if (arg == "--url" && i + 1 < argc) {
            args.ws_url = argv[++i];
        } else if (arg == "--duration" && i + 1 < argc) {
            args.duration_sec = std::max(1, std::atoi(argv[++i]));
        }
    }
    return args;
}

std::string build_subscribe(const std::string& channel, const std::string& symbol) {
    std::string msg;
    msg.reserve(64 + channel.size() + symbol.size());
    msg.append("{\"op\":\"subscribe\",\"args\":[{\"channel\":\"")
       .append(channel)
       .append("\",\"instId\":\"")
       .append(symbol)
       .append("\"}]}");
    return msg;
}

} // namespace

int main(int argc, char** argv) {
    dotenv::load();

    const Args args = parse_args(argc, argv);
    const std::string subscribe = build_subscribe(args.channel, args.symbol);

    boost::asio::io_context ioc;
    auto ws = std::make_shared<WsClientAsync>(
        ioc,
        args.ws_url,
        WsClientAsync::MessageCb{},
        [](std::string_view err) {
            if (!err.empty()) {
                std::fprintf(stderr, "ws_error: %.*s\n",
                             static_cast<int>(err.size()), err.data());
            }
        });

    ws->set_write_payload(subscribe);

    std::vector<uint32_t> lat_us;
    lat_us.reserve(1'000'000);
    uint64_t text_frames = 0;
    uint64_t binary_frames = 0;

    WsClientAsync* ws_ptr = ws.get();
    ws->set_message_callback([&](std::string_view /*msg*/, uint8_t opcode) {
        if (opcode == 0x2) {
            ++binary_frames;
            return;
        }
        if (opcode != 0x1) return;
        ++text_frames;
        const uint64_t rx_ns = ws_ptr->last_rx_ns();
        if (rx_ns != 0) {
            const uint64_t now_ns = timer::mono_ns();
            lat_us.push_back(static_cast<uint32_t>((now_ns - rx_ns) / 1000ULL));
        }
    });

    const uint64_t wall_start_ns = timer::mono_ns();
    const uint64_t cpu_start_ns = process_cpu_ns();

    ws->start();
    std::this_thread::sleep_for(std::chrono::seconds(args.duration_sec));
    ws->stop();

    const uint64_t wall_end_ns = timer::mono_ns();
    const uint64_t cpu_end_ns = process_cpu_ns();

    const double wall_sec = static_cast<double>(wall_end_ns - wall_start_ns) / 1e9;
    const double cpu_sec = static_cast<double>(cpu_end_ns - cpu_start_ns) / 1e9;
    const double cpu_pct = (wall_sec > 0.0) ? (cpu_sec / wall_sec * 100.0) : 0.0;
    const double frames_per_sec = (wall_sec > 0.0) ? (static_cast<double>(text_frames) / wall_sec) : 0.0;

    uint32_t p50 = 0;
    uint32_t p99 = 0;
    if (!lat_us.empty()) {
        std::sort(lat_us.begin(), lat_us.end());
        const size_t n = lat_us.size();
        p50 = lat_us[(n * 50) / 100];
        p99 = lat_us[(n * 99) / 100];
    }

    std::printf("okx_ws_smoketest\n");
    std::printf("  url=%s channel=%s symbol=%s\n",
                args.ws_url.c_str(), args.channel.c_str(), args.symbol.c_str());
    std::printf("  duration_sec=%d text_frames=%llu binary_frames=%llu\n",
                args.duration_sec,
                static_cast<unsigned long long>(text_frames),
                static_cast<unsigned long long>(binary_frames));
    std::printf("  frames_per_sec=%.2f cpu_pct=%.2f p50_us=%u p99_us=%u samples=%zu\n",
                frames_per_sec, cpu_pct, p50, p99, lat_us.size());
    return 0;
}
