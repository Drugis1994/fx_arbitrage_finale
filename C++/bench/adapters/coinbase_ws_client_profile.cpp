// coinbase_ws_client_profile.cpp - Profile WS connect/read/write overhead (uSockets client)

#include "websocket/ws_client_async.h"
#include <boost/asio/io_context.hpp>
#include <atomic>
#include <chrono>
#include <cstdio>
#include <mutex>
#include <thread>
#include <vector>
#include <algorithm>

using Clock = std::chrono::steady_clock;

int main(int argc, char** argv) {
    int duration_sec = 10;
    if (argc > 1) duration_sec = std::atoi(argv[1]);

    std::string url = "wss://advanced-trade-ws.coinbase.com";
    std::string sub = R"({"type":"subscribe","channel":"ticker","product_ids":["BTC-USD"]})";

    std::atomic<uint64_t> msg_count{0};
    std::vector<int64_t> cb_lat_ns;
    cb_lat_ns.reserve(20000);
    std::mutex lat_mtx;

    std::atomic<uint64_t> connect_ns{0};
    std::atomic<uint64_t> first_msg_ns{0};
    std::atomic<uint64_t> send_done_ns{0};

    boost::asio::io_context ioc;
    auto start = Clock::now();

    auto client = std::make_shared<WsClientAsync>(
        ioc,
        url,
        [&](std::string_view msg) {
            (void)msg;
            msg_count.fetch_add(1, std::memory_order_relaxed);

            auto cb_start = Clock::now();
            volatile size_t len = msg.size();
            (void)len;
            auto cb_end = Clock::now();

            int64_t lat = std::chrono::duration_cast<std::chrono::nanoseconds>(cb_end - cb_start).count();
            {
                std::lock_guard<std::mutex> lock(lat_mtx);
                if (cb_lat_ns.size() < 20000) cb_lat_ns.push_back(lat);
            }

            if (first_msg_ns.load(std::memory_order_relaxed) == 0) {
                uint64_t ns = static_cast<uint64_t>(
                    std::chrono::duration_cast<std::chrono::nanoseconds>(Clock::now() - start).count());
                uint64_t expected = 0;
                first_msg_ns.compare_exchange_strong(expected, ns, std::memory_order_relaxed);
            }
        },
        [](std::string_view err) {
            std::fprintf(stderr, "WS Error: %.*s\n", static_cast<int>(err.size()), err.data());
        }
    );

    client->set_ping_interval(30);
    client->set_on_connect([&]() {
        uint64_t ns = static_cast<uint64_t>(
            std::chrono::duration_cast<std::chrono::nanoseconds>(Clock::now() - start).count());
        connect_ns.store(ns, std::memory_order_relaxed);
        client->send_async(sub, [&](bool) {
            uint64_t done = static_cast<uint64_t>(
                std::chrono::duration_cast<std::chrono::nanoseconds>(Clock::now() - start).count());
            send_done_ns.store(done, std::memory_order_relaxed);
        });
    });

    client->start();
    std::thread io_thread([&]() { ioc.run(); });

    std::this_thread::sleep_for(std::chrono::seconds(duration_sec));

    client->stop();
    ioc.stop();
    io_thread.join();

    auto end = Clock::now();
    double elapsed = std::chrono::duration<double>(end - start).count();

    std::sort(cb_lat_ns.begin(), cb_lat_ns.end());
    auto percentile = [&](double p) -> double {
        if (cb_lat_ns.empty()) return 0.0;
        size_t idx = static_cast<size_t>(cb_lat_ns.size() * p);
        if (idx >= cb_lat_ns.size()) idx = cb_lat_ns.size() - 1;
        return cb_lat_ns[idx] / 1000.0;
    };

    std::printf("Coinbase WS client profile (uSockets)\n");
    std::printf("duration: %.2f sec  msgs: %llu  msgs/s: %.1f\n",
                elapsed, (unsigned long long)msg_count.load(),
                msg_count.load() / elapsed);

    std::printf("connect_ms: %.2f  first_msg_ms: %.2f  send_done_ms: %.2f\n",
                connect_ns.load() / 1e6,
                first_msg_ns.load() / 1e6,
                send_done_ns.load() / 1e6);

    std::printf("callback latency (us): p50=%.2f p95=%.2f p99=%.2f p999=%.2f\n",
                percentile(0.50), percentile(0.95),
                percentile(0.99), percentile(0.999));

    return 0;
}
