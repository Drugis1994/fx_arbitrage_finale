// new_websocket_test.cpp - Test new websocket files in adapters/ folder
// Tests BinanceWsInput, CoinbaseWsIn, OkxWsIn for connections and instrument loading
//
// Usage: ./new_websocket_test [binance|coinbase|okx|all] [duration_sec]

#include <boost/asio/io_context.hpp>
#include <boost/asio/executor_work_guard.hpp>
#include <boost/asio/steady_timer.hpp>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <chrono>
#include <thread>
#include <atomic>
#include <signal.h>
#include <vector>
#include <string>

// New websocket files
#include "../adapters/binance/binance_ws_input.h"

// For Coinbase/OKX we need adapters (WsIn classes are static handlers)
#include "../adapters/coinbase/coinbase_adapter.h"
#include "../adapters/okx/okx_adapter.h"
#include "venue/venue_stream.h"
#include "utils/ticks.h"
#include "config/config.h"

using namespace adapter;

// Global state
static std::atomic<bool> g_shutdown{false};
static std::atomic<uint64_t> g_quote_count{0};
static std::atomic<uint64_t> g_trade_count{0};
static std::atomic<uint64_t> g_depth_count{0};
static std::atomic<uint64_t> g_last_msg_ns{0};

static void signal_handler(int sig) {
    (void)sig;
    fprintf(stderr, "\nShutdown requested...\n");
    g_shutdown.store(true, std::memory_order_release);
}

// ============================================================================
// Test 1: BinanceWsInput (standalone new websocket class)
// ============================================================================
static int test_binance_ws_input(int duration_sec) {
    fprintf(stderr, "\n========================================\n");
    fprintf(stderr, "Testing: BinanceWsInput (new WS class)\n");
    fprintf(stderr, "========================================\n");

    boost::asio::io_context ioc;
    auto work = boost::asio::make_work_guard(ioc);

    BinanceWsInput ws_input(ioc);

    // Configure
    BinanceWsInputConfig cfg;
    cfg.venue_id = 1;
    cfg.ws_url = "wss://stream.binance.com:9443";
    cfg.ping_interval_sec = 30;
    cfg.depth_levels = 10;
    ws_input.set_config(cfg);

    // Set callbacks
    ws_input.on_quote([](const venue_quote_t& q) {
        g_quote_count.fetch_add(1, std::memory_order_relaxed);
        g_last_msg_ns.store(ticks_now_ns(), std::memory_order_relaxed);

        static int printed = 0;
        if (printed < 3) {
            fprintf(stderr, "  [Binance] Quote: %s bid=%.2f ask=%.2f\n",
                    q.symbol, q.bid, q.ask);
            printed++;
        }
    });

    ws_input.on_trade([](const venue_trade_t& t) {
        g_trade_count.fetch_add(1, std::memory_order_relaxed);
        g_last_msg_ns.store(ticks_now_ns(), std::memory_order_relaxed);

        static int printed = 0;
        if (printed < 3) {
            fprintf(stderr, "  [Binance] Trade: %s price=%.2f size=%.6f\n",
                    t.symbol, t.price, t.size);
            printed++;
        }
    });

    ws_input.on_depth([](const venue_depth_t& d) {
        (void)d;
        g_depth_count.fetch_add(1, std::memory_order_relaxed);
        g_last_msg_ns.store(ticks_now_ns(), std::memory_order_relaxed);
    });

    ws_input.on_status([](int venue_id, venue_conn_status_t status) {
        const char* s = "?";
        switch (status) {
            case VENUE_DISCONNECTED: s = "DISCONNECTED"; break;
            case VENUE_CONNECTING: s = "CONNECTING"; break;
            case VENUE_CONNECTED: s = "CONNECTED"; break;
            case VENUE_RECONNECTING: s = "RECONNECTING"; break;
            case VENUE_ERROR: s = "ERROR"; break;
        }
        fprintf(stderr, "  [Binance] Status: venue=%d %s\n", venue_id, s);
    });

    ws_input.on_error([](int venue_id, const char* msg) {
        fprintf(stderr, "  [Binance] Error: venue=%d %s\n", venue_id, msg);
    });

    // Test symbols
    std::vector<std::string> symbols = {"BTCUSDT", "ETHUSDT", "SOLUSDT"};

    fprintf(stderr, "Symbols: ");
    for (const auto& s : symbols) fprintf(stderr, "%s ", s.c_str());
    fprintf(stderr, "\n");

    // Start IO thread
    std::thread io_thread([&ioc]() {
        fprintf(stderr, "  IO thread started\n");
        ioc.run();
        fprintf(stderr, "  IO thread stopped\n");
    });

    // Connect with quotes and trades
    fprintf(stderr, "Connecting...\n");
    int channels = CHANNEL_QUOTES | CHANNEL_TRADES;
    if (!ws_input.connect(symbols, channels)) {
        fprintf(stderr, "  Failed to connect!\n");
        work.reset();
        ioc.stop();
        io_thread.join();
        return 1;
    }

    // Wait for data
    auto start = std::chrono::steady_clock::now();
    while (!g_shutdown.load(std::memory_order_relaxed)) {
        auto elapsed = std::chrono::steady_clock::now() - start;
        int secs = std::chrono::duration_cast<std::chrono::seconds>(elapsed).count();
        if (secs >= duration_sec) break;

        // Print progress every 5 seconds
        if (secs > 0 && secs % 5 == 0) {
            static int last_print = 0;
            if (secs != last_print) {
                fprintf(stderr, "  [%ds] quotes=%llu trades=%llu depth=%llu msg/s=%.1f\n",
                        secs,
                        (unsigned long long)g_quote_count.load(),
                        (unsigned long long)g_trade_count.load(),
                        (unsigned long long)g_depth_count.load(),
                        ws_input.messages_per_sec());
                last_print = secs;
            }
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(100));
    }

    // Cleanup
    fprintf(stderr, "Disconnecting...\n");
    ws_input.disconnect();
    work.reset();
    ioc.stop();
    io_thread.join();

    // Results
    uint64_t total = g_quote_count.load() + g_trade_count.load() + g_depth_count.load();
    fprintf(stderr, "\n--- BinanceWsInput Results ---\n");
    fprintf(stderr, "  Quotes: %llu\n", (unsigned long long)g_quote_count.load());
    fprintf(stderr, "  Trades: %llu\n", (unsigned long long)g_trade_count.load());
    fprintf(stderr, "  Depth:  %llu\n", (unsigned long long)g_depth_count.load());
    fprintf(stderr, "  Total:  %llu\n", (unsigned long long)total);
    fprintf(stderr, "  Status: %s\n", total > 0 ? "PASS" : "FAIL");

    return (total > 0) ? 0 : 1;
}

// ============================================================================
// Test 2: Coinbase via adapter (CoinbaseWsIn is a static handler)
// ============================================================================
static int test_coinbase_ws(int duration_sec) {
    fprintf(stderr, "\n========================================\n");
    fprintf(stderr, "Testing: Coinbase WS (via adapter)\n");
    fprintf(stderr, "========================================\n");

    // Reset counters
    g_quote_count.store(0);
    g_trade_count.store(0);
    g_depth_count.store(0);

    boost::asio::io_context ioc;
    auto work = boost::asio::make_work_guard(ioc);

    // Create stream via C interface
    venue_config_t cfg = {};
    cfg.venue_id = 2;
    cfg.shared_ioc = &ioc;
    cfg.ws_ping_interval_sec = 30;
    cfg.api_key = getenv("COINBASE_API_KEY");
    cfg.api_secret = getenv("COINBASE_API_SECRET");

    venue_stream_t* stream = coinbase_stream_create(&cfg);
    if (!stream) {
        fprintf(stderr, "  Failed to create Coinbase stream!\n");
        return 1;
    }

    // Callbacks
    stream->attach_on_quote(stream, [](const venue_quote_t* q, void*) {
        g_quote_count.fetch_add(1, std::memory_order_relaxed);
        g_last_msg_ns.store(ticks_now_ns(), std::memory_order_relaxed);

        static int printed = 0;
        if (printed < 3) {
            fprintf(stderr, "  [Coinbase] Quote: %s bid=%.2f ask=%.2f\n",
                    q->symbol, q->bid, q->ask);
            printed++;
        }
    }, nullptr);

    stream->attach_on_error(stream, [](int vid, const char* msg, void*) {
        fprintf(stderr, "  [Coinbase] Error: venue=%d %s\n", vid, msg);
    }, nullptr);

    stream->attach_on_status(stream, [](int vid, venue_conn_status_t st, void*) {
        const char* s = "?";
        switch (st) {
            case VENUE_DISCONNECTED: s = "DISCONNECTED"; break;
            case VENUE_CONNECTING: s = "CONNECTING"; break;
            case VENUE_CONNECTED: s = "CONNECTED"; break;
            case VENUE_RECONNECTING: s = "RECONNECTING"; break;
            case VENUE_ERROR: s = "ERROR"; break;
        }
        fprintf(stderr, "  [Coinbase] Status: venue=%d %s\n", vid, s);
    }, nullptr);

    // Coinbase uses BASE-QUOTE format with dash (BTC-USD, not BTC/USDT)
    std::vector<const char*> symbols = {"BTC-USD", "ETH-USD", "SOL-USD"};

    fprintf(stderr, "Symbols: ");
    for (auto s : symbols) fprintf(stderr, "%s ", s);
    fprintf(stderr, "\n");

    if (stream->preload_metadata(stream, symbols.data(), symbols.size()) != PRELOAD_OK) {
        fprintf(stderr, "  Preload failed!\n");
        stream->destroy(stream);
        return 1;
    }

    // Start IO thread
    std::thread io_thread([&ioc]() {
        fprintf(stderr, "  IO thread started\n");
        ioc.run();
        fprintf(stderr, "  IO thread stopped\n");
    });

    // Connect
    fprintf(stderr, "Connecting...\n");
    int channels = CHANNEL_QUOTES | CHANNEL_DEPTH;
    if (stream->connect(stream, symbols.data(), symbols.size(), channels) != 0) {
        fprintf(stderr, "  Failed to connect!\n");
        stream->destroy(stream);
        work.reset();
        ioc.stop();
        io_thread.join();
        return 1;
    }

    // Wait
    auto start = std::chrono::steady_clock::now();
    while (!g_shutdown.load(std::memory_order_relaxed)) {
        auto elapsed = std::chrono::steady_clock::now() - start;
        int secs = std::chrono::duration_cast<std::chrono::seconds>(elapsed).count();
        if (secs >= duration_sec) break;

        if (secs > 0 && secs % 5 == 0) {
            static int last_print = 0;
            if (secs != last_print) {
                fprintf(stderr, "  [%ds] quotes=%llu\n", secs,
                        (unsigned long long)g_quote_count.load());
                last_print = secs;
            }
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(100));
    }

    // Cleanup
    fprintf(stderr, "Disconnecting...\n");
    stream->disconnect(stream);
    stream->destroy(stream);
    work.reset();
    ioc.stop();
    io_thread.join();

    // Results
    uint64_t total = g_quote_count.load();
    fprintf(stderr, "\n--- Coinbase Results ---\n");
    fprintf(stderr, "  Quotes: %llu\n", (unsigned long long)total);
    fprintf(stderr, "  Status: %s\n", total > 0 ? "PASS" : "FAIL");

    return (total > 0) ? 0 : 1;
}

// ============================================================================
// Test 3: OKX via adapter (OkxWsIn is a static handler)
// ============================================================================
static int test_okx_ws(int duration_sec) {
    fprintf(stderr, "\n========================================\n");
    fprintf(stderr, "Testing: OKX WS (via adapter)\n");
    fprintf(stderr, "========================================\n");

    // Reset counters
    g_quote_count.store(0);
    g_trade_count.store(0);
    g_depth_count.store(0);

    boost::asio::io_context ioc;
    auto work = boost::asio::make_work_guard(ioc);

    venue_config_t cfg = {};
    cfg.venue_id = 3;
    cfg.shared_ioc = &ioc;
    cfg.ws_ping_interval_sec = 30;
    cfg.api_key = getenv("OKX_API_KEY");
    cfg.api_secret = getenv("OKX_API_SECRET");
    cfg.api_passphrase = getenv("OKX_PASSPHRASE");

    venue_stream_t* stream = okx_stream_create(&cfg);
    if (!stream) {
        fprintf(stderr, "  Failed to create OKX stream!\n");
        return 1;
    }

    // Callbacks
    stream->attach_on_quote(stream, [](const venue_quote_t* q, void*) {
        g_quote_count.fetch_add(1, std::memory_order_relaxed);
        g_last_msg_ns.store(ticks_now_ns(), std::memory_order_relaxed);

        static int printed = 0;
        if (printed < 3) {
            fprintf(stderr, "  [OKX] Quote: %s bid=%.2f ask=%.2f\n",
                    q->symbol, q->bid, q->ask);
            printed++;
        }
    }, nullptr);

    stream->attach_on_trade(stream, [](const venue_trade_t* t, void*) {
        g_trade_count.fetch_add(1, std::memory_order_relaxed);
        g_last_msg_ns.store(ticks_now_ns(), std::memory_order_relaxed);

        static int printed = 0;
        if (printed < 3) {
            fprintf(stderr, "  [OKX] Trade: %s price=%.2f\n", t->symbol, t->price);
            printed++;
        }
    }, nullptr);

    stream->attach_on_error(stream, [](int vid, const char* msg, void*) {
        fprintf(stderr, "  [OKX] Error: venue=%d %s\n", vid, msg);
    }, nullptr);

    stream->attach_on_status(stream, [](int vid, venue_conn_status_t st, void*) {
        const char* s = "?";
        switch (st) {
            case VENUE_DISCONNECTED: s = "DISCONNECTED"; break;
            case VENUE_CONNECTING: s = "CONNECTING"; break;
            case VENUE_CONNECTED: s = "CONNECTED"; break;
            case VENUE_RECONNECTING: s = "RECONNECTING"; break;
            case VENUE_ERROR: s = "ERROR"; break;
        }
        fprintf(stderr, "  [OKX] Status: venue=%d %s\n", vid, s);
    }, nullptr);

    // OKX uses INST-ID format (BTC-USDT)
    std::vector<const char*> symbols = {"BTC-USDT", "ETH-USDT", "SOL-USDT"};

    fprintf(stderr, "Symbols: ");
    for (auto s : symbols) fprintf(stderr, "%s ", s);
    fprintf(stderr, "\n");

    if (stream->preload_metadata(stream, symbols.data(), symbols.size()) != PRELOAD_OK) {
        fprintf(stderr, "  Preload failed!\n");
        stream->destroy(stream);
        return 1;
    }

    // Start IO thread
    std::thread io_thread([&ioc]() {
        fprintf(stderr, "  IO thread started\n");
        ioc.run();
        fprintf(stderr, "  IO thread stopped\n");
    });

    // Connect
    fprintf(stderr, "Connecting...\n");
    int channels = CHANNEL_QUOTES | CHANNEL_TRADES;
    if (stream->connect(stream, symbols.data(), symbols.size(), channels) != 0) {
        fprintf(stderr, "  Failed to connect!\n");
        stream->destroy(stream);
        work.reset();
        ioc.stop();
        io_thread.join();
        return 1;
    }

    // Wait
    auto start = std::chrono::steady_clock::now();
    while (!g_shutdown.load(std::memory_order_relaxed)) {
        auto elapsed = std::chrono::steady_clock::now() - start;
        int secs = std::chrono::duration_cast<std::chrono::seconds>(elapsed).count();
        if (secs >= duration_sec) break;

        if (secs > 0 && secs % 5 == 0) {
            static int last_print = 0;
            if (secs != last_print) {
                fprintf(stderr, "  [%ds] quotes=%llu trades=%llu\n", secs,
                        (unsigned long long)g_quote_count.load(),
                        (unsigned long long)g_trade_count.load());
                last_print = secs;
            }
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(100));
    }

    // Cleanup
    fprintf(stderr, "Disconnecting...\n");
    stream->disconnect(stream);
    stream->destroy(stream);
    work.reset();
    ioc.stop();
    io_thread.join();

    // Results
    uint64_t total = g_quote_count.load() + g_trade_count.load();
    fprintf(stderr, "\n--- OKX Results ---\n");
    fprintf(stderr, "  Quotes: %llu\n", (unsigned long long)g_quote_count.load());
    fprintf(stderr, "  Trades: %llu\n", (unsigned long long)g_trade_count.load());
    fprintf(stderr, "  Status: %s\n", total > 0 ? "PASS" : "FAIL");

    return (total > 0) ? 0 : 1;
}

// ============================================================================
// Main
// ============================================================================
int main(int argc, char* argv[]) {
    setvbuf(stdout, NULL, _IONBF, 0);
    setvbuf(stderr, NULL, _IONBF, 0);

    signal(SIGINT, signal_handler);
    signal(SIGTERM, signal_handler);

    load_dotenv_env();

    const char* exchange = (argc > 1) ? argv[1] : "all";
    int duration_sec = (argc > 2) ? atoi(argv[2]) : 15;

    fprintf(stderr, "================================================\n");
    fprintf(stderr, "  New WebSocket Test (adapters/ folder)\n");
    fprintf(stderr, "  Exchange: %s\n", exchange);
    fprintf(stderr, "  Duration: %d seconds per test\n", duration_sec);
    fprintf(stderr, "================================================\n");

    int result = 0;

    if (strcmp(exchange, "binance") == 0 || strcmp(exchange, "all") == 0) {
        result |= test_binance_ws_input(duration_sec);
    }

    if (strcmp(exchange, "coinbase") == 0 || strcmp(exchange, "all") == 0) {
        // Reset for next test
        g_quote_count.store(0);
        g_trade_count.store(0);
        g_depth_count.store(0);
        result |= test_coinbase_ws(duration_sec);
    }

    if (strcmp(exchange, "okx") == 0 || strcmp(exchange, "all") == 0) {
        // Reset for next test
        g_quote_count.store(0);
        g_trade_count.store(0);
        g_depth_count.store(0);
        result |= test_okx_ws(duration_sec);
    }

    fprintf(stderr, "\n================================================\n");
    fprintf(stderr, "  Final Result: %s\n", result == 0 ? "ALL PASSED" : "SOME FAILED");
    fprintf(stderr, "================================================\n");

    return result;
}
