// individual_stream_test.cpp - Test each exchange stream individually for freezes
// Usage: ./individual_stream_test <exchange> [duration_seconds]
// Example: ./individual_stream_test binance 30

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

#include "venue/venue_stream.h"
#include "binance_adapter.h"
#include "kraken_adapter.h"
#include "coinbase_adapter.h"
#include "bybit_adapter.h"
#include "okx_adapter.h"
#include "gateio_adapter.h"
#include "kucoin_adapter.h"
#include "utils/ticks.h"
#include "utils/units.h"
#include "config/config.h"

#include <string>

// Global state
static std::atomic<bool> g_shutdown{false};
static std::atomic<uint64_t> g_msg_count{0};
static std::atomic<uint64_t> g_last_msg_ns{0};
static std::atomic<uint64_t> g_heartbeat_count{0};

// Shared io_context for async operations
static std::unique_ptr<boost::asio::io_context> g_ioc;
static std::unique_ptr<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>> g_work;
static std::thread g_io_thread;
static std::unique_ptr<boost::asio::steady_timer> g_heartbeat_timer;

static void signal_handler(int sig) {
    (void)sig;
    fprintf(stderr, "\n🛑 Shutdown requested...\n");
    g_shutdown.store(true, std::memory_order_release);
}

// Heartbeat timer - detects if io_context is frozen
static void heartbeat_tick(const boost::system::error_code& ec) {
    if (ec == boost::asio::error::operation_aborted) return;
    if (g_shutdown.load(std::memory_order_relaxed)) return;

    uint64_t count = g_heartbeat_count.fetch_add(1, std::memory_order_relaxed) + 1;

    // Check for message freeze
    uint64_t last_ns = g_last_msg_ns.load(std::memory_order_relaxed);
    uint64_t now_ns = ticks_now_ns();
    double gap_sec = (last_ns > 0) ? (double)(now_ns - last_ns) / 1e9 : 0.0;

    if (count % 10 == 0) {  // Every 1 second (100ms * 10)
        uint64_t msgs = g_msg_count.load(std::memory_order_relaxed);
        if (gap_sec > 2.0) {
            fprintf(stderr, "⚠️  [%llu] msgs=%llu, STALE: %.1fs since last message!\n",
                    (unsigned long long)count, (unsigned long long)msgs, gap_sec);
        } else {
            fprintf(stderr, "💓 [%llu] msgs=%llu, gap=%.2fs\n",
                    (unsigned long long)count, (unsigned long long)msgs, gap_sec);
        }
    }

    // Schedule next heartbeat
    if (g_heartbeat_timer) {
        g_heartbeat_timer->expires_after(std::chrono::milliseconds(100));
        g_heartbeat_timer->async_wait(heartbeat_tick);
    }
}

// Quote callback
static void on_quote(const venue_quote_t *quote, void *user) {
    (void)user;
    g_msg_count.fetch_add(1, std::memory_order_relaxed);
    g_last_msg_ns.store(ticks_now_ns(), std::memory_order_relaxed);

    // Print first few quotes for debugging
    static int printed = 0;
    if (printed < 5) {
        fprintf(stderr, "📊 Quote: %s bid=%.6f ask=%.6f v=%d\n",
                quote->symbol, quote->bid, quote->ask, quote->venue_id);
        printed++;
    }
}

static void on_error(int venue_id, const char *msg, void *user) {
    (void)user;
    fprintf(stderr, "⚠️  venue %d error: %s\n", venue_id, msg);
}

static void on_status(int venue_id, venue_conn_status_t status, void *user) {
    (void)user;
    const char *status_str = "unknown";
    switch (status) {
        case VENUE_DISCONNECTED: status_str = "DISCONNECTED"; break;
        case VENUE_CONNECTING: status_str = "CONNECTING"; break;
        case VENUE_CONNECTED: status_str = "CONNECTED"; break;
        case VENUE_RECONNECTING: status_str = "RECONNECTING"; break;
        case VENUE_ERROR: status_str = "ERROR"; break;
    }
    fprintf(stderr, "📡 venue %d: %s\n", venue_id, status_str);
}

// Stream factory
static venue_stream_t *create_stream(const char *type, const venue_config_t *cfg) {
    if (strcmp(type, "binance") == 0)
        return binance_stream_create(cfg);
    if (strcmp(type, "kraken") == 0)
        return kraken_stream_create(cfg);
    if (strcmp(type, "coinbase") == 0)
        return coinbase_stream_create(cfg);
    if (strcmp(type, "bybit") == 0)
        return bybit_stream_create(cfg);
    if (strcmp(type, "okx") == 0)
        return okx_stream_create(cfg);
    if (strcmp(type, "gateio") == 0)
        return gateio_stream_create(cfg);
    if (strcmp(type, "kucoin") == 0)
        return kucoin_stream_create(cfg);
    return nullptr;
}

static const char* env_for_exchange(const char* exchange, const char* suffix) {
    const char* prefix = nullptr;
    if (strcmp(exchange, "binance") == 0) prefix = "BINANCE";
    else if (strcmp(exchange, "bybit") == 0) prefix = "BYBIT";
    else if (strcmp(exchange, "okx") == 0) prefix = "OKX";
    else if (strcmp(exchange, "kraken") == 0) prefix = "KRAKEN";
    else if (strcmp(exchange, "coinbase") == 0) prefix = "COINBASE";
    else if (strcmp(exchange, "kucoin") == 0) prefix = "KUCOIN";
    else if (strcmp(exchange, "gateio") == 0) prefix = "GATEIO";

    if (prefix) {
        std::string key = std::string(prefix) + "_" + suffix;
        if (const char* v = getenv(key.c_str())) {
            if (*v) return v;
        }
    }

    if (const char* v = getenv(suffix)) {
        if (*v) return v;
    }
    return nullptr;
}

static void print_usage(const char *prog) {
    fprintf(stderr, "Usage: %s <exchange> [duration_seconds]\n", prog);
    fprintf(stderr, "\nExchanges: binance, bybit, okx, kraken, kucoin, coinbase, gateio\n");
    fprintf(stderr, "\nExample: %s binance 30\n", prog);
}

int main(int argc, char *argv[]) {
    setvbuf(stdout, NULL, _IONBF, 0);
    setvbuf(stderr, NULL, _IONBF, 0);

    if (argc < 2) {
        print_usage(argv[0]);
        return 1;
    }

    const char *exchange = argv[1];
    int duration_sec = (argc > 2) ? atoi(argv[2]) : 30;

    fprintf(stderr, "═══════════════════════════════════════════════════════════════\n");
    fprintf(stderr, "  Individual Stream Test: %s\n", exchange);
    fprintf(stderr, "  Duration: %d seconds\n", duration_sec);
    fprintf(stderr, "═══════════════════════════════════════════════════════════════\n\n");

    signal(SIGINT, signal_handler);
    signal(SIGTERM, signal_handler);

    load_dotenv_env();

    // Create shared io_context
    g_ioc = std::make_unique<boost::asio::io_context>();
    g_work = std::make_unique<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>>(
        g_ioc->get_executor());

    // Start heartbeat timer
    g_heartbeat_timer = std::make_unique<boost::asio::steady_timer>(*g_ioc);
    g_heartbeat_timer->expires_after(std::chrono::milliseconds(100));
    g_heartbeat_timer->async_wait(heartbeat_tick);

    // Start io_context thread
    g_io_thread = std::thread([]() {
        fprintf(stderr, "🔄 IO thread started\n");
        g_ioc->run();
        fprintf(stderr, "🔄 IO thread stopped\n");
    });

    // Configure stream with minimal symbols for testing
    venue_config_t cfg = {};
    cfg.venue_id = 1;
    cfg.shared_ioc = g_ioc.get();
    cfg.ws_ping_interval_sec = 30;
    cfg.reconnect_delay_ms = 1000;
    cfg.max_reconnect_attempts = 3;
    cfg.depth_levels = 5;

    // Get API keys from environment (optional for public feeds)
    cfg.api_key = env_for_exchange(exchange, "API_KEY");
    cfg.api_secret = env_for_exchange(exchange, "API_SECRET");
    cfg.api_passphrase = env_for_exchange(exchange, "API_PASSPHRASE");  // For Coinbase/OKX/KuCoin

    // Test symbols - just BTC and ETH pairs (canonical format)
    std::vector<std::string> symbols = {"BTC/USDT", "ETH/USDT", "BTC/USDC", "ETH/USDC"};

    // Create the stream
    venue_stream_t *stream = create_stream(exchange, &cfg);
    if (!stream) {
        fprintf(stderr, "❌ Failed to create stream for: %s\n", exchange);
        print_usage(argv[0]);
        g_work.reset();
        g_ioc->stop();
        g_io_thread.join();
        return 1;
    }

    fprintf(stderr, "✓ Stream created for %s\n", exchange);
    fprintf(stderr, "✓ Symbols: ");
    for (auto& s : symbols) fprintf(stderr, "%s ", s.c_str());
    fprintf(stderr, "\n\n");

    // Attach handlers
    stream->attach_on_quote(stream, on_quote, nullptr);
    stream->attach_on_error(stream, on_error, nullptr);
    stream->attach_on_status(stream, on_status, nullptr);

    // Start the stream by connecting
    fprintf(stderr, "🚀 Connecting stream...\n");
    std::vector<const char*> sym_ptrs;
    for (auto& s : symbols) sym_ptrs.push_back(s.c_str());
    if (stream->preload_metadata(stream, sym_ptrs.data(), sym_ptrs.size()) != PRELOAD_OK) {
        fprintf(stderr, "❌ Preload failed\n");
        stream->destroy(stream);
        g_work.reset();
        g_ioc->stop();
        g_io_thread.join();
        return 1;
    }
    // Use CHANNEL_DEPTH for better BBO from orderbook (tickers may have issues on some venues)
    int channels = CHANNEL_QUOTES | CHANNEL_DEPTH;
    if (stream->connect(stream, sym_ptrs.data(), sym_ptrs.size(), channels) != 0) {
        fprintf(stderr, "❌ Failed to connect stream\n");
        stream->destroy(stream);
        g_work.reset();
        g_ioc->stop();
        g_io_thread.join();
        return 1;
    }

    // Run for specified duration
    auto start = std::chrono::steady_clock::now();
    while (!g_shutdown.load(std::memory_order_relaxed)) {
        auto elapsed = std::chrono::steady_clock::now() - start;
        if (std::chrono::duration_cast<std::chrono::seconds>(elapsed).count() >= duration_sec) {
            fprintf(stderr, "\n⏱️  Duration reached (%d seconds)\n", duration_sec);
            break;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(100));
    }

    // Stop everything
    fprintf(stderr, "\n🛑 Disconnecting stream...\n");
    stream->disconnect(stream);
    stream->destroy(stream);

    g_heartbeat_timer->cancel();
    g_work.reset();
    g_ioc->stop();
    g_io_thread.join();

    // Print results
    uint64_t total_msgs = g_msg_count.load(std::memory_order_relaxed);
    fprintf(stderr, "\n═══════════════════════════════════════════════════════════════\n");
    fprintf(stderr, "  Results for %s:\n", exchange);
    fprintf(stderr, "  Total messages: %llu\n", (unsigned long long)total_msgs);
    fprintf(stderr, "  Messages/sec: %.1f\n", (double)total_msgs / duration_sec);
    fprintf(stderr, "  Heartbeats: %llu\n", (unsigned long long)g_heartbeat_count.load());

    if (total_msgs == 0) {
        fprintf(stderr, "  ⚠️  WARNING: No messages received - stream may be broken!\n");
    } else {
        fprintf(stderr, "  ✓ Stream appears healthy\n");
    }
    fprintf(stderr, "═══════════════════════════════════════════════════════════════\n");

    return (total_msgs > 0) ? 0 : 1;
}
