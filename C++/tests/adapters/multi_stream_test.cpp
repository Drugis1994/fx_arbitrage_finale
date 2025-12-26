// multi_stream_test.cpp - Test multiple exchange streams simultaneously
// Usage: ./multi_stream_test <exchange1> <exchange2> ... [duration_seconds]
// Example: ./multi_stream_test binance okx 30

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
#include <map>
#include <mutex>
#include <string>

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

// Global state
static std::atomic<bool> g_shutdown{false};
static std::atomic<uint64_t> g_heartbeat_count{0};

// Per-venue stats
struct VenueStats {
    std::atomic<uint64_t> msg_count{0};
    std::atomic<uint64_t> last_msg_ns{0};
    venue_stream_t* stream{nullptr};
    std::string name;
    int venue_id;
};

static std::vector<VenueStats*> g_venues;
static std::mutex g_venues_mtx;

// Shared io_context
static std::unique_ptr<boost::asio::io_context> g_ioc;
static std::unique_ptr<boost::asio::executor_work_guard<boost::asio::io_context::executor_type>> g_work;
static std::thread g_io_thread;
static std::unique_ptr<boost::asio::steady_timer> g_heartbeat_timer;

static void signal_handler(int sig) {
    (void)sig;
    fprintf(stderr, "\n[SHUTDOWN] Signal received\n");
    g_shutdown.store(true, std::memory_order_release);
}

// Heartbeat timer
static void heartbeat_tick(const boost::system::error_code& ec) {
    if (ec == boost::asio::error::operation_aborted) return;
    if (g_shutdown.load(std::memory_order_relaxed)) return;

    uint64_t count = g_heartbeat_count.fetch_add(1, std::memory_order_relaxed) + 1;
    uint64_t now_ns = ticks_now_ns();

    if (count % 10 == 0) {  // Every 1 second
        fprintf(stderr, "\n[%llu] ", (unsigned long long)count/10);

        std::lock_guard<std::mutex> lock(g_venues_mtx);
        for (auto* v : g_venues) {
            uint64_t msgs = v->msg_count.load(std::memory_order_relaxed);
            uint64_t last_ns = v->last_msg_ns.load(std::memory_order_relaxed);
            double gap = (last_ns > 0) ? (double)(now_ns - last_ns) / 1e9 : 0.0;

            if (gap > 2.0) {
                fprintf(stderr, "%s:STALE(%.1fs) ", v->name.c_str(), gap);
            } else {
                fprintf(stderr, "%s:%llu ", v->name.c_str(), (unsigned long long)msgs);
            }
        }
    }

    // Schedule next heartbeat
    if (g_heartbeat_timer) {
        g_heartbeat_timer->expires_after(std::chrono::milliseconds(100));
        g_heartbeat_timer->async_wait(heartbeat_tick);
    }
}

// Quote callback - finds venue by id
static void on_quote(const venue_quote_t* quote, void* user) {
    (void)quote;
    VenueStats* stats = static_cast<VenueStats*>(user);
    stats->msg_count.fetch_add(1, std::memory_order_relaxed);
    stats->last_msg_ns.store(ticks_now_ns(), std::memory_order_relaxed);
}

static void on_error(int venue_id, const char* msg, void* user) {
    (void)user;
    fprintf(stderr, "\n[ERROR] venue %d: %s\n", venue_id, msg);
}

static void on_status(int venue_id, venue_conn_status_t status, void* user) {
    VenueStats* stats = static_cast<VenueStats*>(user);
    const char* status_str = "unknown";
    switch (status) {
        case VENUE_DISCONNECTED: status_str = "DISCONNECTED"; break;
        case VENUE_CONNECTING: status_str = "CONNECTING"; break;
        case VENUE_CONNECTED: status_str = "CONNECTED"; break;
        case VENUE_RECONNECTING: status_str = "RECONNECTING"; break;
        case VENUE_ERROR: status_str = "ERROR"; break;
    }
    fprintf(stderr, "\n[STATUS] %s (v%d): %s\n", stats->name.c_str(), venue_id, status_str);
}

// Stream factory
static venue_stream_t* create_stream(const char* type, const venue_config_t* cfg) {
    if (strcmp(type, "binance") == 0) return binance_stream_create(cfg);
    if (strcmp(type, "kraken") == 0) return kraken_stream_create(cfg);
    if (strcmp(type, "coinbase") == 0) return coinbase_stream_create(cfg);
    if (strcmp(type, "bybit") == 0) return bybit_stream_create(cfg);
    if (strcmp(type, "okx") == 0) return okx_stream_create(cfg);
    if (strcmp(type, "gateio") == 0) return gateio_stream_create(cfg);
    if (strcmp(type, "kucoin") == 0) return kucoin_stream_create(cfg);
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

static void print_usage(const char* prog) {
    fprintf(stderr, "Usage: %s <exchange1> [exchange2] ... [duration_seconds]\n", prog);
    fprintf(stderr, "\nExchanges: binance, bybit, okx, kraken, kucoin, coinbase, gateio\n");
    fprintf(stderr, "\nExamples:\n");
    fprintf(stderr, "  %s binance okx 30        # Test 2 exchanges for 30s\n", prog);
    fprintf(stderr, "  %s binance okx kraken    # Test 3 exchanges for 30s (default)\n", prog);
}

int main(int argc, char* argv[]) {
    setvbuf(stdout, NULL, _IONBF, 0);
    setvbuf(stderr, NULL, _IONBF, 0);

    if (argc < 2) {
        print_usage(argv[0]);
        return 1;
    }

    // Parse arguments - exchanges and optional duration
    std::vector<std::string> exchanges;
    int duration_sec = 30;

    for (int i = 1; i < argc; i++) {
        // Check if it's a number (duration)
        char* endptr;
        long val = strtol(argv[i], &endptr, 10);
        if (*endptr == '\0' && val > 0) {
            duration_sec = (int)val;
        } else {
            exchanges.push_back(argv[i]);
        }
    }

    if (exchanges.empty()) {
        print_usage(argv[0]);
        return 1;
    }

    fprintf(stderr, "═══════════════════════════════════════════════════════════════\n");
    fprintf(stderr, "  Multi-Stream Test: %zu exchanges\n", exchanges.size());
    fprintf(stderr, "  Exchanges: ");
    for (const auto& ex : exchanges) fprintf(stderr, "%s ", ex.c_str());
    fprintf(stderr, "\n  Duration: %d seconds\n", duration_sec);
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
        fprintf(stderr, "[IO] Thread started\n");
        g_ioc->run();
        fprintf(stderr, "[IO] Thread stopped\n");
    });

    // Test symbols
    std::vector<std::string> symbols = {"BTC/USDT", "ETH/USDT", "BTC/USDC", "ETH/USDC"};
    std::vector<const char*> sym_ptrs;
    for (auto& s : symbols) sym_ptrs.push_back(s.c_str());

    // Create streams for each exchange
    int venue_id = 1;
    for (const auto& exchange : exchanges) {
        auto* stats = new VenueStats();
        stats->name = exchange;
        stats->venue_id = venue_id;

        venue_config_t cfg = {};
        cfg.venue_id = venue_id++;
        cfg.shared_ioc = g_ioc.get();
        cfg.ws_ping_interval_sec = 30;
        cfg.reconnect_delay_ms = 1000;
        cfg.max_reconnect_attempts = 3;
        cfg.depth_levels = 5;
        cfg.api_key = env_for_exchange(exchange.c_str(), "API_KEY");
        cfg.api_secret = env_for_exchange(exchange.c_str(), "API_SECRET");
        cfg.api_passphrase = env_for_exchange(exchange.c_str(), "API_PASSPHRASE");

        venue_stream_t* stream = create_stream(exchange.c_str(), &cfg);
        if (!stream) {
            fprintf(stderr, "[ERROR] Failed to create stream for: %s\n", exchange.c_str());
            delete stats;
            continue;
        }

        stats->stream = stream;
        stream->attach_on_quote(stream, on_quote, stats);
        stream->attach_on_error(stream, on_error, stats);
        stream->attach_on_status(stream, on_status, stats);

        if (stream->preload_metadata(stream, sym_ptrs.data(), sym_ptrs.size()) != PRELOAD_OK) {
            fprintf(stderr, "[ERROR] Preload failed: %s\n", exchange.c_str());
            stream->destroy(stream);
            delete stats;
            continue;
        }

        int channels = CHANNEL_QUOTES | CHANNEL_DEPTH;
        if (stream->connect(stream, sym_ptrs.data(), sym_ptrs.size(), channels) != 0) {
            fprintf(stderr, "[ERROR] Failed to connect: %s\n", exchange.c_str());
            stream->destroy(stream);
            delete stats;
            continue;
        }

        {
            std::lock_guard<std::mutex> lock(g_venues_mtx);
            g_venues.push_back(stats);
        }
        fprintf(stderr, "[OK] Connected: %s (venue_id=%d)\n", exchange.c_str(), stats->venue_id);
    }

    if (g_venues.empty()) {
        fprintf(stderr, "[FATAL] No streams connected!\n");
        g_work.reset();
        g_ioc->stop();
        g_io_thread.join();
        return 1;
    }

    fprintf(stderr, "\n[RUNNING] %zu streams active, waiting %ds...\n", g_venues.size(), duration_sec);

    // Run for specified duration
    auto start = std::chrono::steady_clock::now();
    while (!g_shutdown.load(std::memory_order_relaxed)) {
        auto elapsed = std::chrono::steady_clock::now() - start;
        if (std::chrono::duration_cast<std::chrono::seconds>(elapsed).count() >= duration_sec) {
            fprintf(stderr, "\n\n[DONE] Duration reached (%d seconds)\n", duration_sec);
            break;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(100));
    }

    // Stop everything
    fprintf(stderr, "\n[CLEANUP] Disconnecting streams...\n");
    {
        std::lock_guard<std::mutex> lock(g_venues_mtx);
        for (auto* v : g_venues) {
            if (v->stream) {
                v->stream->disconnect(v->stream);
                v->stream->destroy(v->stream);
            }
        }
    }

    g_heartbeat_timer->cancel();
    g_work.reset();
    g_ioc->stop();
    g_io_thread.join();

    // Print results
    fprintf(stderr, "\n═══════════════════════════════════════════════════════════════\n");
    fprintf(stderr, "  Results:\n");
    fprintf(stderr, "═══════════════════════════════════════════════════════════════\n");

    uint64_t total_msgs = 0;
    bool any_failed = false;

    for (auto* v : g_venues) {
        uint64_t msgs = v->msg_count.load(std::memory_order_relaxed);
        total_msgs += msgs;
        double rate = (double)msgs / duration_sec;

        const char* status = (msgs > 0) ? "OK" : "FAILED";
        if (msgs == 0) any_failed = true;

        fprintf(stderr, "  %-10s: %8llu msgs (%7.1f/s) [%s]\n",
                v->name.c_str(), (unsigned long long)msgs, rate, status);
    }

    fprintf(stderr, "  ─────────────────────────────────────────────────────────────\n");
    fprintf(stderr, "  TOTAL     : %8llu msgs (%7.1f/s)\n",
            (unsigned long long)total_msgs, (double)total_msgs / duration_sec);
    fprintf(stderr, "═══════════════════════════════════════════════════════════════\n");

    // Cleanup
    for (auto* v : g_venues) delete v;

    return any_failed ? 1 : 0;
}
