#include "utils/async_logger.h"

#include <chrono>
#include <cstdio>
#include <thread>

#include "config/params.h"
#include "core/utils/thread_utils.h"

namespace async_log {

// Global state definitions
std::atomic<size_t> g_log_head{0};
std::atomic<size_t> g_log_tail{0};
log_entry_t g_log_ring[LOG_RING_CAP];
std::atomic<bool> g_log_enabled{false};
std::atomic<uint64_t> g_log_dropped{0};

namespace {
std::atomic<bool> g_log_running{false};
std::thread g_log_thread;

void write_entry(const log_entry_t& entry) {
    fprintf(stderr, "ts=%llu level=%s venue=%s event=%s",
            (unsigned long long)entry.ts_ms,
            entry.level,
            entry.venue,
            entry.event);
    if (entry.message[0]) {
        fprintf(stderr, " %s", entry.message);
    }
    fprintf(stderr, "\n");
}

void log_loop() {
    thread_utils::set_thread_name("async_log");
    while (g_log_running.load(std::memory_order_acquire)) {
        bool wrote = false;
        size_t tail = g_log_tail.load(std::memory_order_relaxed);
        size_t head = g_log_head.load(std::memory_order_acquire);

        while (tail != head) {
            write_entry(g_log_ring[tail]);
            tail = (tail + 1) & LOG_RING_MASK;
            wrote = true;
        }

        if (wrote) {
            g_log_tail.store(tail, std::memory_order_release);
            fflush(stderr);
        }

        std::this_thread::sleep_for(std::chrono::milliseconds(params::timing::ASYNC_LOGGER_SLEEP_MS));
    }

    // Drain remaining entries on shutdown
    size_t tail = g_log_tail.load(std::memory_order_relaxed);
    size_t head = g_log_head.load(std::memory_order_acquire);
    while (tail != head) {
        write_entry(g_log_ring[tail]);
        tail = (tail + 1) & LOG_RING_MASK;
    }
    g_log_tail.store(tail, std::memory_order_release);
    fflush(stderr);
}

} // anonymous namespace

void init() {
    if (g_log_enabled.load(std::memory_order_acquire)) {
        return;
    }

    g_log_running.store(true, std::memory_order_release);
    g_log_enabled.store(true, std::memory_order_release);
    g_log_thread = std::thread(log_loop);
}

void shutdown() {
    if (!g_log_enabled.exchange(false, std::memory_order_acq_rel)) {
        return;
    }

    g_log_running.store(false, std::memory_order_release);
    if (g_log_thread.joinable()) {
        g_log_thread.join();
    }
}

} // namespace async_log
