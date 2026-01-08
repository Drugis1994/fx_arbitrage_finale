// tri_audit.cpp - runtime instrumentation helpers for tri-signal verification

#include "trading/bot/tri_audit.h"
#include "core/config/params.h"
#include "core/utils/ticks.h"

#include <atomic>

namespace {
std::atomic<int> g_freeze_requested{0};
std::atomic<int> g_freeze_started{0};
std::atomic<int> g_freeze_completed{0};
std::atomic<uint64_t> g_freeze_until_cycles{0};
std::atomic<uint64_t> g_freeze_start_cycles{0};
std::atomic<int> g_signal_during_freeze{0};
}  // namespace

void tri_audit_request_freeze(uint64_t now_cycles) {
    (void)now_cycles;
    if (g_freeze_started.load(std::memory_order_relaxed)) {
        return;
    }
    int expected = 0;
    g_freeze_requested.compare_exchange_strong(
        expected, 1, std::memory_order_relaxed, std::memory_order_relaxed);
}

bool tri_audit_start_freeze_if_requested(uint64_t now_cycles) {
    int expected = 1;
    if (!g_freeze_requested.compare_exchange_strong(
            expected, 0, std::memory_order_relaxed, std::memory_order_relaxed)) {
        return false;
    }
    if (g_freeze_started.exchange(1, std::memory_order_relaxed)) {
        return false;
    }
    static const uint64_t kFreezeCycles =
        ticks_ns_to_cycles(params::apps::TRI_AUDIT_FREEZE_NS);
    uint64_t until = now_cycles + kFreezeCycles;
    g_freeze_start_cycles.store(now_cycles, std::memory_order_relaxed);
    g_freeze_until_cycles.store(until, std::memory_order_relaxed);
    return true;
}

bool tri_audit_should_block_ingest(uint64_t now_cycles) {
    uint64_t until = g_freeze_until_cycles.load(std::memory_order_relaxed);
    return (until != 0 && now_cycles < until);
}

void tri_audit_note_signal(uint64_t now_cycles) {
    if (tri_audit_should_block_ingest(now_cycles)) {
        g_signal_during_freeze.store(1, std::memory_order_relaxed);
    }
}

bool tri_audit_signal_during_freeze(void) {
    return g_signal_during_freeze.load(std::memory_order_relaxed) != 0;
}

bool tri_audit_freeze_completed(uint64_t now_cycles) {
    uint64_t until = g_freeze_until_cycles.load(std::memory_order_relaxed);
    if (until == 0 || now_cycles < until) {
        return false;
    }
    int expected = 0;
    return g_freeze_completed.compare_exchange_strong(
        expected, 1, std::memory_order_relaxed, std::memory_order_relaxed);
}

uint64_t tri_audit_freeze_until_cycles(void) {
    return g_freeze_until_cycles.load(std::memory_order_relaxed);
}
