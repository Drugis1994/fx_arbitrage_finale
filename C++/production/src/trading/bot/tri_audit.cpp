// tri_audit.cpp - runtime instrumentation helpers for tri-signal verification

#include "trading/bot/tri_audit.h"
#include "core/config/params.h"

#include <atomic>

namespace {
std::atomic<int> g_freeze_requested{0};
std::atomic<int> g_freeze_started{0};
std::atomic<int> g_freeze_completed{0};
std::atomic<uint64_t> g_freeze_until_ns{0};
std::atomic<uint64_t> g_freeze_start_ns{0};
std::atomic<int> g_signal_during_freeze{0};
}  // namespace

void tri_audit_request_freeze(uint64_t now_ns) {
    (void)now_ns;
    if (g_freeze_started.load(std::memory_order_relaxed)) {
        return;
    }
    int expected = 0;
    g_freeze_requested.compare_exchange_strong(
        expected, 1, std::memory_order_relaxed, std::memory_order_relaxed);
}

bool tri_audit_start_freeze_if_requested(uint64_t now_ns) {
    int expected = 1;
    if (!g_freeze_requested.compare_exchange_strong(
            expected, 0, std::memory_order_relaxed, std::memory_order_relaxed)) {
        return false;
    }
    if (g_freeze_started.exchange(1, std::memory_order_relaxed)) {
        return false;
    }
    uint64_t until = now_ns + params::apps::TRI_AUDIT_FREEZE_NS;
    g_freeze_start_ns.store(now_ns, std::memory_order_relaxed);
    g_freeze_until_ns.store(until, std::memory_order_relaxed);
    return true;
}

bool tri_audit_should_block_ingest(uint64_t now_ns) {
    uint64_t until = g_freeze_until_ns.load(std::memory_order_relaxed);
    return (until != 0 && now_ns < until);
}

void tri_audit_note_signal(uint64_t now_ns) {
    if (tri_audit_should_block_ingest(now_ns)) {
        g_signal_during_freeze.store(1, std::memory_order_relaxed);
    }
}

bool tri_audit_signal_during_freeze(void) {
    return g_signal_during_freeze.load(std::memory_order_relaxed) != 0;
}

bool tri_audit_freeze_completed(uint64_t now_ns) {
    uint64_t until = g_freeze_until_ns.load(std::memory_order_relaxed);
    if (until == 0 || now_ns < until) {
        return false;
    }
    int expected = 0;
    return g_freeze_completed.compare_exchange_strong(
        expected, 1, std::memory_order_relaxed, std::memory_order_relaxed);
}

uint64_t tri_audit_freeze_until_ns(void) {
    return g_freeze_until_ns.load(std::memory_order_relaxed);
}
