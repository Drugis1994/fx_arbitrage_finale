#pragma once

#include <atomic>

#include "utils/timer.h"

namespace adapter {

// Nonce generator for Kraken REST API
// Kraken requires strictly increasing nonces. We seed with wall time at first call,
// then use simple atomic increment - no CAS loop needed.
// This eliminates potential spinning under high REST concurrency.

namespace detail {
    inline std::atomic<uint64_t> g_kraken_nonce{0};
    inline std::atomic<bool> g_kraken_nonce_init{false};
}  // namespace detail

inline uint64_t kraken_next_nonce() {
    // One-time initialization: seed with current time in microseconds
    // Uses double-checked locking pattern but with relaxed atomics since
    // worst case is just a slightly higher starting nonce
    if (!detail::g_kraken_nonce_init.load(std::memory_order_relaxed)) {
        uint64_t seed = timer::wall_ms() * 1000;  // ms -> µs
        uint64_t prev = detail::g_kraken_nonce.load(std::memory_order_relaxed);
        if (seed > prev) {
            detail::g_kraken_nonce.store(seed, std::memory_order_relaxed);
        }
        detail::g_kraken_nonce_init.store(true, std::memory_order_relaxed);
    }
    // Simple atomic increment - no CAS loop, no spinning
    return detail::g_kraken_nonce.fetch_add(1, std::memory_order_relaxed);
}

}  // namespace adapter
