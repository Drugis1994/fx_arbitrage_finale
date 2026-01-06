#pragma once

#include <cstddef>

namespace params {

// =============================================================================
// EXECUTION - Async (adapter pools)
// =============================================================================
// NOTE: Sync-only build (Run.cpp static_assert) => async params are DEAD here.

namespace apps {
    // Sync-only trading mode (hard disables async/burst paths)
    constexpr bool   ENABLE_ASYNC_ENGINE_EVAL = false;  // DEAD in sync-only build
}

namespace adapters {
    // Async-only; unused in sync-only build.
    constexpr size_t ASYNC_ORDER_POOL_DEFAULT_SIZE = 8;   // Default async order pool slots
    constexpr size_t ASYNC_ORDER_POOL_BASE_SIZE    = 16;  // BaseAdapter async order pool slots
    constexpr size_t ASYNC_ORDER_POOL_BINANCE_FIX_SIZE = 32; // Binance FIX async pool slots
    constexpr size_t ASYNC_ORDER_POOL_MAX_SIZE     = 64;  // Maximum async order pool slots (bitmask limit)
    constexpr size_t ASYNC_ORDER_CONTEXT_POOL_SIZE = 32;  // Lock-free async order context pool size
    constexpr int    IO_THREAD_COUNT               = 1;   // IO threads per adapter
    constexpr size_t LATENCY_BUCKET_COUNT          = 100; // Adapter latency histogram buckets
}

} // namespace params
