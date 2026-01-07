#pragma once
// base_adapter_async.h - Async order operations for BaseAdapter
// Split from base_adapter.h for better organization
//
// This file is included by base_adapter.h and provides:
// - place_market_async_impl()
// - place_ioc_async_impl()
// - poll_async_order_impl()
// - free_async_order_impl()

// NOTE: This file is meant to be included inside the BaseAdapter template class
// It uses state_, derived(), Traits, order_pool_, rest_async_*, etc. from parent

public:
    // =========================================================================
    // Async Order Operations (default implementations)
    // =========================================================================
    // These defaults return nullptr (not supported). Adapters with WebSocket
    // order APIs (Binance, OKX, Bybit) override these with true async.
    // REST-only adapters can use a thread-pool wrapper for async behavior.

    /**
     * Default place_market_async - REST async wrapper.
     * Override in adapters with WebSocket order support.
     */
    async_order_t* place_market_async_impl(const char* symbol, const char* side,
                                            double size, on_async_order_cb cb, void* user) {
        (void)symbol;
        (void)side;
        (void)size;
        (void)cb;
        (void)user;
        log_event(Traits::name, "async_disabled", "OrderSocketExecutor only");
        return nullptr;
    }

    /**
     * Default place_ioc_async - REST async wrapper.
     * Override in adapters with WebSocket order support.
     */
    async_order_t* place_ioc_async_impl(const char* symbol, const char* side,
                                         double size, double price,
                                         on_async_order_cb cb, void* user) {
        (void)symbol;
        (void)side;
        (void)size;
        (void)price;
        (void)cb;
        (void)user;
        log_event(Traits::name, "async_disabled", "OrderSocketExecutor only");
        return nullptr;
    }

    /**
     * Poll async order status.
     * Returns the current status value from the order handle.
     */
    int poll_async_order_impl(async_order_t* order) {
        return async_order_status_load(order);
    }

    /**
     * Free async order handle.
     * Returns to object pool or deletes if heap-allocated.
     */
    void free_async_order_impl(async_order_t* order) {
        order_pool_.release(order);  // Handles both pooled and heap-allocated
    }
