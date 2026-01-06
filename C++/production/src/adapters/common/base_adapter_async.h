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
        if (!symbol || !side || !(size > 0.0)) {
            log_event(Traits::name, "place_market_async", "invalid args");
            return nullptr;
        }
        start_rest_async_worker();

        static std::atomic<uint64_t> s_order_id{1};
        // Use object pool (falls back to heap if exhausted)
        async_order_t* order = order_pool_.acquire();
        if (!order) order = new async_order_t{};
        order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
        order->venue_id = state_.venue_id;
        async_order_status_store(order, ASYNC_ORDER_PENDING);
        order->submit_time_ns = tsc_cycles();
        order->user_data = user;

        RestAsyncTask task;
        task.type = RestAsyncType::Market;
        task.symbol = symbol;
        task.side = side;
        task.size = size;
        task.order = order;
        task.callback = cb;
        task.user = user;

        {
            std::lock_guard<std::mutex> lock(rest_async_mtx_);
            rest_async_queue_.push_back(std::move(task));
        }
        rest_async_cv_.notify_one();
        return order;
    }

    /**
     * Default place_ioc_async - REST async wrapper.
     * Override in adapters with WebSocket order support.
     */
    async_order_t* place_ioc_async_impl(const char* symbol, const char* side,
                                         double size, double price,
                                         on_async_order_cb cb, void* user) {
        if (!symbol || !side || !(size > 0.0) || !(price > 0.0)) {
            log_event(Traits::name, "place_ioc_async", "invalid args");
            return nullptr;
        }
        start_rest_async_worker();

        static std::atomic<uint64_t> s_order_id{1};
        // Use object pool (falls back to heap if exhausted)
        async_order_t* order = order_pool_.acquire();
        if (!order) order = new async_order_t{};
        order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
        order->venue_id = state_.venue_id;
        async_order_status_store(order, ASYNC_ORDER_PENDING);
        order->submit_time_ns = tsc_cycles();
        order->user_data = user;

        RestAsyncTask task;
        task.type = RestAsyncType::Ioc;
        task.symbol = symbol;
        task.side = side;
        task.size = size;
        task.price = price;
        task.order = order;
        task.callback = cb;
        task.user = user;

        {
            std::lock_guard<std::mutex> lock(rest_async_mtx_);
            rest_async_queue_.push_back(std::move(task));
        }
        rest_async_cv_.notify_one();
        return order;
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
