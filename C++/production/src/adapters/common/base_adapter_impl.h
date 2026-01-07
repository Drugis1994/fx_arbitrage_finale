#pragma once
// BaseAdapter Implementation Helpers
// C interface trampolines and factory template

#include "base_adapter.h"
#include "venue/venue_stream.h"

namespace adapter {

constexpr bool kOrderSocketExecutorOnly =
#if defined(ORDER_SOCKET_EXECUTOR_ONLY)
    true;
#else
    false;
#endif

// =============================================================================
// C Interface Trampolines Macro
// =============================================================================
// Generates all static functions that implement venue_stream_t function pointers
// Usage: DEFINE_ADAPTER_TRAMPOLINES(BinanceAdapter, binance)

#define DEFINE_ADAPTER_TRAMPOLINES(AdapterClass, prefix) \
    /* Callback attachment */ \
    static void prefix##_attach_on_quote(venue_stream_t *self, on_quote_cb cb, void *user) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->get_state().cb_quote = cb; \
        a->get_state().cb_quote_user = user; \
    } \
    static void prefix##_attach_on_trade(venue_stream_t *self, on_trade_cb cb, void *user) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->get_state().cb_trade = cb; \
        a->get_state().cb_trade_user = user; \
    } \
    static void prefix##_attach_on_depth(venue_stream_t *self, on_depth_cb cb, void *user) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->get_state().cb_depth = cb; \
        a->get_state().cb_depth_user = user; \
    } \
    static void prefix##_attach_on_balance(venue_stream_t *self, on_balance_cb cb, void *user) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->get_state().cb_balance = cb; \
        a->get_state().cb_balance_user = user; \
    } \
    static void prefix##_attach_on_order(venue_stream_t *self, on_order_cb cb, void *user) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->get_state().cb_order = cb; \
        a->get_state().cb_order_user = user; \
    } \
    static void prefix##_attach_on_fill(venue_stream_t *self, on_fill_cb cb, void *user) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->get_state().cb_fill = cb; \
        a->get_state().cb_fill_user = user; \
    } \
    static void prefix##_attach_on_error(venue_stream_t *self, on_error_cb cb, void *user) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->get_state().cb_error = cb; \
        a->get_state().cb_error_user = user; \
    } \
    static void prefix##_attach_on_status(venue_stream_t *self, on_status_cb cb, void *user) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->get_state().cb_status = cb; \
        a->get_state().cb_status_user = user; \
    } \
    static void prefix##_attach_on_message(venue_stream_t *self, on_message_cb cb, void *user) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->get_state().cb_message = cb; \
        a->get_state().cb_message_user = user; \
    } \
    /* Runtime context for zero-string hot path */ \
    static void prefix##_set_runtime_ctx(venue_stream_t *self, void *ctx) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->get_state().runtime_ctx_ptr = static_cast<runtime_ctx*>(ctx); \
    } \
    /* Preload metadata (blocking HTTP ops - call BEFORE io_context starts) */ \
    static int prefix##_preload_metadata(venue_stream_t *self, const char **symbols, size_t n) { \
        return static_cast<AdapterClass*>(self->state)->preload_metadata(symbols, n); \
    } \
    /* Connection lifecycle */ \
    static int prefix##_connect(venue_stream_t *self, const char **symbols, size_t n, int ch) { \
        return static_cast<AdapterClass*>(self->state)->connect_impl(symbols, n, ch); \
    } \
    static int prefix##_subscribe(venue_stream_t *self, const char **symbols, size_t n, int ch) { \
        return static_cast<AdapterClass*>(self->state)->subscribe_impl(symbols, n, ch); \
    } \
    static int prefix##_unsubscribe(venue_stream_t *self, const char **symbols, size_t n, int ch) { \
        return static_cast<AdapterClass*>(self->state)->unsubscribe_impl(symbols, n, ch); \
    } \
    static int prefix##_subscribe_all(venue_stream_t *self, const char *filter, int ch) { \
        return static_cast<AdapterClass*>(self->state)->subscribe_all_impl(filter, ch); \
    } \
    static void prefix##_disconnect(venue_stream_t *self) { \
        static_cast<AdapterClass*>(self->state)->disconnect_impl(); \
    } \
    /* Status */ \
    static int prefix##_is_connected(venue_stream_t *self) { \
        return static_cast<AdapterClass*>(self->state)->is_connected(); \
    } \
    static venue_conn_status_t prefix##_get_status(venue_stream_t *self) { \
        return static_cast<AdapterClass*>(self->state)->get_status(); \
    } \
    static uint64_t prefix##_last_activity_cycles(venue_stream_t *self) { \
        return static_cast<AdapterClass*>(self->state)->last_activity_cycles(); \
    } \
    static double prefix##_messages_per_sec(venue_stream_t *self) { \
        return static_cast<AdapterClass*>(self->state)->messages_per_sec(); \
    } \
    /* Fees */ \
    static double prefix##_get_taker_fee_bps(venue_stream_t *self) { \
        return static_cast<AdapterClass*>(self->state)->get_taker_fee_bps(); \
    } \
    static double prefix##_get_maker_fee_bps(venue_stream_t *self) { \
        return static_cast<AdapterClass*>(self->state)->get_maker_fee_bps(); \
    } \
    /* Time sync */ \
    static int64_t prefix##_get_server_time_ms(venue_stream_t *self) { \
        return static_cast<AdapterClass*>(self->state)->get_server_time_ms_impl(); \
    } \
    static int64_t prefix##_get_clock_drift_ms(venue_stream_t *self) { \
        return static_cast<AdapterClass*>(self->state)->get_clock_drift_ms(); \
    } \
    static int prefix##_sync_clock(venue_stream_t *self) { \
        return static_cast<AdapterClass*>(self->state)->sync_clock_impl(); \
    } \
    /* REST trading */ \
    static int prefix##_get_balances(venue_stream_t *self, venue_balance_t *out, size_t max, size_t *n) { \
        return static_cast<AdapterClass*>(self->state)->get_balances_impl(out, max, n); \
    } \
    static int prefix##_get_balance(venue_stream_t *self, const char *ccy, double *free, double *locked) { \
        return static_cast<AdapterClass*>(self->state)->get_balance_impl(ccy, free, locked); \
    } \
    static int prefix##_place_market(venue_stream_t *self, const char *sym, const char *side, \
                                      double size, venue_fill_t *out) { \
        return static_cast<AdapterClass*>(self->state)->place_market_impl(sym, side, size, out); \
    } \
    static int prefix##_place_limit(venue_stream_t *self, const char *sym, const char *side, \
                                     double size, double price, venue_order_t *out) { \
        return static_cast<AdapterClass*>(self->state)->place_limit_impl(sym, side, size, price, out); \
    } \
    static int prefix##_place_ioc(venue_stream_t *self, const char *sym, const char *side, \
                                   double size, double price, venue_fill_t *out) { \
        return static_cast<AdapterClass*>(self->state)->place_ioc_impl(sym, side, size, price, out); \
    } \
    static int prefix##_place_fok(venue_stream_t *self, const char *sym, const char *side, \
                                   double size, double price, venue_fill_t *out) { \
        return static_cast<AdapterClass*>(self->state)->place_fok_impl(sym, side, size, price, out); \
    } \
    /* Async order operations */ \
    static async_order_t* prefix##_place_market_async(venue_stream_t *self, const char *sym, \
                                                       const char *side, double size, \
                                                       on_async_order_cb cb, void *user) { \
        return static_cast<AdapterClass*>(self->state)->place_market_async_impl(sym, side, size, cb, user); \
    } \
    static async_order_t* prefix##_place_ioc_async(venue_stream_t *self, const char *sym, \
                                                    const char *side, double size, double price, \
                                                    on_async_order_cb cb, void *user) { \
        return static_cast<AdapterClass*>(self->state)->place_ioc_async_impl(sym, side, size, price, cb, user); \
    } \
    static int prefix##_poll_async_order(venue_stream_t *self, async_order_t *order) { \
        return static_cast<AdapterClass*>(self->state)->poll_async_order_impl(order); \
    } \
    static void prefix##_free_async_order(venue_stream_t *self, async_order_t *order) { \
        static_cast<AdapterClass*>(self->state)->free_async_order_impl(order); \
    } \
    static int prefix##_cancel_order(venue_stream_t *self, const char *order_id) { \
        return static_cast<AdapterClass*>(self->state)->cancel_order_impl(order_id); \
    } \
    static int prefix##_get_open_orders(venue_stream_t *self, venue_order_t *out, size_t max, size_t *n) { \
        return static_cast<AdapterClass*>(self->state)->get_open_orders_impl(out, max, n); \
    } \
    /* Depth */ \
    static void prefix##_submit_depth_image(venue_stream_t *self, const char *sym, \
                                             const venue_depth_level_t *bids, size_t nb, \
                                             const venue_depth_level_t *asks, size_t na) { \
        static_cast<AdapterClass*>(self->state)->submit_depth_image(sym, bids, nb, asks, na); \
    } \
    static int prefix##_get_depth_snapshot(venue_stream_t *self, const char *sym, \
                                            venue_depth_level_t *bids, size_t *nb, \
                                            venue_depth_level_t *asks, size_t *na, size_t max) { \
        return static_cast<AdapterClass*>(self->state)->get_depth_snapshot(sym, bids, nb, asks, na, max); \
    } \
    /* T3 Fast Path: Get adapter state for pre-computed FlatOrderbook access */ \
    static void* prefix##_get_adapter_state(venue_stream_t *self) { \
        return &static_cast<AdapterClass*>(self->state)->get_state(); \
    } \
    /* Destroy */ \
    static void prefix##_destroy(venue_stream_t *self) { \
        auto *a = static_cast<AdapterClass*>(self->state); \
        a->disconnect_impl(); \
        delete a; \
        delete self; \
    }

// =============================================================================
// Wire Interface Macro
// =============================================================================
// Assigns all function pointers to the venue_stream_t struct
// Usage: WIRE_ADAPTER_INTERFACE(stream, AdapterClass, binance)

#define WIRE_ADAPTER_INTERFACE(stream, AdapterClass, prefix) \
    do { \
        stream->attach_on_quote = prefix##_attach_on_quote; \
        stream->attach_on_trade = prefix##_attach_on_trade; \
        stream->attach_on_depth = prefix##_attach_on_depth; \
        stream->attach_on_balance = prefix##_attach_on_balance; \
        stream->attach_on_order = prefix##_attach_on_order; \
        stream->attach_on_fill = prefix##_attach_on_fill; \
        stream->attach_on_error = prefix##_attach_on_error; \
        stream->attach_on_status = prefix##_attach_on_status; \
        stream->attach_on_message = prefix##_attach_on_message; \
        stream->set_runtime_ctx = prefix##_set_runtime_ctx; \
        stream->preload_metadata = prefix##_preload_metadata; \
        stream->connect = prefix##_connect; \
        stream->subscribe = prefix##_subscribe; \
        stream->unsubscribe = prefix##_unsubscribe; \
        stream->subscribe_all = prefix##_subscribe_all; \
        stream->disconnect = prefix##_disconnect; \
        stream->is_connected = prefix##_is_connected; \
        stream->get_status = prefix##_get_status; \
        stream->last_activity_cycles = prefix##_last_activity_cycles; \
        stream->messages_per_sec = prefix##_messages_per_sec; \
        stream->get_taker_fee_bps = prefix##_get_taker_fee_bps; \
        stream->get_maker_fee_bps = prefix##_get_maker_fee_bps; \
        stream->get_server_time_ms = prefix##_get_server_time_ms; \
        stream->get_clock_drift_ms = prefix##_get_clock_drift_ms; \
        stream->sync_clock = prefix##_sync_clock; \
        stream->get_balances = prefix##_get_balances; \
        stream->get_balance = prefix##_get_balance; \
        if constexpr (kOrderSocketExecutorOnly) { \
            stream->place_market = nullptr; \
            stream->place_limit = nullptr; \
            stream->place_ioc = nullptr; \
            stream->place_fok = nullptr; \
            stream->place_market_async = nullptr; \
            stream->place_ioc_async = nullptr; \
            stream->poll_async_order = nullptr; \
            stream->free_async_order = nullptr; \
        } else { \
            stream->place_market = prefix##_place_market; \
            stream->place_limit = prefix##_place_limit; \
            stream->place_ioc = prefix##_place_ioc; \
            stream->place_fok = prefix##_place_fok; \
            stream->place_market_async = prefix##_place_market_async; \
            stream->place_ioc_async = prefix##_place_ioc_async; \
            stream->poll_async_order = prefix##_poll_async_order; \
            stream->free_async_order = prefix##_free_async_order; \
        } \
        stream->cancel_order = prefix##_cancel_order; \
        stream->get_open_orders = prefix##_get_open_orders; \
        stream->submit_depth_image = prefix##_submit_depth_image; \
        stream->get_depth_snapshot = prefix##_get_depth_snapshot; \
        stream->get_adapter_state = prefix##_get_adapter_state; \
        stream->destroy = prefix##_destroy; \
    } while(0)

// =============================================================================
// Factory Template
// =============================================================================
// Creates venue_stream_t with adapter instance
// Usage: venue_stream_t* create_adapter_stream<BinanceAdapter>(cfg, "binance");

template<typename AdapterClass>
venue_stream_t* create_adapter_stream(const venue_config_t *cfg, const char *name) {
    auto *stream = new venue_stream_t{};
    auto *adapter = new AdapterClass();

    // Initialize state from config
    init_adapter_state(adapter, cfg);

    // Initialize any adapter-specific state
    adapter->init_extra_state(cfg);

    // Wire up interface
    stream->name = name;
    stream->venue_id = cfg->venue_id;
    stream->state = adapter;

    return stream;
}

} // namespace adapter
