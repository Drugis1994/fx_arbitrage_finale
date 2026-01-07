// kraken_async_orders.cpp - Kraken async/WebSocket order execution
// Split from kraken_adapter.cpp for modularity

#include "kraken_adapter.h"
#include "./kraken_ws_output.h"
#include "parsing/fast_parser.h"
#include "http/rest_helpers.h"
#include "config/params.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "utils/ticks.h"

namespace adapter {

namespace {
[[gnu::always_inline]] inline uint64_t kraken_stale_timeout_cycles() {
    static const uint64_t kStaleTimeoutCycles =
        ticks_ms_to_cycles(params::venues::kraken::STALE_TIMEOUT_MS);
    return kStaleTimeoutCycles;
}
}  // namespace

// =============================================================================
// WebSocket Order API Initialization
// =============================================================================

void KrakenAdapter::init_ws_order_api() {
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        log_event("kraken", "ws_out_skip", "no API credentials");
        return;
    }

    try {
        ws_out_ = std::make_unique<KrakenWsOut>(
            state_.api_key,
            state_.api_secret,
            state_.rest_url,
            state_.venue_id
        );
        ws_out_->start();
        ws_out_enabled_.store(true, std::memory_order_relaxed);
        log_event("kraken", "ws_out_enabled", "low-latency order execution ready");
    } catch (const std::exception& e) {
        log_event("kraken", "ws_out_failed", "%s", e.what());
    }
}

void KrakenAdapter::on_disconnect() {
    if (ws_out_) {
        ws_out_->stop();
        ws_out_.reset();
    }
    ws_out_enabled_.store(false, std::memory_order_relaxed);
}

// =============================================================================
// WebSocket Fill Parsing
// =============================================================================

bool KrakenAdapter::parse_ws_fill(const std::string& response, const std::string& kr_sym,
                                   const char* side, venue_fill_t* out) {
    auto& parser = fast_json::get_dom_parser();
    simdjson::padded_string padded(response);
    simdjson::dom::element doc;
    if (parser.parse(padded).get(doc)) {
        return false;
    }

    simdjson::dom::element success_elem;
    if (doc["success"].get(success_elem)) {
        return false;
    }
    if (!fast_json::get_bool(success_elem, false)) {
        return false;
    }

    simdjson::dom::element result;
    if (doc["result"].get(result)) {
        return false;
    }

    out->venue_id = state_.venue_id;
    simdjson::dom::element order_id;
    if (!result["order_id"].get(order_id)) {
        std::string_view sv;
        if (!order_id.get_string().get(sv)) {
            rest_helpers::safe_strcpy(out->order_id, sv);
        }
    }
    rest_helpers::safe_strcpy(out->symbol, kr_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->ts_local_cycles = tsc_cycles();

    // Note: Kraken WS API add_order response doesn't include fill details
    // We assume IOC orders fill immediately at the limit price
    // For accurate fill info, would need to subscribe to executions channel
    return true;
}

// =============================================================================
// Async Order Context
// =============================================================================

struct KrakenAsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    std::string kr_sym;
    std::string side;
    double price;
    double qty;
};

// =============================================================================
// Async Market Order
// =============================================================================

async_order_t* KrakenAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                        double size, on_async_order_cb cb, void* user) {
    // Pre-flight checks
    if (!ws_out_enabled_.load() || !ws_out_ || !ws_out_->is_connected()) {
        log_event("kraken", "async_market", "WS API not available, use sync path");
        return nullptr;
    }

    if (feed_stale_cycles(kraken_stale_timeout_cycles())) {
        emit_error("async order rejected: stale feed");
        return nullptr;
    }

    std::string kr_sym = symbol_to_venue(symbol);

    // Get current price from book (needed for IOC order)
    double ref_price = 0.0;
    const auto* entry = state_.sym_cache.lookup(kr_sym);
    if (entry) {
        hft::HftOrderBook* book_ptr = state_.get_book_fast(entry->instrument_id);
        if (book_ptr && book_ptr->is_ready()) {
            const auto& book = book_ptr->front();
            if (strcmp(side, "buy") == 0 && !book.asks_empty()) {
                ref_price = book.best_ask();
            } else if (strcmp(side, "sell") == 0 && !book.bids_empty()) {
                ref_price = book.best_bid();
            }
        }
    }

    if (ref_price <= 0.0) {
        emit_error("async order rejected: no price available");
        return nullptr;
    }

    // Create async order handle (from pool or heap)
    static std::atomic<uint64_t> s_order_id{1};
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_cycles = tsc_cycles();
    order->user_data = user;

    // Create context for callback
    auto* ctx = new KrakenAsyncOrderContext{order, cb, user, kr_sym, side, ref_price, size};

    // Submit to WS API (non-blocking)
    // Kraken uses "buy"/"sell" directly (not uppercase)
    ws_out_->place_market_order(kr_sym, side, size, ref_price,
        [this, ctx](bool success, const std::string& response) {
            // This callback runs on IO thread
            const int64_t ts_local = ticks_now_cycles();
            ctx->order->complete_time_cycles = ts_local;

            char client_id[params::buffers::PAIR_STR_SIZE];
            snprintf(client_id, sizeof(client_id), "%llu", (unsigned long long)ctx->order->id);

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_local_cycles = ts_local;
            ev.client_order_id = client_id;
            ev.symbol = ctx->kr_sym;
            ev.side = (ctx->side.size() > 0 && (ctx->side[0] == 'b' || ctx->side[0] == 'B')) ? 1 :
                      (ctx->side.size() > 0 && (ctx->side[0] == 's' || ctx->side[0] == 'S')) ? -1 : 0;
            ev.symbol = ctx->kr_sym;
            ev.side = (ctx->side.size() > 0 && (ctx->side[0] == 'b' || ctx->side[0] == 'B')) ? 1 :
                      (ctx->side.size() > 0 && (ctx->side[0] == 's' || ctx->side[0] == 'S')) ? -1 : 0;

            bool have_fill = false;
            if (success && parse_ws_fill(response, ctx->kr_sym, ctx->side.c_str(), &ctx->order->fill)) {
                if (ctx->order->fill.order_id[0]) {
                    ev.venue_order_id = ctx->order->fill.order_id;
                }
                have_fill = (ctx->order->fill.size > 0.0 && ctx->order->fill.price > 0.0);
                if (have_fill) {
                    async_order_status_update(ctx->order, ASYNC_ORDER_FILLED);
                    ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                    ev.type = OrderEventType::FILLED;
                    ev.filled_qty = ctx->order->fill.size;
                    ev.avg_price = ctx->order->fill.price;
                    ev.last_fill_qty = ctx->order->fill.size;
                    ev.last_fill_price = ctx->order->fill.price;
                    ev.cumulative_quote = ctx->order->fill.size * ctx->order->fill.price;
                    log_event("kraken", "async_fill", "id=%s price=%.8f size=%.8f",
                              ctx->order->fill.order_id, ctx->order->fill.price, ctx->order->fill.size);
                } else {
                    ev.type = OrderEventType::ACKED;
                }
            } else {
                ctx->order->error_msg = "WS API order failed or no fill";
                async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                ev.type = OrderEventType::REJECTED;
                ev.error_code = -1;
                log_event("kraken", "async_reject", "response=%s", response.c_str());
            }

            queue_order_event(ev);

            if (ctx->callback && async_order_status_load(ctx->order) != ASYNC_ORDER_PENDING) {
                ctx->callback(ctx->order, ctx->user);
            }

            delete ctx;
        });

    log_event("kraken", "async_submit", "id=%llu sym=%s side=%s qty=%.8f price=%.8f",
              (unsigned long long)order->id, kr_sym.c_str(), side, size, ref_price);

    return order;
}

// =============================================================================
// Async IOC Order
// =============================================================================

async_order_t* KrakenAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                     double size, double price,
                                                     on_async_order_cb cb, void* user) {
    // Pre-flight checks
    if (!ws_out_enabled_.load() || !ws_out_ || !ws_out_->is_connected()) {
        log_event("kraken", "ioc_async", "WS API not available, use sync path");
        return nullptr;
    }

    if (feed_stale_cycles(kraken_stale_timeout_cycles())) {
        emit_error("async ioc rejected: stale feed");
        return nullptr;
    }

    std::string kr_sym = symbol_to_venue(symbol);

    // Create async order handle (from pool or heap)
    static std::atomic<uint64_t> s_order_id{1};
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_cycles = tsc_cycles();
    order->user_data = user;

    // Create context for callback
    auto* ctx = new KrakenAsyncOrderContext{order, cb, user, kr_sym, side, price, size};

    // Submit to WS API (non-blocking)
    ws_out_->place_ioc_order(kr_sym, side, size, price,
        [this, ctx](bool success, const std::string& response) {
            const int64_t ts_local = ticks_now_cycles();
            ctx->order->complete_time_cycles = ts_local;

            char client_id[params::buffers::PAIR_STR_SIZE];
            snprintf(client_id, sizeof(client_id), "%llu", (unsigned long long)ctx->order->id);

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_local_cycles = ts_local;
            ev.client_order_id = client_id;

            bool have_fill = false;
            if (success && parse_ws_fill(response, ctx->kr_sym, ctx->side.c_str(), &ctx->order->fill)) {
                if (ctx->order->fill.order_id[0]) {
                    ev.venue_order_id = ctx->order->fill.order_id;
                }
                have_fill = (ctx->order->fill.size > 0.0 && ctx->order->fill.price > 0.0);
                if (have_fill) {
                    async_order_status_update(ctx->order, ASYNC_ORDER_FILLED);
                    ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                    ev.type = OrderEventType::FILLED;
                    ev.filled_qty = ctx->order->fill.size;
                    ev.avg_price = ctx->order->fill.price;
                    ev.last_fill_qty = ctx->order->fill.size;
                    ev.last_fill_price = ctx->order->fill.price;
                    ev.cumulative_quote = ctx->order->fill.size * ctx->order->fill.price;
                    log_event("kraken", "async_ioc_fill", "id=%s price=%.8f size=%.8f",
                              ctx->order->fill.order_id, ctx->order->fill.price, ctx->order->fill.size);
                } else {
                    ev.type = OrderEventType::ACKED;
                }
            } else {
                ctx->order->error_msg = "WS API IOC failed or no fill";
                async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                ev.type = OrderEventType::REJECTED;
                ev.error_code = -1;
                log_event("kraken", "async_ioc_reject", "response=%s", response.c_str());
            }

            queue_order_event(ev);

            if (ctx->callback && async_order_status_load(ctx->order) != ASYNC_ORDER_PENDING) {
                ctx->callback(ctx->order, ctx->user);
            }

            delete ctx;
        });

    log_event("kraken", "async_ioc_submit", "id=%llu sym=%s side=%s qty=%.8f price=%.8f",
              (unsigned long long)order->id, kr_sym.c_str(), side, size, price);

    return order;
}

} // namespace adapter
