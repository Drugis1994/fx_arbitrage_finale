#include "execution/order_executor_usockets_adapter.h"
#include "execution/order_socket_executor.h"

#include <atomic>
#include <cstdlib>
#include <cstdio>
#include <cstring>
#include <functional>
#include <memory>
#include <thread>
#include <unordered_map>

#include "core/config/params.h"
#include "core/utils/math_utils.h"
#include "utils/ticks.h"

namespace {

using execution::InternalEvent;
using execution::OrderID;
using execution::OrderKind;
using execution::OrderRequest;
using execution::OrderResult;
using execution::Venue;

struct OrderContext {
    order_handle_t* handle{nullptr};
    OrderKind kind{OrderKind::Limit};
    bool partial_seen{false};
    double filled_qty{0.0};
    double fill_price{0.0};
};

std::unique_ptr<execution::OrderSocketExecutor> g_executor;
execution::OrderSocketExecutorConfig g_cfg{};
std::unordered_map<OrderID, OrderContext> g_orders;
std::atomic<bool> g_accepting{false};
std::atomic<OrderID> g_next_id{1};
std::atomic<uint64_t> g_engine_thread_tag{0};
thread_local const char* g_last_error = nullptr;

venue_stream_t g_dummy_venue{};

void free_dummy_async_order(venue_stream_t*, async_order_t* order) {
    delete order;
}

void set_error(const char* msg) {
    g_last_error = msg;
}

uint64_t thread_tag() {
    uint64_t tag = static_cast<uint64_t>(std::hash<std::thread::id>{}(std::this_thread::get_id()));
    return tag == 0 ? 1 : tag;
}

void require_engine_thread(const char* where) {
    const uint64_t tag = thread_tag();
    uint64_t expected = 0;
    if (g_engine_thread_tag.compare_exchange_strong(expected, tag, std::memory_order_acq_rel)) {
        return;
    }
    const uint64_t current = g_engine_thread_tag.load(std::memory_order_acquire);
    if (current != tag) {
        std::fprintf(stderr,
                     "OrderSocketExecutor adapter thread violation at %s (expected=%llu, got=%llu)\n",
                     where,
                     static_cast<unsigned long long>(current),
                     static_cast<unsigned long long>(tag));
        std::abort();
    }
}

OrderKind resolve_kind(const OrderRequest& req, void*) {
    return req.kind;
}

execution::ExecStatus status_map(InternalEvent ev, void*) {
    return ev;
}

OrderID next_id(void*) {
    return g_next_id.fetch_add(1, std::memory_order_relaxed);
}

size_t venue_index(Venue venue, void*) {
    for (size_t i = 0; i < g_cfg.venues.size(); ++i) {
        if (g_cfg.venues[i].venue == venue) {
            return i;
        }
    }
    return g_cfg.venues.size();
}

void safe_copy(char* dst, size_t cap, const char* src) {
    if (!dst || cap == 0) return;
    if (!src) {
        dst[0] = '\0';
        return;
    }
    std::snprintf(dst, cap, "%s", src);
}

void apply_fill(async_order_t* order, const order_request_t* req,
                double filled_qty, double fill_price, OrderID id) {
    if (!order || !req) return;
    order->fill.venue_id = order->venue_id;
    safe_copy(order->fill.symbol, sizeof(order->fill.symbol), req->symbol);
    safe_copy(order->fill.side, sizeof(order->fill.side), req->side);
    std::snprintf(order->fill.order_id, sizeof(order->fill.order_id), "U%llu",
                  static_cast<unsigned long long>(id));
    if (filled_qty > 0.0) order->fill.size = filled_qty;
    if (fill_price > 0.0) order->fill.price = fill_price;
    order->fill.ts_local_cycles = ticks_now_cycles();
}

void finalize_order(OrderContext& ctx, async_order_status_t status, const char* error_msg) {
    async_order_t* order = ctx.handle ? ctx.handle->venue_order : nullptr;
    if (order) {
        order->complete_time_cycles = ticks_now_cycles();
        apply_fill(order, &ctx.handle->request, ctx.filled_qty, ctx.fill_price, order->id);
        order->error_msg = error_msg;
        async_order_status_store(order, status);
    }
    if (ctx.handle) {
        ctx.handle->fill_status.store(status, std::memory_order_release);
        ctx.handle->fill_ready.store(true, std::memory_order_release);
    }
}

bool map_kind(order_type_t type, OrderKind* out) {
    if (!out) return false;
    switch (type) {
        case ORDER_TYPE_MARKET:
            *out = OrderKind::Market;
            return true;
        case ORDER_TYPE_IOC:
            *out = OrderKind::IOC;
            return true;
        case ORDER_TYPE_LIMIT:
            *out = OrderKind::Limit;
            return true;
        default:
            return false;
    }
}

order_handle_t* allocate_handle(const order_request_t* req, double valid_qty, OrderID id) {
    auto* handle = new order_handle_t{};
    handle->from_heap = true;
    handle->request = *req;
    handle->request.venue = &g_dummy_venue;
    handle->valid_qty = valid_qty;
    handle->submit_cycles = ticks_now_cycles();
    handle->fill_ready.store(false, std::memory_order_relaxed);
    handle->fill_status.store(ASYNC_ORDER_PENDING, std::memory_order_relaxed);

    auto* order = new async_order_t{};
    order->status.store(ASYNC_ORDER_PENDING, std::memory_order_relaxed);
    order->id = id;
    order->venue_id = req->venue ? req->venue->venue_id : -1;
    order->submit_time_cycles = handle->submit_cycles;
    order->complete_time_cycles = 0;
    order->error_msg = nullptr;
    order->user_data = nullptr;
    order->fill = {};
    apply_fill(order, req, 0.0, 0.0, id);

    handle->venue_order = order;
    return handle;
}

}  // namespace

bool order_socket_executor_adapter_init(const execution::OrderSocketExecutorConfig& cfg) {
    if (g_executor) {
        return false;
    }
    g_cfg = cfg;
    g_cfg.order_kind = &resolve_kind;
    g_cfg.status_map = &status_map;
    g_cfg.id_gen = &next_id;
    g_cfg.venue_index = &venue_index;
    g_cfg.order_kind_ctx = nullptr;
    g_cfg.status_map_ctx = nullptr;
    g_cfg.id_gen_ctx = nullptr;
    g_cfg.venue_index_ctx = nullptr;
    g_cfg.invalid_id = 0;

    g_dummy_venue = {};
    g_dummy_venue.free_async_order = &free_dummy_async_order;

    g_executor = std::make_unique<execution::OrderSocketExecutor>(g_cfg);
    return true;
}

bool order_socket_executor_adapter_start() {
    if (!g_executor) {
        return false;
    }
    if (!g_executor->start()) {
        return false;
    }
    g_accepting.store(true, std::memory_order_release);
    return true;
}

void drain_results() {
    if (!g_executor) return;

    OrderResult result{};
    while (g_executor->try_pop_result(result)) {
        auto it = g_orders.find(result.id);
        if (it == g_orders.end()) {
            continue;
        }
        OrderContext& ctx = it->second;
        ctx.filled_qty = result.filled;
        ctx.fill_price = result.fill_price;

        switch (result.status) {
            case InternalEvent::Ack:
                break;

            case InternalEvent::PartialFill:
                ctx.partial_seen = true;
                if (ctx.kind == OrderKind::IOC || ctx.kind == OrderKind::Market) {
                    finalize_order(ctx, ASYNC_ORDER_PARTIAL, "Partial fill");
                    g_orders.erase(it);
                }
                break;

            case InternalEvent::FullFill:
                finalize_order(ctx, ASYNC_ORDER_FILLED, nullptr);
                g_orders.erase(it);
                break;

            case InternalEvent::Reject:
                finalize_order(ctx, ASYNC_ORDER_REJECTED, "Order rejected");
                g_orders.erase(it);
                break;

            case InternalEvent::CancelAck:
                if (ctx.partial_seen && ctx.filled_qty > 0.0) {
                    finalize_order(ctx, ASYNC_ORDER_PARTIAL, "Partial fill (canceled)");
                } else {
                    finalize_order(ctx, ASYNC_ORDER_REJECTED, "Order canceled");
                }
                g_orders.erase(it);
                break;

            case InternalEvent::CancelReject:
                finalize_order(ctx, ASYNC_ORDER_ERROR, "Cancel rejected");
                g_orders.erase(it);
                break;

            case InternalEvent::Timeout:
                finalize_order(ctx, ASYNC_ORDER_TIMEOUT, "Order timeout");
                g_orders.erase(it);
                break;

            case InternalEvent::Disconnect:
            case InternalEvent::Error:
            default:
                finalize_order(ctx, ASYNC_ORDER_ERROR, "Order error");
                g_orders.erase(it);
                break;
        }
    }
}

void order_socket_executor_adapter_stop() {
    g_accepting.store(false, std::memory_order_release);
    if (g_executor) {
        g_executor->stop();
    }
    drain_results();

    for (auto& kv : g_orders) {
        finalize_order(kv.second, ASYNC_ORDER_ERROR, "Executor stopped");
    }
    g_orders.clear();
}

void order_socket_executor_adapter_poll() {
    require_engine_thread("poll");
    drain_results();
}

order_handle_t* order_execute_async_usockets(const order_request_t* req) {
    g_last_error = nullptr;
    require_engine_thread("submit");

    if (!req) {
        set_error("NULL request");
        return nullptr;
    }
    if (!g_accepting.load(std::memory_order_acquire) || !g_executor) {
        set_error("OrderSocketExecutor not running");
        return nullptr;
    }
    if (!req->venue) {
        set_error("NULL venue");
        return nullptr;
    }
    if (!req->symbol || !req->symbol[0]) {
        set_error("Empty symbol");
        return nullptr;
    }
    if (!req->side || !req->side[0]) {
        set_error("Empty side");
        return nullptr;
    }
    if (!(req->qty > 0.0)) {
        set_error("Invalid quantity");
        return nullptr;
    }

    OrderKind kind{};
    if (!map_kind(req->type, &kind)) {
        set_error("Order type not supported");
        return nullptr;
    }

    double valid_qty = req->qty;
    if (req->step_size > 0.0) {
        valid_qty = round_qty_down(req->qty, req->step_size);
        if (!(valid_qty > 0.0)) {
            set_error("Quantity rounds to zero");
            return nullptr;
        }
    }

    double check_price = (req->type == ORDER_TYPE_MARKET) ? req->plan_price : req->price;
    if (req->min_notional > 0.0 && check_price > 0.0) {
        double notional = valid_qty * check_price;
        if (notional < req->min_notional) {
            set_error("Below minimum notional");
            return nullptr;
        }
    }

    OrderRequest socket_req{};
    socket_req.venue = req->venue->venue_id;
    socket_req.symbol = req->symbol;
    socket_req.side = req->side;
    socket_req.price = req->price;
    socket_req.qty = valid_qty;
    socket_req.kind = kind;

    OrderID id = g_executor->submit(socket_req);
    if (id == g_cfg.invalid_id) {
        set_error("Executor queue full or not running");
        return nullptr;
    }

    order_handle_t* handle = allocate_handle(req, valid_qty, id);

    OrderContext ctx{};
    ctx.handle = handle;
    ctx.kind = kind;
    ctx.partial_seen = false;
    ctx.filled_qty = 0.0;
    ctx.fill_price = 0.0;
    g_orders.emplace(id, ctx);

    return handle;
}

order_result_t order_execute_usockets(const order_request_t* req) {
    order_result_t result{};

    order_handle_t* handle = order_execute_async_usockets(req);
    if (!handle) {
        result.rc = ORDER_ERR_VENUE_FAIL;
        result.error_msg = order_execute_usockets_last_error();
        return result;
    }

    while (!handle->fill_ready.load(std::memory_order_acquire)) {
        order_socket_executor_adapter_poll();
        if (!g_accepting.load(std::memory_order_acquire)) {
            result.rc = ORDER_ERR_VENUE_FAIL;
            result.error_msg = "Executor stopped";
            order_free_handle(handle);
            return result;
        }
        std::this_thread::yield();
    }

    result = order_await(handle, 0);
    order_free_handle(handle);
    return result;
}

const char* order_execute_usockets_last_error() {
    return g_last_error;
}
