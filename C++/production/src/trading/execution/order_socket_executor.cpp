#include "execution/order_socket_executor.h"

#include <algorithm>

namespace execution {

OrderSocketExecutor::OrderSocketExecutor(const OrderSocketExecutorConfig& cfg)
    : cfg_(cfg) {}

OrderSocketExecutor::~OrderSocketExecutor() {
    stop();
}

bool OrderSocketExecutor::start() {
    bool expected = false;
    if (!running_.compare_exchange_strong(expected, true, std::memory_order_acq_rel)) {
        return false;
    }
    if (!cfg_.order_kind || !cfg_.id_gen || !cfg_.status_map) {
        running_.store(false, std::memory_order_release);
        return false;
    }
    stop_requested_.store(false, std::memory_order_release);
    thread_ = std::thread([this]() { run_loop(); });
    return true;
}

void OrderSocketExecutor::stop() {
    if (!running_.load(std::memory_order_acquire)) return;
    stop_requested_.store(true, std::memory_order_release);
    if (loop_) {
        us_wakeup_loop(loop_);
    }
    if (thread_.joinable()) {
        thread_.join();
    }
}

OrderID OrderSocketExecutor::submit(const OrderRequest& req) {
    if (!running_.load(std::memory_order_acquire)) return cfg_.invalid_id;
    if (!cfg_.order_kind || !cfg_.id_gen) return cfg_.invalid_id;

    PendingRequest pending{};
    pending.req = req;
    pending.kind = cfg_.order_kind(req, cfg_.order_kind_ctx);
    pending.id = cfg_.id_gen(cfg_.id_gen_ctx);

    if (!inbound_.push(pending)) {
        return cfg_.invalid_id;
    }

    if (loop_) {
        us_wakeup_loop(loop_);
    }
    return pending.id;
}

bool OrderSocketExecutor::try_pop_result(OrderResult& out) {
    return results_.pop(out);
}

void OrderSocketExecutor::run_loop() {
    init_loop();
    init_venues();

    if (loop_) {
        us_loop_run(loop_);
    }

    shutdown_venues();
    if (timer_) {
        us_timer_close(timer_);
        timer_ = nullptr;
    }
    if (loop_) {
        us_loop_free(loop_);
        loop_ = nullptr;
    }
    running_.store(false, std::memory_order_release);
}

void OrderSocketExecutor::init_loop() {
    loop_ = us_create_loop(nullptr, &OrderSocketExecutor::on_wakeup, nullptr, nullptr,
                           sizeof(OrderSocketExecutor*));
    if (!loop_) return;
    auto* ext = static_cast<OrderSocketExecutor**>(us_loop_ext(loop_));
    *ext = this;

    timer_ = us_create_timer(loop_, 0, sizeof(OrderSocketExecutor*));
    if (timer_) {
        auto* t_ext = static_cast<OrderSocketExecutor**>(us_timer_ext(timer_));
        *t_ext = this;
        us_timer_set(timer_, &OrderSocketExecutor::on_timer, cfg_.timer_tick_ms, cfg_.timer_tick_ms);
    }
}

void OrderSocketExecutor::init_venues() {
    for (size_t i = 0; i < cfg_.venues.size(); ++i) {
        VenueState& v = venues_[i];
        v.owner = this;
        v.cfg = cfg_.venues[i];
        v.ops = cfg_.ops[i];
        v.ssl = v.cfg.use_ssl ? 1 : 0;

        us_socket_context_options_t options{};
        v.ctx = us_create_socket_context(v.ssl, loop_, 0, options);
        if (!v.ctx) {
            continue;
        }

        if (v.ssl) {
            us_socket_context_on_open(1, v.ctx, &OrderSocketExecutor::on_open<1>);
            us_socket_context_on_data(1, v.ctx, &OrderSocketExecutor::on_data<1>);
            us_socket_context_on_writable(1, v.ctx, &OrderSocketExecutor::on_writable<1>);
            us_socket_context_on_close(1, v.ctx, &OrderSocketExecutor::on_close<1>);
            us_socket_context_on_end(1, v.ctx, &OrderSocketExecutor::on_end<1>);
            us_socket_context_on_connect_error(1, v.ctx, &OrderSocketExecutor::on_connect_error<1>);
        } else {
            us_socket_context_on_open(0, v.ctx, &OrderSocketExecutor::on_open<0>);
            us_socket_context_on_data(0, v.ctx, &OrderSocketExecutor::on_data<0>);
            us_socket_context_on_writable(0, v.ctx, &OrderSocketExecutor::on_writable<0>);
            us_socket_context_on_close(0, v.ctx, &OrderSocketExecutor::on_close<0>);
            us_socket_context_on_end(0, v.ctx, &OrderSocketExecutor::on_end<0>);
            us_socket_context_on_connect_error(0, v.ctx, &OrderSocketExecutor::on_connect_error<0>);
        }

        if (!v.cfg.host || v.cfg.port <= 0) {
            continue;
        }

        v.socket = us_socket_context_connect(
            v.ssl, v.ctx, v.cfg.host, v.cfg.port, nullptr, 0, sizeof(VenueState*));
        if (v.socket) {
            auto** s_ext = static_cast<VenueState**>(us_socket_ext(v.ssl, v.socket));
            *s_ext = &v;
        }
    }
}

void OrderSocketExecutor::shutdown_venues() {
    for (VenueState& v : venues_) {
        handle_disconnect(v);
        if (v.socket) {
            us_socket_close(v.ssl, v.socket, 0, nullptr);
            v.socket = nullptr;
        }
        if (v.ctx) {
            us_socket_context_free(v.ssl, v.ctx);
            v.ctx = nullptr;
        }
        v.connected = false;
        v.authenticated = false;
        v.pending.clear();
        v.inflight = {};
    }
}

void OrderSocketExecutor::handle_wakeup() {
    if (stop_requested_.load(std::memory_order_acquire)) {
        PendingRequest pending{};
        while (inbound_.pop(pending)) {
            enqueue_result(pending.id, cfg_.status_map(InternalEvent::Disconnect, cfg_.status_map_ctx),
                           0.0, 0.0);
        }
        shutdown_venues();
        if (timer_) {
            us_timer_close(timer_);
            timer_ = nullptr;
        }
        return;
    }

    PendingRequest pending{};
    while (inbound_.pop(pending)) {
        size_t idx = venue_index_or_invalid(pending.req.venue);
        if (idx >= venues_.size()) {
            enqueue_result(pending.id, cfg_.status_map(InternalEvent::Reject, cfg_.status_map_ctx),
                           0.0, 0.0);
            continue;
        }
        VenueState& v = venues_[idx];
        if (!v.connected || !v.authenticated) {
            enqueue_result(pending.id, cfg_.status_map(InternalEvent::Disconnect, cfg_.status_map_ctx),
                           0.0, 0.0);
            continue;
        }
        if (!v.pending.push(pending)) {
            enqueue_result(pending.id, cfg_.status_map(InternalEvent::Reject, cfg_.status_map_ctx),
                           0.0, 0.0);
            continue;
        }
    }

    for (VenueState& v : venues_) {
        try_send_next(v);
    }
}

void OrderSocketExecutor::handle_timer() {
    const auto now = std::chrono::steady_clock::now();

    for (VenueState& v : venues_) {
        if (!v.inflight.active) continue;

        if (!v.inflight.acked && now >= v.inflight.ack_deadline) {
            fail_closed(v, InternalEvent::Timeout, v.inflight.filled_qty);
            continue;
        }

        if (v.inflight.cancel_sent && now >= v.inflight.cancel_deadline) {
            fail_closed(v, InternalEvent::Timeout, v.inflight.filled_qty);
            continue;
        }

        if (v.inflight.acked && !v.inflight.cancel_sent && now >= v.inflight.fill_deadline) {
            if (v.inflight.kind == OrderKind::Limit) {
                send_cancel(v);
            } else {
                fail_closed(v, InternalEvent::Timeout, v.inflight.filled_qty);
            }
        }
    }
}

void OrderSocketExecutor::enqueue_result(OrderID id, ExecStatus status, double filled_qty, double fill_price) {
    OrderResult result{};
    result.id = id;
    result.status = status;
    result.filled = static_cast<FilledQty>(filled_qty);
    result.fill_price = fill_price;
    results_.push(result);
}

void OrderSocketExecutor::fail_closed(VenueState& v, InternalEvent ev, double filled_qty) {
    if (cfg_.status_map) {
        enqueue_result(v.inflight.id, cfg_.status_map(ev, cfg_.status_map_ctx),
                       filled_qty, v.inflight.fill_price);
    }
    v.inflight = {};
    try_send_next(v);
}

void OrderSocketExecutor::try_send_next(VenueState& v) {
    if (!v.connected || !v.authenticated) return;
    if (v.inflight.active) return;  // One inflight per venue by design.

    PendingRequest pending{};
    if (!v.pending.pop(pending)) return;

    if (!v.ops.build_order) {
        enqueue_result(pending.id, cfg_.status_map(InternalEvent::Reject, cfg_.status_map_ctx),
                       0.0, 0.0);
        return;
    }

    v.inflight.active = true;
    v.inflight.acked = false;
    v.inflight.cancel_sent = false;
    v.inflight.id = pending.id;
    v.inflight.req = pending.req;
    v.inflight.kind = pending.kind;
    v.inflight.filled_qty = 0.0;
    v.inflight.fill_price = 0.0;

    const auto now = std::chrono::steady_clock::now();
    v.inflight.ack_deadline = now + std::chrono::milliseconds(v.cfg.ack_timeout_ms);
    v.inflight.fill_deadline = now + std::chrono::milliseconds(v.cfg.fill_timeout_ms);

    v.tx_buf = v.ops.build_order(pending.req, pending.id, pending.kind, v.ops.ctx);
    v.tx_offset = 0;
    flush_tx(v);
}

void OrderSocketExecutor::send_cancel(VenueState& v) {
    if (!v.ops.build_cancel || !v.inflight.active || v.inflight.cancel_sent) {
        return;
    }
    v.tx_buf = v.ops.build_cancel(v.inflight.req, v.inflight.id, v.ops.ctx);
    v.tx_offset = 0;
    v.inflight.cancel_sent = true;
    v.inflight.cancel_deadline = std::chrono::steady_clock::now() +
                                 std::chrono::milliseconds(v.cfg.cancel_timeout_ms);
    flush_tx(v);
}

void OrderSocketExecutor::flush_tx(VenueState& v) {
    if (!v.socket || v.tx_buf.empty()) return;

    int remaining = static_cast<int>(v.tx_buf.size() - v.tx_offset);
    if (remaining <= 0) return;

    int written = us_socket_write(v.ssl, v.socket,
                                  v.tx_buf.data() + v.tx_offset,
                                  remaining, 0);
    if (written > 0) {
        v.tx_offset += static_cast<size_t>(written);
    }
    if (v.tx_offset >= v.tx_buf.size()) {
        v.tx_buf.clear();
        v.tx_offset = 0;
    }
}

void OrderSocketExecutor::handle_exec_event(VenueState& v, const ExecEvent& ev) {
    if (!v.inflight.active) return;

    switch (ev.type) {
        case InternalEvent::Ack:
            v.inflight.acked = true;
            enqueue_result(v.inflight.id, cfg_.status_map(InternalEvent::Ack, cfg_.status_map_ctx),
                           v.inflight.filled_qty, v.inflight.fill_price);
            break;

        case InternalEvent::PartialFill:
            v.inflight.filled_qty = ev.filled_qty;
            v.inflight.fill_price = ev.fill_price;
            enqueue_result(v.inflight.id, cfg_.status_map(InternalEvent::PartialFill, cfg_.status_map_ctx),
                           v.inflight.filled_qty, v.inflight.fill_price);
            if (v.inflight.kind == OrderKind::IOC) {
                v.inflight = {};
                try_send_next(v);
            } else {
                send_cancel(v);
            }
            break;

        case InternalEvent::FullFill:
            v.inflight.filled_qty = ev.filled_qty;
            v.inflight.fill_price = ev.fill_price;
            enqueue_result(v.inflight.id, cfg_.status_map(InternalEvent::FullFill, cfg_.status_map_ctx),
                           v.inflight.filled_qty, v.inflight.fill_price);
            v.inflight = {};
            try_send_next(v);
            break;

        case InternalEvent::Reject:
            enqueue_result(v.inflight.id, cfg_.status_map(InternalEvent::Reject, cfg_.status_map_ctx),
                           v.inflight.filled_qty, v.inflight.fill_price);
            v.inflight = {};
            try_send_next(v);
            break;

        case InternalEvent::CancelAck:
            enqueue_result(v.inflight.id, cfg_.status_map(InternalEvent::CancelAck, cfg_.status_map_ctx),
                           v.inflight.filled_qty, v.inflight.fill_price);
            v.inflight = {};
            try_send_next(v);
            break;

        case InternalEvent::CancelReject:
            fail_closed(v, InternalEvent::CancelReject, v.inflight.filled_qty);
            break;

        case InternalEvent::Timeout:
        case InternalEvent::Disconnect:
        case InternalEvent::Error:
        default:
            fail_closed(v, ev.type, v.inflight.filled_qty);
            break;
    }
}

void OrderSocketExecutor::handle_disconnect(VenueState& v) {
    v.connected = false;
    v.authenticated = false;

    if (v.inflight.active) {
        fail_closed(v, InternalEvent::Disconnect, v.inflight.filled_qty);
    }

    PendingRequest pending{};
    while (v.pending.pop(pending)) {
        enqueue_result(pending.id, cfg_.status_map(InternalEvent::Disconnect, cfg_.status_map_ctx),
                       0.0, 0.0);
    }
}

size_t OrderSocketExecutor::venue_index_or_invalid(Venue venue) const {
    if (cfg_.venue_index) {
        return cfg_.venue_index(venue, cfg_.venue_index_ctx);
    }
    return static_cast<size_t>(venue);
}

template <int SSL>
us_socket_t* OrderSocketExecutor::on_open(us_socket_t* s, int, char*, int) {
    auto** ext = static_cast<VenueState**>(us_socket_ext(SSL, s));
    if (!ext || !*ext) return s;
    VenueState& v = **ext;
    v.socket = s;
    v.connected = true;
    v.owner->on_socket_open(v);
    return s;
}

template <int SSL>
us_socket_t* OrderSocketExecutor::on_data(us_socket_t* s, char* data, int length) {
    auto** ext = static_cast<VenueState**>(us_socket_ext(SSL, s));
    if (!ext || !*ext) return s;
    (*ext)->owner->on_socket_data(**ext, std::string_view(data, static_cast<size_t>(length)));
    return s;
}

template <int SSL>
us_socket_t* OrderSocketExecutor::on_writable(us_socket_t* s) {
    auto** ext = static_cast<VenueState**>(us_socket_ext(SSL, s));
    if (!ext || !*ext) return s;
    (*ext)->owner->on_socket_writable(**ext);
    return s;
}

template <int SSL>
us_socket_t* OrderSocketExecutor::on_close(us_socket_t* s, int, void*) {
    auto** ext = static_cast<VenueState**>(us_socket_ext(SSL, s));
    if (!ext || !*ext) return s;
    (*ext)->owner->on_socket_close(**ext);
    return s;
}

template <int SSL>
us_socket_t* OrderSocketExecutor::on_end(us_socket_t* s) {
    auto** ext = static_cast<VenueState**>(us_socket_ext(SSL, s));
    if (!ext || !*ext) return s;
    (*ext)->owner->on_socket_close(**ext);
    return s;
}

template <int SSL>
us_socket_t* OrderSocketExecutor::on_connect_error(us_socket_t* s, int) {
    auto** ext = static_cast<VenueState**>(us_socket_ext(SSL, s));
    if (!ext || !*ext) return s;
    (*ext)->owner->on_socket_error(**ext);
    return s;
}

void OrderSocketExecutor::on_socket_open(VenueState& v) {
    if (v.ops.build_auth) {
        v.tx_buf = v.ops.build_auth(v.ops.ctx);
        v.tx_offset = 0;
        v.authenticated = false;  // Venue auth handler should flip this when confirmed.
        flush_tx(v);
    } else {
        v.authenticated = true;
    }
    try_send_next(v);
}

void OrderSocketExecutor::on_socket_data(VenueState& v, std::string_view data) {
    if (!v.ops.parse_event) return;

    ExecEvent ev{};
    if (!v.ops.parse_event(data, &ev, v.ops.ctx)) {
        return;
    }
    handle_exec_event(v, ev);
}

void OrderSocketExecutor::on_socket_writable(VenueState& v) {
    flush_tx(v);
}

void OrderSocketExecutor::on_socket_close(VenueState& v) {
    handle_disconnect(v);
}

void OrderSocketExecutor::on_socket_error(VenueState& v) {
    handle_disconnect(v);
}

void OrderSocketExecutor::on_wakeup(us_loop_t* loop) {
    auto* self = *static_cast<OrderSocketExecutor**>(us_loop_ext(loop));
    if (self) self->handle_wakeup();
}

void OrderSocketExecutor::on_timer(us_timer_t* t) {
    auto* self = *static_cast<OrderSocketExecutor**>(us_timer_ext(t));
    if (self) self->handle_timer();
}

}  // namespace execution
