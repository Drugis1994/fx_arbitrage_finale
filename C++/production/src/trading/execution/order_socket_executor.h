#pragma once
/**
 * order_socket_executor.h - Event-driven order executor (uSockets)
 *
 * - Dedicated OrderExecutor thread running a uSockets loop (epoll/kqueue).
 * - Engine -> executor via lock-free MPSC queue (wakeup on enqueue).
 * - Executor -> engine via lock-free SPSC queue.
 * - One inflight per venue (intentional for determinism/idempotency).
 * - Timeouts use monotonic steady_clock (no wall clock).
 *
 * NOTE: This module only handles order sending/execution events.
 */

#include <array>
#include <atomic>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <string>
#include <string_view>
#include <thread>
#include <type_traits>

#include "core/config/params.h"
#include "core/utils/mpsc_ring.h"
#include "core/utils/ringbuffer.h"

extern "C" {
#include "libusockets.h"
}

namespace execution {

// =============================================================================
// Internal order types (adapter maps from engine order_request_t)
// =============================================================================
using OrderID = uint64_t;
using Venue = int32_t;
using Price = double;
using Qty = double;
using FilledQty = double;

// =============================================================================
// Internal order kind (resolved by engine policy, not inferred here)
// =============================================================================
enum class OrderKind : uint8_t {
    Market = 0,
    IOC    = 1,
    Limit  = 2
};

// =============================================================================
// Internal execution events (mapped to ExecStatus via engine callback)
// =============================================================================
enum class InternalEvent : uint8_t {
    Ack,
    Reject,
    PartialFill,
    FullFill,
    CancelAck,
    CancelReject,
    Timeout,
    Disconnect,
    Error
};

using ExecStatus = InternalEvent;

struct ExecEvent {
    InternalEvent type{InternalEvent::Error};
    double filled_qty{0.0};
    double last_fill_qty{0.0};
    double fill_price{0.0};
};

struct OrderRequest {
    Venue venue{-1};
    const char* symbol{nullptr};
    const char* side{nullptr};
    Price price{0.0};
    Qty qty{0.0};
    OrderKind kind{OrderKind::Limit};
};

struct OrderResult {
    OrderID id{};
    ExecStatus status{ExecStatus::Error};
    FilledQty filled{0.0};
    double fill_price{0.0};
};

// =============================================================================
// Venue integration hooks (no JSON parsing in this layer)
// =============================================================================
struct VenueOps {
    using BuildAuthFn   = std::string (*)(void* ctx);
    using BuildOrderFn  = std::string (*)(const OrderRequest& req, OrderID id, OrderKind kind, void* ctx);
    using BuildCancelFn = std::string (*)(const OrderRequest& req, OrderID id, void* ctx);
    using ParseEventFn  = bool (*)(std::string_view msg, ExecEvent* out, void* ctx);

    void* ctx{nullptr};
    BuildAuthFn   build_auth{nullptr};
    BuildOrderFn  build_order{nullptr};
    BuildCancelFn build_cancel{nullptr};
    ParseEventFn  parse_event{nullptr};
};

// =============================================================================
// Configuration
// =============================================================================
struct VenueConfig {
    Venue venue{};
    const char* host{nullptr};  // Prefer pre-resolved IP for low latency
    int port{0};
    bool use_ssl{true};

    int ack_timeout_ms{50};
    int fill_timeout_ms{250};
    int cancel_timeout_ms{50};
};

struct OrderSocketExecutorConfig {
    static constexpr size_t kVenueCount = 7;

    std::array<VenueConfig, kVenueCount> venues{};
    std::array<VenueOps, kVenueCount> ops{};

    // Engine-provided policy callbacks (avoid guessing order semantics).
    using OrderKindResolver = OrderKind (*)(const OrderRequest& req, void* ctx);
    using ExecStatusMapper  = ExecStatus (*)(InternalEvent ev, void* ctx);
    using OrderIdGenerator  = OrderID (*)(void* ctx);
    using VenueIndexFn      = size_t (*)(Venue venue, void* ctx);

    OrderKindResolver order_kind{nullptr};
    ExecStatusMapper  status_map{nullptr};
    OrderIdGenerator  id_gen{nullptr};
    VenueIndexFn      venue_index{nullptr};

    void* order_kind_ctx{nullptr};
    void* status_map_ctx{nullptr};
    void* id_gen_ctx{nullptr};
    void* venue_index_ctx{nullptr};

    OrderID invalid_id{};

    int timer_tick_ms{1};  // steady_clock-based timeout checks
};

// =============================================================================
// OrderSocketExecutor
// =============================================================================
class OrderSocketExecutor {
public:
    explicit OrderSocketExecutor(const OrderSocketExecutorConfig& cfg);
    ~OrderSocketExecutor();

    bool start();
    void stop();

    // Returns generated OrderID, or cfg.invalid_id if queue is full/not running.
    OrderID submit(const OrderRequest& req);

    // Engine-side: non-blocking pop of results (SPSC).
    bool try_pop_result(OrderResult& out);

private:
    static constexpr size_t kInboundQueueSize = params::buffers::RESULT_RING_CAPACITY;
    static constexpr size_t kResultQueueSize  = params::buffers::RESULT_RING_CAPACITY;
    static constexpr size_t kPendingPerVenue  = params::buffers::MAX_ORDERS_PER_VENUE;

    struct PendingRequest {
        OrderRequest req{};
        OrderID id{};
        OrderKind kind{OrderKind::Limit};
    };

    static_assert(std::is_trivially_copyable_v<PendingRequest>,
                  "OrderRequest must be trivially copyable for lock-free queue.");

    template <size_t N>
    class PendingQueue {
    public:
        bool push(const PendingRequest& req) {
            if (size_ >= N) return false;
            buf_[tail_] = req;
            tail_ = (tail_ + 1) % N;
            ++size_;
            return true;
        }

        bool pop(PendingRequest& out) {
            if (size_ == 0) return false;
            out = buf_[head_];
            head_ = (head_ + 1) % N;
            --size_;
            return true;
        }

        bool empty() const { return size_ == 0; }
        void clear() { head_ = tail_ = size_ = 0; }

    private:
        std::array<PendingRequest, N> buf_{};
        size_t head_{0};
        size_t tail_{0};
        size_t size_{0};
    };

    struct Inflight {
        bool active{false};
        bool acked{false};
        bool cancel_sent{false};
        OrderID id{};
        OrderRequest req{};
        OrderKind kind{OrderKind::Limit};
        double filled_qty{0.0};
        double fill_price{0.0};
        std::chrono::steady_clock::time_point ack_deadline{};
        std::chrono::steady_clock::time_point fill_deadline{};
        std::chrono::steady_clock::time_point cancel_deadline{};
    };

    struct VenueState {
        OrderSocketExecutor* owner{nullptr};
        VenueConfig cfg{};
        VenueOps ops{};
        int ssl{0};

        us_socket_context_t* ctx{nullptr};
        us_socket_t* socket{nullptr};
        bool connected{false};
        bool authenticated{false};

        PendingQueue<kPendingPerVenue> pending{};
        Inflight inflight{};

        std::string tx_buf;
        size_t tx_offset{0};
    };

    void run_loop();
    void init_loop();
    void init_venues();
    void shutdown_venues();

    void handle_wakeup();
    void handle_timer();

    void enqueue_result(OrderID id, ExecStatus status, double filled_qty, double fill_price);
    void fail_closed(VenueState& v, InternalEvent ev, double filled_qty);

    void try_send_next(VenueState& v);
    void send_cancel(VenueState& v);
    void flush_tx(VenueState& v);

    void handle_exec_event(VenueState& v, const ExecEvent& ev);
    void handle_disconnect(VenueState& v);

    size_t venue_index_or_invalid(Venue venue) const;

    template <int SSL>
    static us_socket_t* on_open(us_socket_t* s, int is_client, char* ip, int ip_length);
    template <int SSL>
    static us_socket_t* on_data(us_socket_t* s, char* data, int length);
    template <int SSL>
    static us_socket_t* on_writable(us_socket_t* s);
    template <int SSL>
    static us_socket_t* on_close(us_socket_t* s, int code, void* reason);
    template <int SSL>
    static us_socket_t* on_end(us_socket_t* s);
    template <int SSL>
    static us_socket_t* on_connect_error(us_socket_t* s, int code);

    void on_socket_open(VenueState& v);
    void on_socket_data(VenueState& v, std::string_view data);
    void on_socket_writable(VenueState& v);
    void on_socket_close(VenueState& v);
    void on_socket_error(VenueState& v);

    static void on_wakeup(us_loop_t* loop);
    static void on_timer(us_timer_t* t);

    OrderSocketExecutorConfig cfg_;

    std::thread thread_;
    std::atomic<bool> running_{false};
    std::atomic<bool> stop_requested_{false};

    us_loop_t* loop_{nullptr};
    us_timer_t* timer_{nullptr};

    mpsc_ring<PendingRequest, kInboundQueueSize> inbound_;
    spsc_ring<OrderResult, kResultQueueSize> results_;

    std::array<VenueState, OrderSocketExecutorConfig::kVenueCount> venues_{};
};

}  // namespace execution
