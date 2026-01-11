#pragma once
/**
 * kraken_ws_order_entry.h - Kraken WS v2 order entry + pending tracking
 */

#include <algorithm>
#include <array>
#include <atomic>
#include <chrono>
#include <cstring>
#include <functional>
#include <string>
#include <string_view>

#include <simdjson.h>

#include "kraken_ws_protocol.h"
#include "kraken_ws_transport.h"
#include "kraken_ws_user_stream.h"
#include "../common/fast_order_json.h"
#include "../common/parsing/parsing_utils.h"
#include "order_event_bus_kraken.h"
#include "utils/timer.h"

namespace adapter {

class KrakenWsOrderEntry {
public:
    using OrderCallback = std::function<void(bool success, const std::string& response)>;

    explicit KrakenWsOrderEntry(KrakenWsUserStream& user_stream)
        : user_stream_(user_stream) {}

    void set_transport(KrakenWsTransport* transport) { transport_ = transport; }

    uint64_t orders_sent() const { return orders_sent_.load(std::memory_order_relaxed); }
    uint64_t orders_acked() const { return orders_acked_.load(std::memory_order_relaxed); }
    uint64_t orders_failed() const { return orders_failed_.load(std::memory_order_relaxed); }
    uint64_t pending_overflow_count() const { return pending_overflow_count_.load(std::memory_order_relaxed); }
    uint64_t pending_high_water_mark() const { return pending_high_water_mark_.load(std::memory_order_relaxed); }

    double avg_latency_us() const {
        uint64_t acked = orders_acked_.load(std::memory_order_relaxed);
        if (acked == 0) return 0.0;
        uint64_t total = total_latency_us_.load(std::memory_order_relaxed);
        return static_cast<double>(total) / static_cast<double>(acked);
    }

    // Server-side latency tracking (from time_in/time_out in responses)
    double avg_server_latency_us() const {
        uint64_t count = server_latency_count_.load(std::memory_order_relaxed);
        if (count == 0) return 0.0;
        uint64_t total = total_server_latency_us_.load(std::memory_order_relaxed);
        return static_cast<double>(total) / static_cast<double>(count);
    }

    // Default deadline offset in milliseconds (5000ms = 5s, Kraken default)
    // Range: 500ms to 60000ms per Kraken docs
    static constexpr uint64_t DEFAULT_DEADLINE_OFFSET_MS = 5000;

    uint64_t next_request_id() { return next_req_id(); }

    void place_ioc_order(std::string_view symbol,
                         std::string_view side,
                         double quantity,
                         double price,
                         std::string_view token,
                         async_order_t* async_order,
                         on_async_order_cb async_cb,
                         void* async_user,
                         OrderCallback cb) {
        if (!transport_) {
            if (cb) cb(false, "{\"error\":\"Transport not ready\"}");
            return;
        }
        if (token.empty()) {
            if (cb) cb(false, "{\"error\":\"No token\"}");
            return;
        }

        kraken::ws::OrderCorrelation corr;
        corr.init(next_req_id());

        PendingSlot* slot = store_pending(corr.req_id);
        if (!slot) {
            if (cb) cb(false, "{\"error\":\"Pending ring full\"}");
            return;
        }

        slot->cb = std::move(cb);
        slot->send_time_us = now_us();
        slot->async_order = async_order;
        slot->async_cb = async_cb;
        slot->async_user = async_user;
        slot->side = kraken::ws::parse_side(side);
        copy_sv(symbol, slot->symbol, sizeof(slot->symbol));
        copy_sv(corr.client_id.view(), slot->client_id, sizeof(slot->client_id));

        user_stream_.register_async_order(slot->client_id, slot->symbol, slot->side,
                                          async_order, async_cb, async_user);

        // Calculate deadline: current wall time + offset (protects against latency)
        uint64_t deadline_ms = timer::wall_ms() + DEFAULT_DEADLINE_OFFSET_MS;

        char buf[params::buffers::FAST_ORDER_JSON_BUFFER];
        int len = fast_json::build_kraken_ioc_order(
            buf,
            corr.req_id,
            symbol,
            side,
            quantity,
            price,
            token,
            corr.client_id.view(),
            deadline_ms  // Prevent matching after this time
        );

        orders_sent_.fetch_add(1, std::memory_order_relaxed);

        transport_->send(std::string_view(buf, static_cast<size_t>(len)),
                         [this, req_id = corr.req_id](bool success) {
            if (success) return;
            PendingSlot* pending = find_pending(req_id);
            if (!pending) return;
            fail_pending(*pending, "Send failed");
            if (pending->cb) pending->cb(false, "{\"error\":\"Send failed\"}");
            clear_pending(req_id);
        });
    }

    void place_market_order(std::string_view symbol,
                            std::string_view side,
                            double quantity,
                            double aggressive_price,
                            std::string_view token,
                            async_order_t* async_order,
                            on_async_order_cb async_cb,
                            void* async_user,
                            OrderCallback cb) {
        place_ioc_order(symbol, side, quantity, aggressive_price, token,
                        async_order, async_cb, async_user, std::move(cb));
    }

    void send_cancel_after(int timeout_sec, std::string_view token) {
        if (!transport_ || token.empty()) return;
        uint64_t req_id = next_req_id();

        char buf[params::buffers::FAST_ORDER_JSON_BUFFER];
        int len = fast_json::build_kraken_cancel_after(buf, req_id, timeout_sec, token);
        (void)transport_->send(std::string_view(buf, static_cast<size_t>(len)));
    }

    void send_cancel_all(std::string_view token) {
        if (!transport_ || token.empty()) return;
        uint64_t req_id = next_req_id();

        char buf[params::buffers::FAST_ORDER_JSON_BUFFER];
        int len = fast_json::build_kraken_cancel_all(buf, req_id, token);
        (void)transport_->send(std::string_view(buf, static_cast<size_t>(len)));
    }

    void handle_message(std::string_view raw_msg, simdjson::ondemand::document& doc) {
        std::string_view method;
        if (doc[kraken::kJsonFieldMethod].get_string().get(method) != simdjson::SUCCESS) return;
        const auto method_type = kraken::ws::parse_method(method);
        switch (method_type) {
            case kraken::ws::Method::AddOrder:
            case kraken::ws::Method::CancelAll:
            case kraken::ws::Method::CancelAllOrdersAfter:
            case kraken::ws::Method::Subscribe:
            case kraken::ws::Method::Unsubscribe:
                break;
            default:
                return;
        }

        uint64_t req_id = 0;
        if (doc[kraken::kJsonFieldReqId].get_uint64().get(req_id) != simdjson::SUCCESS) return;
        PendingSlot* pending = find_pending(req_id);
        if (!pending) return;

        bool success = false;
        (void)doc[kraken::kJsonFieldSuccess].get_bool().get(success);

        if (success) {
            orders_acked_.fetch_add(1, std::memory_order_relaxed);
            total_latency_us_.fetch_add(now_us() - pending->send_time_us, std::memory_order_relaxed);

            // Parse time_in/time_out for server-side latency tracking
            // These are RFC3339 timestamps with microsecond precision
            std::string_view time_in_sv, time_out_sv;
            if (doc[kraken::kJsonFieldTimeIn].get_string().get(time_in_sv) == simdjson::SUCCESS &&
                doc[kraken::kJsonFieldTimeOut].get_string().get(time_out_sv) == simdjson::SUCCESS) {
                // Parse ISO8601 timestamps (simplified: extract microseconds from fractional part)
                // Format: 2026-01-10T12:00:05.123456Z
                auto parse_us = [](std::string_view sv) -> uint64_t {
                    // Find the '.' and parse fractional seconds
                    auto dot = sv.find('.');
                    if (dot == std::string_view::npos) return 0;
                    auto frac_start = dot + 1;
                    auto frac_end = sv.find('Z', frac_start);
                    if (frac_end == std::string_view::npos) frac_end = sv.size();
                    uint64_t frac = 0;
                    int digits = 0;
                    for (size_t i = frac_start; i < frac_end && digits < 6; ++i, ++digits) {
                        frac = frac * 10 + (sv[i] - '0');
                    }
                    while (digits < 6) { frac *= 10; ++digits; }  // Pad to microseconds
                    return frac;
                };
                // For relative latency, we only need the difference in fractional seconds
                // (same second assumed for low-latency orders)
                uint64_t in_us = parse_us(time_in_sv);
                uint64_t out_us = parse_us(time_out_sv);
                if (out_us >= in_us) {
                    total_server_latency_us_.fetch_add(out_us - in_us, std::memory_order_relaxed);
                    server_latency_count_.fetch_add(1, std::memory_order_relaxed);
                }
            }

            if (method_type == kraken::ws::Method::AddOrder) {
                std::string_view order_id;
                auto result = doc["result"];
                if (!result.error()) {
                    (void)result["order_id"].get_string().get(order_id);
                }
                if (!order_id.empty()) {
                    user_stream_.update_venue_order_id(pending->client_id, order_id);
                }
                char order_id_buf[params::buffers::ORDER_ID_MAX_LENGTH]{};
                if (!order_id.empty()) {
                    copy_sv(order_id, order_id_buf, sizeof(order_id_buf));
                }
                order_bus::kraken::publish_ack(
                    pending->client_id,
                    order_id_buf,
                    pending->symbol,
                    pending->side
                );
            }

            if (pending->cb) pending->cb(true, std::string(raw_msg));
        } else {
            orders_failed_.fetch_add(1, std::memory_order_relaxed);
            fail_pending(*pending, "Order rejected");
            if (pending->cb) pending->cb(false, std::string(raw_msg));
        }

        clear_pending(req_id);
    }

    void clear_all(const char* error_msg) {
        for (auto& slot : pending_) {
            if (!slot.active) continue;
            if (error_msg) {
                fail_pending(slot, error_msg);
            }
            if (slot.cb) slot.cb(false, error_msg ? error_msg : "Disconnected");
            slot = PendingSlot{};
        }
    }

private:
    struct PendingSlot {
        uint64_t req_id{0};
        uint64_t send_time_us{0};
        OrderCallback cb;
        async_order_t* async_order{nullptr};
        on_async_order_cb async_cb{nullptr};
        void* async_user{nullptr};
        char client_id[kraken::ws::ClientOrderId::kLen + 1]{};
        char symbol[params::buffers::PAIR_STR_SIZE]{};
        int8_t side{0};
        bool active{false};
    };

    static constexpr size_t kPendingRingSize = 4096;  // power of two, increased from 1024
    static constexpr size_t kPendingMask = kPendingRingSize - 1;

    static uint64_t now_us() {
        return static_cast<uint64_t>(std::chrono::duration_cast<std::chrono::microseconds>(
            std::chrono::steady_clock::now().time_since_epoch()).count());
    }

    static void copy_sv(std::string_view sv, char* dst, size_t dst_size) {
        if (!dst || dst_size == 0) return;
        size_t len = std::min(sv.size(), dst_size - 1);
        std::memcpy(dst, sv.data(), len);
        dst[len] = '\0';
    }

    uint64_t next_req_id() {
        return request_id_.fetch_add(1, std::memory_order_relaxed);
    }

    PendingSlot* store_pending(uint64_t req_id) {
        PendingSlot& slot = pending_[req_id & kPendingMask];
        if (slot.active && slot.req_id != req_id) {
            // Overwrite old slot (outstanding > ring size) - CRITICAL: track this
            pending_overflow_count_.fetch_add(1, std::memory_order_relaxed);
            fail_pending(slot, "Pending slot overwritten");
        }
        slot.req_id = req_id;
        slot.active = true;

        // Track high water mark for capacity monitoring
        uint64_t current_outstanding = orders_sent_.load(std::memory_order_relaxed) -
                                       orders_acked_.load(std::memory_order_relaxed) -
                                       orders_failed_.load(std::memory_order_relaxed);
        uint64_t prev_hwm = pending_high_water_mark_.load(std::memory_order_relaxed);
        while (current_outstanding > prev_hwm) {
            if (pending_high_water_mark_.compare_exchange_weak(prev_hwm, current_outstanding,
                                                               std::memory_order_relaxed)) {
                break;
            }
        }
        return &slot;
    }

    PendingSlot* find_pending(uint64_t req_id) {
        PendingSlot& slot = pending_[req_id & kPendingMask];
        if (!slot.active || slot.req_id != req_id) return nullptr;
        return &slot;
    }

    void clear_pending(uint64_t req_id) {
        PendingSlot& slot = pending_[req_id & kPendingMask];
        slot = PendingSlot{};
    }

    void fail_pending(PendingSlot& slot, const char* error_msg) {
        if (slot.async_order) {
            slot.async_order->error_msg = error_msg;
            slot.async_order->complete_time_ns = tsc_cycles();
            async_order_status_update(slot.async_order, ASYNC_ORDER_REJECTED);
        }
        if (slot.async_cb && slot.async_order) {
            slot.async_cb(slot.async_order, slot.async_user);
        }
        user_stream_.remove_async_order(slot.client_id);
    }

    KrakenWsUserStream& user_stream_;
    KrakenWsTransport* transport_{nullptr};

    std::atomic<uint64_t> request_id_{1};
    std::atomic<uint64_t> orders_sent_{0};
    std::atomic<uint64_t> orders_acked_{0};
    std::atomic<uint64_t> orders_failed_{0};
    std::atomic<uint64_t> total_latency_us_{0};
    std::atomic<uint64_t> pending_overflow_count_{0};
    std::atomic<uint64_t> pending_high_water_mark_{0};
    // Server-side latency from time_in/time_out (Kraken-provided)
    std::atomic<uint64_t> total_server_latency_us_{0};
    std::atomic<uint64_t> server_latency_count_{0};

    std::array<PendingSlot, kPendingRingSize> pending_{};
};

} // namespace adapter
