#include "coinbase_ws_output.h"
#include "coinbase_adapter.h"
#include "parsing/fast_parser.h"
#include "parsing/simdjson_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "core/config/params.h"

#include <simdjson.h>
#include <chrono>

using namespace simdjson;

namespace adapter {
namespace {

inline void set_write_payloads(WsClientAsync& client, const std::vector<std::string>& payloads) {
    if (payloads.empty()) return;
    client.set_write_payload(payloads.front());
    for (size_t i = 1; i < payloads.size(); ++i) {
        client.add_write_payload(payloads[i]);
    }
}

} // namespace

void CoinbaseWsOut::schedule_refresh(CoinbaseAdapter& adapter) {
    if (!adapter.state_.ioc || !adapter.user_ws_client_) return;
    if (adapter.user_ws_refresh_thread_.joinable()) return;
    adapter.user_ws_refresh_stop_.store(false, std::memory_order_relaxed);
    adapter.user_ws_refresh_thread_ = std::thread([&adapter]() {
        std::unique_lock<std::mutex> lock(adapter.user_ws_refresh_mtx_);
        while (!adapter.user_ws_refresh_stop_.load(std::memory_order_relaxed)) {
            if (adapter.user_ws_refresh_cv_.wait_for(
                    lock,
                    std::chrono::seconds(adapter.user_ws_refresh_sec_),
                    [&adapter]() {
                        return adapter.user_ws_refresh_stop_.load(std::memory_order_relaxed);
                    })) {
                break;
            }
            lock.unlock();
            if (adapter.user_ws_running_.load(std::memory_order_relaxed)) {
                CoinbaseWsOut::refresh_subscription(adapter);
            }
            lock.lock();
        }
    });
}

void CoinbaseWsOut::refresh_subscription(CoinbaseAdapter& adapter) {
    if (!adapter.user_ws_client_ || !adapter.user_ws_connected_.load(std::memory_order_relaxed)) return;
    auto payloads = adapter.build_user_subscribe_messages(adapter.user_ws_symbols_);
    if (payloads.empty()) return;
    for (auto& msg : payloads) {
        if (!msg.empty()) {
            adapter.user_ws_client_->send(std::move(msg));
        }
    }
    log_event("coinbase", "user_ws_refresh", "resubscribed");
}

void CoinbaseWsOut::start(CoinbaseAdapter& adapter, const std::vector<std::string>& symbols) {
    if (adapter.user_ws_running_.load(std::memory_order_relaxed)) return;
    if (!adapter.state_.ioc) {
        log_event("coinbase", "user_ws_skip", "no io_context");
        return;
    }
    if (adapter.ws_user_url_.empty()) {
        log_event("coinbase", "user_ws_skip", "user ws url missing");
        return;
    }

    adapter.user_ws_symbols_ = symbols;
    auto payloads = adapter.build_user_subscribe_messages(adapter.user_ws_symbols_);
    if (payloads.empty()) return;

    adapter.user_ws_client_ = std::make_shared<WsClientAsync>(
        *adapter.state_.ioc,
        adapter.ws_user_url_,
        [&adapter](std::string_view msg) { CoinbaseWsOut::handle_message(adapter, msg); },
        [&adapter](std::string_view err) {
            adapter.emit_error(err);
            bool was_connected = adapter.user_ws_connected_.exchange(false, std::memory_order_relaxed);
            if (was_connected) {
                OrderEvent ev{};
                ev.venue_id = adapter.state_.venue_id;
                ev.type = OrderEventType::DISCONNECT;
                ev.ts_ns_local = mono_ns_fast();
                adapter.submit_order_event(ev);
            }
        }
    );

    adapter.user_ws_client_->set_venue_id(adapter.state_.venue_id);
    adapter.user_ws_client_->set_ping_interval(adapter.state_.ws_ping_sec);
    adapter.user_ws_client_->set_compression_enabled(true);  // Request permessage-deflate when supported.
    adapter.user_ws_client_->set_sub_delay_ms(params::network::COINBASE_SUB_DELAY_MS);
    adapter.user_ws_client_->set_on_connect([&adapter]() {
        bool was_ever = adapter.user_ws_ever_connected_.exchange(true, std::memory_order_relaxed);
        adapter.user_ws_connected_.store(true, std::memory_order_relaxed);
        auto reconnect_payloads = adapter.build_user_subscribe_messages(adapter.user_ws_symbols_);
        set_write_payloads(*adapter.user_ws_client_, reconnect_payloads);
        if (was_ever) {
            OrderEvent ev{};
            ev.venue_id = adapter.state_.venue_id;
            ev.type = OrderEventType::RECONNECT;
            ev.ts_ns_local = mono_ns_fast();
            adapter.submit_order_event(ev);
            // Note: RESYNC_BEGIN events are handled internally by adapter.start_resync()
            // but not published to the new per-venue order_bus (no EventType for it)
            adapter.start_resync();
        }
    });

    set_write_payloads(*adapter.user_ws_client_, payloads);

    adapter.user_ws_running_.store(true, std::memory_order_relaxed);
    adapter.user_ws_client_->start();
    schedule_refresh(adapter);
    log_event("coinbase", "user_ws_start", "url=%s", adapter.ws_user_url_.c_str());
}

void CoinbaseWsOut::stop(CoinbaseAdapter& adapter) {
    adapter.user_ws_running_.store(false, std::memory_order_relaxed);
    adapter.user_ws_connected_.store(false, std::memory_order_relaxed);
    adapter.user_ws_ever_connected_.store(false, std::memory_order_relaxed);
    adapter.user_ws_refresh_stop_.store(true, std::memory_order_relaxed);
    adapter.user_ws_refresh_cv_.notify_all();
    if (adapter.user_ws_refresh_thread_.joinable()) {
        adapter.user_ws_refresh_thread_.join();
    }
    adapter.user_ws_symbols_.clear();
    if (adapter.user_ws_client_) {
        adapter.user_ws_client_->stop();
        adapter.user_ws_client_.reset();
    }
}

void CoinbaseWsOut::handle_message(CoinbaseAdapter& adapter, std::string_view msg) {
    auto& parser = fast_json::get_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    size_t buf_cap = ws_buf.capacity();
    auto doc_result = parser.iterate(buf, msg.size(), buf_cap);
    if (doc_result.error()) return;
    auto doc = std::move(doc_result).value_unsafe();
    auto obj_result = doc.get_object();
    if (obj_result.error()) return;
    auto obj = obj_result.value_unsafe();

    std::string_view type_sv;
    auto type_field = obj.find_field_unordered(coinbase::kFieldType);
    if (!type_field.error()) {
        type_sv = sj::od_get_string(type_field.value_unsafe());
        if (type_sv == coinbase::kTypeSubscriptions) {
            log_event("coinbase", "user_sub_ack", "type=subscriptions");
            return;
        }
        if (type_sv == coinbase::kTypeError) {
            std::string_view channel_sv;
            auto channel_field = obj.find_field_unordered(coinbase::kFieldChannel);
            if (!channel_field.error()) {
                channel_sv = sj::od_get_string(channel_field.value_unsafe());
            }
            std::string_view msg_sv;
            auto msg_field = obj.find_field_unordered(coinbase::kFieldMessage);
            if (!msg_field.error()) {
                msg_sv = sj::od_get_string(msg_field.value_unsafe());
            }
            std::string_view reason_sv;
            auto reason_field = obj.find_field_unordered(coinbase::kFieldReason);
            if (!reason_field.error()) {
                reason_sv = sj::od_get_string(reason_field.value_unsafe());
            }
            log_event("coinbase", "user_sub_error", "channel=%.*s msg=%.*s reason=%.*s payload=%.*s",
                      (int)channel_sv.size(), channel_sv.data(),
                      (int)msg_sv.size(), msg_sv.data(),
                      (int)reason_sv.size(), reason_sv.data(),
                      (int)msg.size(), msg.data());
            return;
        }
    }

    std::string_view channel_sv;
    auto channel_field = obj.find_field_unordered(coinbase::kFieldChannel);
    if (!channel_field.error()) {
        channel_sv = sj::od_get_string(channel_field.value_unsafe());
    }

    if (channel_sv == coinbase::kChannelUser) {
        handle_user_channel(adapter, obj);
    }
}

void CoinbaseWsOut::handle_user_channel(CoinbaseAdapter& adapter, simdjson::ondemand::object& obj) {
    auto events_field = obj.find_field_unordered(coinbase::kFieldEvents);
    if (events_field.error()) return;
    auto events_result = events_field.get_array();
    if (events_result.error()) return;

    auto seq_field = obj.find_field_unordered(coinbase::kFieldSequenceNum);
    if (!seq_field.error()) {
        (void)sj::od_get_int64(seq_field.value_unsafe());
    }

    for (auto event : events_result.value_unsafe()) {
        std::string_view event_type;
        auto type_field = event.find_field_unordered(coinbase::kFieldType);
        if (!type_field.error()) {
            event_type = sj::od_get_string(type_field.value_unsafe());
        }
        if (event_type == coinbase::kTypeSnapshot) {
            continue;
        }

        auto orders_field = event.find_field_unordered(coinbase::kFieldOrders);
        if (orders_field.error()) continue;
        auto orders_result = orders_field.get_array();
        if (orders_result.error()) continue;

        for (auto order : orders_result.value_unsafe()) {
            std::string_view status;
            auto status_field = order.find_field_unordered(coinbase::kFieldStatus);
            if (status_field.error()) continue;
            status = sj::od_get_string(status_field.value_unsafe());
            if (status.empty()) continue;

            OrderEventType type;
            if (status == "FILLED") {
                type = OrderEventType::FILLED;
            } else if (status == "CANCELLED" || status == "EXPIRED" || status == "CANCEL_QUEUED") {
                type = OrderEventType::CANCELED;
            } else if (status == "FAILED") {
                type = OrderEventType::REJECTED;
            } else if (status == "OPEN" || status == "PENDING") {
                type = OrderEventType::ACKED;
            } else {
                continue;
            }

            double filled_qty = 0.0;
            double leaves_qty = 0.0;
            double avg_price = 0.0;
            double total_fees = 0.0;

            auto cum_field = order.find_field_unordered("cumulative_quantity");
            if (!cum_field.error()) {
                filled_qty = sj::od_get_double(cum_field.value_unsafe());
            }
            auto leaves_field = order.find_field_unordered("leaves_quantity");
            if (!leaves_field.error()) {
                leaves_qty = sj::od_get_double(leaves_field.value_unsafe());
            }
            auto avg_field = order.find_field_unordered("avg_price");
            if (!avg_field.error()) {
                avg_price = sj::od_get_double(avg_field.value_unsafe());
            }
            auto fees_field = order.find_field_unordered("total_fees");
            if (!fees_field.error()) {
                total_fees = sj::od_get_double(fees_field.value_unsafe());
            }
            if (type == OrderEventType::ACKED && filled_qty > 0.0 && leaves_qty > 0.0) {
                type = OrderEventType::PARTIAL;
            }

            std::string_view client_id_sv;
            std::string_view venue_id_sv;
            std::string_view symbol_sv;
            int8_t side = 0;

            auto client_field = order.find_field_unordered("client_order_id");
            if (!client_field.error()) {
                client_id_sv = sj::od_get_string(client_field.value_unsafe());
            }
            auto venue_field = order.find_field_unordered("order_id");
            if (!venue_field.error()) {
                venue_id_sv = sj::od_get_string(venue_field.value_unsafe());
            }
            auto symbol_field = order.find_field_unordered("product_id");
            if (!symbol_field.error()) {
                symbol_sv = sj::od_get_string(symbol_field.value_unsafe());
            }
            auto side_field = order.find_field_unordered("side");
            if (!side_field.error()) {
                std::string_view side_sv = sj::od_get_string(side_field.value_unsafe());
                if (!side_sv.empty()) {
                    char c = side_sv[0];
                    side = (c == 'B' || c == 'b') ? 1 : (c == 'S' || c == 's') ? -1 : 0;
                }
            }

            OrderEvent ev{};
            ev.venue_id = adapter.state_.venue_id;
            ev.type = type;
            if (!client_id_sv.empty()) ev.client_order_id.assign(client_id_sv.data(), client_id_sv.size());
            if (!venue_id_sv.empty()) ev.venue_order_id.assign(venue_id_sv.data(), venue_id_sv.size());
            if (!symbol_sv.empty()) ev.symbol.assign(symbol_sv.data(), symbol_sv.size());
            ev.side = side;
            ev.filled_qty = filled_qty;
            ev.remaining_qty = leaves_qty;
            ev.avg_price = avg_price;
            ev.commission = total_fees;
            ev.cumulative_quote = avg_price * filled_qty;
            if (type == OrderEventType::REJECTED) {
                ev.error_code = -1;
            }

            adapter.update_pending_async_order(ev, leaves_qty);
            ev.ts_ns_local = mono_ns_fast();
            adapter.submit_order_event(ev);
            // Unknown status: don't publish
        }
    }
}

} // namespace adapter
