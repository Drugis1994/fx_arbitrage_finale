#include "coinbase_ws_output.h"
#include "coinbase_adapter.h"
#include "parsing/fast_parser.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "core/config/params.h"

#include <simdjson.h>

using namespace simdjson;

namespace adapter {

void CoinbaseWsOut::schedule_refresh(CoinbaseAdapter& adapter) {
    if (!adapter.state_.ioc || !adapter.user_ws_client_) return;
    if (!adapter.user_ws_refresh_timer_) {
        adapter.user_ws_refresh_timer_ = std::make_unique<boost::asio::steady_timer>(*adapter.state_.ioc);
    }

    adapter.user_ws_refresh_timer_->expires_after(std::chrono::seconds(adapter.user_ws_refresh_sec_));
    adapter.user_ws_refresh_timer_->async_wait([&adapter](const boost::system::error_code& ec) {
        if (ec == boost::asio::error::operation_aborted) return;
        if (!adapter.user_ws_running_.load(std::memory_order_relaxed)) return;
        CoinbaseWsOut::refresh_subscription(adapter);
        CoinbaseWsOut::schedule_refresh(adapter);
    });
}

void CoinbaseWsOut::refresh_subscription(CoinbaseAdapter& adapter) {
    if (!adapter.user_ws_client_ || !adapter.user_ws_connected_.load(std::memory_order_relaxed)) return;
    std::string sub_payload = adapter.build_user_subscribe_payload(adapter.user_ws_symbols_);
    if (sub_payload.empty()) return;

    size_t start = 0;
    size_t end = sub_payload.find('\n');
    while (end != std::string::npos) {
        std::string msg = sub_payload.substr(start, end - start);
        if (!msg.empty()) {
            adapter.user_ws_client_->send(msg);
        }
        start = end + 1;
        end = sub_payload.find('\n', start);
    }
    std::string remaining = sub_payload.substr(start);
    if (!remaining.empty()) {
        adapter.user_ws_client_->send(remaining);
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
    std::string sub_payload = adapter.build_user_subscribe_payload(adapter.user_ws_symbols_);
    if (sub_payload.empty()) return;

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
    adapter.user_ws_client_->set_compression_enabled(true);  // Coinbase recommends permessage-deflate
    adapter.user_ws_client_->set_sub_delay_ms(params::network::COINBASE_SUB_DELAY_MS);
    adapter.user_ws_client_->set_on_connect([&adapter]() {
        bool was_ever = adapter.user_ws_ever_connected_.exchange(true, std::memory_order_relaxed);
        adapter.user_ws_connected_.store(true, std::memory_order_relaxed);
        std::string sub_payload = adapter.build_user_subscribe_payload(adapter.user_ws_symbols_);
        if (!sub_payload.empty()) {
            size_t start = 0;
            size_t end = sub_payload.find('\n');
            bool first = true;
            while (end != std::string::npos) {
                std::string msg = sub_payload.substr(start, end - start);
                if (!msg.empty()) {
                    if (first) {
                        adapter.user_ws_client_->set_write_payload(msg);
                        first = false;
                    } else {
                        adapter.user_ws_client_->add_write_payload(msg);
                    }
                }
                start = end + 1;
                end = sub_payload.find('\n', start);
            }
            std::string remaining = sub_payload.substr(start);
            if (!remaining.empty()) {
                if (first) {
                    adapter.user_ws_client_->set_write_payload(remaining);
                } else {
                    adapter.user_ws_client_->add_write_payload(remaining);
                }
            }
        }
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

    if (!sub_payload.empty()) {
        size_t start = 0;
        size_t end = sub_payload.find('\n');
        bool first = true;
        while (end != std::string::npos) {
            std::string msg = sub_payload.substr(start, end - start);
            if (!msg.empty()) {
                if (first) {
                    adapter.user_ws_client_->set_write_payload(msg);
                    first = false;
                } else {
                    adapter.user_ws_client_->add_write_payload(msg);
                }
            }
            start = end + 1;
            end = sub_payload.find('\n', start);
        }
        std::string remaining = sub_payload.substr(start);
        if (!remaining.empty()) {
            if (first) {
                adapter.user_ws_client_->set_write_payload(remaining);
            } else {
                adapter.user_ws_client_->add_write_payload(remaining);
            }
        }
    }

    adapter.user_ws_running_.store(true, std::memory_order_relaxed);
    adapter.user_ws_client_->start();
    schedule_refresh(adapter);
    log_event("coinbase", "user_ws_start", "url=%s", adapter.ws_user_url_.c_str());
}

void CoinbaseWsOut::stop(CoinbaseAdapter& adapter) {
    adapter.user_ws_running_.store(false, std::memory_order_relaxed);
    adapter.user_ws_connected_.store(false, std::memory_order_relaxed);
    adapter.user_ws_ever_connected_.store(false, std::memory_order_relaxed);
    if (adapter.user_ws_refresh_timer_) {
        adapter.user_ws_refresh_timer_->cancel();
        adapter.user_ws_refresh_timer_.reset();
    }
    adapter.user_ws_symbols_.clear();
    if (adapter.user_ws_client_) {
        adapter.user_ws_client_->stop();
        adapter.user_ws_client_.reset();
    }
}

void CoinbaseWsOut::handle_message(CoinbaseAdapter& adapter, std::string_view msg) {
    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    auto parse_result = parser.parse(buf, msg.size());
    if (parse_result.error()) return;
    doc = parse_result.value();

    if (!doc.is_object()) return;

    std::string_view type_sv;
    auto type_result = doc["type"];
    if (!type_result.error() && type_result.is_string()) {
        type_sv = type_result.get_string().value();
        if (type_sv == "subscriptions") {
            log_event("coinbase", "user_sub_ack", "type=subscriptions");
            return;
        }
        if (type_sv == "error") {
            std::string_view channel_sv;
            auto channel_result = doc["channel"];
            if (!channel_result.error() && channel_result.is_string()) {
                channel_sv = channel_result.get_string().value();
            }
            std::string_view msg_sv;
            if (doc["message"].get_string().get(msg_sv)) msg_sv = std::string_view{};
            std::string_view reason_sv;
            if (doc["reason"].get_string().get(reason_sv)) reason_sv = std::string_view{};
            log_event("coinbase", "user_sub_error", "channel=%.*s msg=%.*s reason=%.*s payload=%.*s",
                      (int)channel_sv.size(), channel_sv.data(),
                      (int)msg_sv.size(), msg_sv.data(),
                      (int)reason_sv.size(), reason_sv.data(),
                      (int)msg.size(), msg.data());
            return;
        }
    }

    std::string_view channel_sv;
    auto channel_result = doc["channel"];
    if (!channel_result.error() && channel_result.is_string()) {
        channel_sv = channel_result.get_string().value();
    }

    if (channel_sv == "user") {
        handle_user_channel(adapter, doc);
    }
}

void CoinbaseWsOut::handle_user_channel(CoinbaseAdapter& adapter, simdjson::dom::element& doc) {
    auto events_result = doc["events"];
    if (events_result.error() || !events_result.is_array()) return;

    int64_t seq = 0;
    auto seq_result = doc["sequence_num"];
    if (!seq_result.error()) {
        auto i64 = seq_result.get_int64();
        if (!i64.error()) seq = i64.value_unsafe();
    }

    (void)seq;  // seq not used in new per-venue bus (no venue_seq field)

    for (dom::element event : events_result.get_array().value()) {
        std::string_view event_type;
        auto type_result = event["type"];
        if (!type_result.error() && type_result.is_string()) {
            event_type = type_result.get_string().value();
        }
        const bool is_snapshot = (event_type == "snapshot");

        auto orders_result = event["orders"];
        if (orders_result.error() || !orders_result.is_array()) continue;

        for (dom::element order : orders_result.get_array().value()) {
            // Parse common fields
            std::string_view sv;
            std::string client_id, venue_id;
            std::string symbol;
            int8_t side = 0;

            if (!order["client_order_id"].get_string().get(sv)) {
                client_id.assign(sv.data(), sv.size());
            }
            if (!order["order_id"].get_string().get(sv)) {
                venue_id.assign(sv.data(), sv.size());
            }
            if (!order["product_id"].get_string().get(sv)) {
                symbol.assign(sv.data(), sv.size());
            }
            if (!order["side"].get_string().get(sv)) {
                if (sv.size() > 0) {
                    char c = sv[0];
                    side = (c == 'B' || c == 'b') ? 1 : (c == 'S' || c == 's') ? -1 : 0;
                }
            }
            double filled_qty = 0.0;
            double leaves_qty = 0.0;
            double avg_price = 0.0;
            double total_fees = 0.0;

            if (!order["cumulative_quantity"].get_string().get(sv)) {
                fast_parse::parse_double(sv, filled_qty);
            }
            if (!order["leaves_quantity"].get_string().get(sv)) {
                fast_parse::parse_double(sv, leaves_qty);
            }
            if (!order["avg_price"].get_string().get(sv)) {
                fast_parse::parse_double(sv, avg_price);
            }
            if (!order["total_fees"].get_string().get(sv)) {
                fast_parse::parse_double(sv, total_fees);
            }

            // Skip SNAPSHOT events (no EventType in new per-venue bus)
            // They are primarily for internal state reconstruction
            if (is_snapshot) {
                continue;
            }

            // Build adapter::OrderEvent for internal state tracking
            OrderEvent ev{};
            ev.venue_id = adapter.state_.venue_id;
            ev.client_order_id = client_id;
            ev.venue_order_id = venue_id;
            ev.filled_qty = filled_qty;
            ev.remaining_qty = leaves_qty;
            ev.avg_price = avg_price;
            ev.commission = total_fees;
            ev.cumulative_quote = avg_price * filled_qty;
            ev.side = side;
            if (!symbol.empty()) ev.symbol = symbol;

            std::string_view status;
            if (!order["status"].get_string().get(status)) {
                if (status == "FILLED") {
                    ev.type = OrderEventType::FILLED;
                    adapter.update_pending_async_order(ev, leaves_qty);
                    ev.ts_ns_local = mono_ns_fast();
                    adapter.submit_order_event(ev);
                } else if (status == "CANCELLED" || status == "EXPIRED" || status == "CANCEL_QUEUED") {
                    ev.type = OrderEventType::CANCELED;
                    adapter.update_pending_async_order(ev, leaves_qty);
                    ev.ts_ns_local = mono_ns_fast();
                    adapter.submit_order_event(ev);
                } else if (status == "FAILED") {
                    ev.type = OrderEventType::REJECTED;
                    ev.error_code = -1;
                    adapter.update_pending_async_order(ev, leaves_qty);
                    ev.ts_ns_local = mono_ns_fast();
                    adapter.submit_order_event(ev);
                } else if (status == "OPEN" || status == "PENDING") {
                    if (filled_qty > 0.0 && leaves_qty > 0.0) {
                        ev.type = OrderEventType::PARTIAL;
                        adapter.update_pending_async_order(ev, leaves_qty);
                        ev.ts_ns_local = mono_ns_fast();
                        adapter.submit_order_event(ev);
                    } else {
                        ev.type = OrderEventType::ACKED;
                        adapter.update_pending_async_order(ev, leaves_qty);
                        ev.ts_ns_local = mono_ns_fast();
                        adapter.submit_order_event(ev);
                    }
                }
                // Unknown status: don't publish
            }
        }
    }
}

} // namespace adapter
