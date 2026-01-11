/**
 * okx_ws_output.cpp - OKX Order Execution WebSocket Implementation
 *
 * Only implements venue-specific order/auth logic.
 * All pending order tracking and stats are in WsOutputBase.
 */

#include "okx_ws_output.h"
#include "parsing/fast_parser.h"
#include "parsing/simdjson_helpers.h"
#include "utilities/padded_buffer.h"
#include "utils/timer.h"

#include <ctime>
#include <cstdio>
#include <cstring>

using namespace simdjson;

namespace ws {
namespace sj = adapter::sj;

// =============================================================================
// Required: connect_impl
// =============================================================================

bool OkxWsOutput::connect_impl() {
    ws_ = std::make_shared<WsClientAsync>(
        ioc(),
        okx_config_.ws_url,
        [this](std::string_view msg) { handle_message(msg); },
        [this](std::string_view err) { emit_error(err); }
    );

    ws_->set_venue_id(okx_config_.venue_id);
    ws_->set_ping_interval(okx_config_.ping_interval_sec);
    ws_->set_app_ping_payload("ping");
    ws_->set_compression_enabled(okx_config_.compression_enabled);
    ws_->set_max_write_queue_bytes(okx_config_.max_write_queue_bytes);
    ws_->set_on_connect([this]() { handle_ws_connect(); });

    ws_->start();
    return true;
}

// =============================================================================
// Required: disconnect_impl
// =============================================================================

void OkxWsOutput::disconnect_impl() {
    if (ws_) {
        ws_->stop();
        ws_.reset();
    }
    authenticated_.store(false, std::memory_order_relaxed);
    order_bus::okx::publish_disconnect();
}

// =============================================================================
// Required: place_market_order_impl
// =============================================================================

std::string OkxWsOutput::place_market_order_impl(const char* symbol, const char* side,
                                                  double qty, adapter::OrderCallback cb) {
    if (!authenticated_.load(std::memory_order_relaxed)) {
        if (cb) {
            adapter::OrderResult result{};
            result.error_msg = "Not authenticated";
            cb(result);
        }
        return "";
    }

    auto req = next_request_id();

    PendingOrder pending;
    size_t req_len = req.len;
    if (req_len >= sizeof(pending.request_id)) req_len = sizeof(pending.request_id) - 1;
    std::memcpy(pending.request_id, req.buf, req_len);
    pending.request_id[req_len] = '\0';
    adapter::OrderResult::copy_str(symbol, pending.symbol, sizeof(pending.symbol));
    adapter::OrderResult::copy_str(side, pending.side, sizeof(pending.side));
    pending.callback = std::move(cb);
    pending.submit_time_ns = tsc_cycles();
    if (!add_pending(req.seq, std::move(pending))) {
        if (pending.callback) {
            adapter::OrderResult result{};
            result.error_msg = "Pending ring full";
            pending.callback(result);
        }
        on_reject();
        return "";
    }

    const uint64_t exp_time_ms = timer::wall_ms() + static_cast<uint64_t>(okx_config_.order_expire_ms);

    // OKX order format - fast snprintf
    char buf[params::buffers::WS_OUTPUT_BUFFER_SIZE];
    int len = snprintf(buf, sizeof(buf),
        R"({"id":"%s","op":"order","args":[{"instId":"%s","tdMode":"cash","side":"%s","ordType":"market","sz":"%.*f","clOrdId":"%s","expTime":"%llu"}]})",
        req.c_str(), symbol, side, params::buffers::DEFAULT_QTY_PRECISION, qty, req.c_str(),
        (unsigned long long)exp_time_ms);

    ws_->send_text(buf, static_cast<size_t>(len));
    return std::string(req.view());
}

// =============================================================================
// Required: place_limit_order_impl
// =============================================================================

std::string OkxWsOutput::place_limit_order_impl(const char* symbol, const char* side,
                                                 double qty, double price, const char* tif,
                                                 adapter::OrderCallback cb) {
    if (!authenticated_.load(std::memory_order_relaxed)) {
        if (cb) {
            adapter::OrderResult result{};
            result.error_msg = "Not authenticated";
            cb(result);
        }
        return "";
    }

    auto req = next_request_id();

    PendingOrder pending;
    size_t req_len = req.len;
    if (req_len >= sizeof(pending.request_id)) req_len = sizeof(pending.request_id) - 1;
    std::memcpy(pending.request_id, req.buf, req_len);
    pending.request_id[req_len] = '\0';
    adapter::OrderResult::copy_str(symbol, pending.symbol, sizeof(pending.symbol));
    adapter::OrderResult::copy_str(side, pending.side, sizeof(pending.side));
    pending.callback = std::move(cb);
    pending.submit_time_ns = tsc_cycles();
    if (!add_pending(req.seq, std::move(pending))) {
        if (pending.callback) {
            adapter::OrderResult result{};
            result.error_msg = "Pending ring full";
            pending.callback(result);
        }
        on_reject();
        return "";
    }

    // Map TIF to OKX ordType
    const char* ord_type = "limit";
    if (strcmp(tif, "IOC") == 0) ord_type = "ioc";
    else if (strcmp(tif, "FOK") == 0) ord_type = "fok";

    const uint64_t exp_time_ms = timer::wall_ms() + static_cast<uint64_t>(okx_config_.order_expire_ms);

    // Fast snprintf
    char buf[params::buffers::WS_OUTPUT_BUFFER_SIZE];
    int len = snprintf(buf, sizeof(buf),
        R"({"id":"%s","op":"order","args":[{"instId":"%s","tdMode":"cash","side":"%s","ordType":"%s","sz":"%.*f","px":"%.*f","clOrdId":"%s","expTime":"%llu"}]})",
        req.c_str(), symbol, side, ord_type,
        params::buffers::DEFAULT_QTY_PRECISION, qty,
        params::buffers::DEFAULT_PRICE_PRECISION, price, req.c_str(),
        (unsigned long long)exp_time_ms);

    ws_->send_text(buf, static_cast<size_t>(len));
    return std::string(req.view());
}

// =============================================================================
// Required: cancel_order_impl
// =============================================================================

std::string OkxWsOutput::cancel_order_impl(const char* symbol, const char* order_id,
                                            adapter::OrderCallback cb) {
    if (!authenticated_.load(std::memory_order_relaxed)) {
        if (cb) {
            adapter::OrderResult result{};
            result.error_msg = "Not authenticated";
            cb(result);
        }
        return "";
    }

    auto req = next_request_id();

    PendingOrder pending;
    size_t req_len = req.len;
    if (req_len >= sizeof(pending.request_id)) req_len = sizeof(pending.request_id) - 1;
    std::memcpy(pending.request_id, req.buf, req_len);
    pending.request_id[req_len] = '\0';
    adapter::OrderResult::copy_str(symbol, pending.symbol, sizeof(pending.symbol));
    pending.callback = std::move(cb);
    pending.submit_time_ns = tsc_cycles();
    if (!add_pending(req.seq, std::move(pending))) {
        if (pending.callback) {
            adapter::OrderResult result{};
            result.error_msg = "Pending ring full";
            pending.callback(result);
        }
        on_reject();
        return "";
    }

    // Fast snprintf
    char buf[params::buffers::WS_OUTPUT_BUFFER_MEDIUM];
    int len = snprintf(buf, sizeof(buf),
        R"({"id":"%s","op":"cancel-order","args":[{"instId":"%s","ordId":"%s"}]})",
        req.c_str(), symbol, order_id);

    ws_->send_text(buf, static_cast<size_t>(len));
    return std::string(req.view());
}

// =============================================================================
// Required: parse_response_impl
// =============================================================================

void OkxWsOutput::parse_response_impl(std::string_view msg) {
    // Called from handle_message after basic parsing
    (void)msg;
}

// =============================================================================
// WebSocket Handlers
// =============================================================================

void OkxWsOutput::handle_ws_connect() {
    log_event("okx_out", "connected", "sending login");

    // Send authentication
    std::string login = build_login_payload();
    ws_->send(login);
}

void OkxWsOutput::handle_message(std::string_view msg) {
    if (msg == "pong") return;

    static thread_local PaddedJsonBuffer ws_buf;
    auto padded = ws_buf.prepare(msg);
    auto& parser = fast_json::get_parser();
    ondemand::document doc;
    if (parser.iterate(padded).get(doc)) return;

    ondemand::object obj;
    if (doc.get_object().get(obj)) return;

    // Check for login response
    auto event_field = obj.find_field_unordered("event");
    if (!event_field.error()) {
        std::string_view event = sj::od_get_string(event_field.value_unsafe());
        if (event == "login") {
            on_login_response(obj);
            return;
        }
        if (event == "error") {
            std::string_view code = sj::od_get_string(obj.find_field_unordered("code"));
            std::string_view error_msg = sj::od_get_string(obj.find_field_unordered("msg"));
            log_event("okx_out", "error", "code=%.*s msg=%.*s",
                      static_cast<int>(code.size()), code.data(),
                      static_cast<int>(error_msg.size()), error_msg.data());
            return;
        }
    }

    // Check for order response
    auto op_field = obj.find_field_unordered("op");
    if (!op_field.error()) {
        std::string_view op = sj::od_get_string(op_field.value_unsafe());
        if (op == "order" || op == "cancel-order") {
            parse_order_response(obj);
        }
        return;
    }

    // Check for orders channel push (execution reports)
    // Format: {"arg":{"channel":"orders","instType":"SPOT"},"data":[{...}]}
    auto arg_field = obj.find_field_unordered("arg");
    if (!arg_field.error()) {
        ondemand::object arg_obj;
        if (!arg_field.get_object().get(arg_obj)) {
            std::string_view channel = sj::od_get_string(arg_obj.find_field_unordered("channel"));
            if (channel == "orders") {
                parse_orders_push(obj);
            }
        }
    }
}

// =============================================================================
// Authentication
// =============================================================================

std::string OkxWsOutput::build_login_payload() {
    auto now = std::time(nullptr);
    char ts_buf[params::buffers::TIMESTAMP_BUFFER_SIZE];
    snprintf(ts_buf, sizeof(ts_buf), "%lld", (long long)now);

    char sign_str[params::buffers::SIGNATURE_BUFFER_SIZE];
    int sign_len = snprintf(sign_str, sizeof(sign_str), "%sGET/users/self/verify", ts_buf);
    // Use ultra-fast HMAC base64 with IPAD/OPAD pre-computation
    std::string_view signature = auth::hmac_sha256_b64_ultra(config().api_secret, {sign_str, static_cast<size_t>(sign_len)});

    char buf[params::buffers::WS_OUTPUT_BUFFER_SIZE];
    int len = snprintf(buf, sizeof(buf),
        R"({"op":"login","args":[{"apiKey":"%s","passphrase":"%s","timestamp":"%s","sign":"%.*s"}]})",
        config().api_key.c_str(), config().passphrase.c_str(), ts_buf, (int)signature.size(), signature.data());

    return std::string(buf, len);
}

void OkxWsOutput::on_login_response(ondemand::object& doc) {
    std::string_view code = sj::od_get_string(doc.find_field_unordered("code"));
    if (code == "0") {
        authenticated_.store(true, std::memory_order_relaxed);
        log_event("okx_out", "authenticated", "ready for orders");

        // Subscribe to orders channel for fill notifications
        // See: https://www.okx.com/docs-v5/en/#order-book-trading-trade-ws-order-channel
        const char* sub_msg = R"({"op":"subscribe","args":[{"channel":"orders","instType":"SPOT"}]})";
        ws_->send_text(sub_msg, std::strlen(sub_msg));
        log_event("okx_out", "subscribe", "orders channel (SPOT)");

        order_bus::okx::publish_reconnect();
        emit_connect(true);  // WsOutputBase method
    } else {
        std::string_view error_msg = sj::od_get_string(doc.find_field_unordered("msg"));
        if (!error_msg.empty()) {
            log_event("okx_out", "order_reject", "code=%.*s msg=%.*s",
                      static_cast<int>(code.size()), code.data(),
                      static_cast<int>(error_msg.size()), error_msg.data());
        }
        log_event("okx_out", "login_failed", "code=%.*s msg=%.*s",
                  static_cast<int>(code.size()), code.data(),
                  static_cast<int>(error_msg.size()), error_msg.data());
    }
}

// =============================================================================
// Order Response Parsing
// =============================================================================

void OkxWsOutput::parse_order_response(ondemand::object& doc) {
    std::string_view request_id = sj::od_get_string(doc.find_field_unordered("id"));
    if (request_id.empty()) return;

    uint64_t seq = 0;
    if (!fast_parse::parse_uint64(request_id, seq)) return;

    PendingOrder pending;
    if (!get_pending(seq, pending)) return;

    adapter::OrderResult result{};
    result.ts_local = tsc_cycles();

    // Calculate latency using WsOutputBase helper
    add_latency(tsc_to_ns_fast(result.ts_local - pending.submit_time_ns));

    std::string_view code = sj::od_get_string(doc.find_field_unordered("code"));
    if (code == "0") {
        result.success = true;
        result.venue_id = venue_id();

        auto data_field = doc.find_field_unordered("data");
        if (!data_field.error()) {
            ondemand::array data_arr;
            if (!data_field.get_array().get(data_arr)) {
                for (auto item : data_arr) {
                    ondemand::object item_obj;
                    if (item.get_object().get(item_obj)) continue;
                    std::string_view ord_id = sj::od_get_string(item_obj.find_field_unordered("ordId"));
                    if (!ord_id.empty()) {
                        adapter::OrderResult::copy_str(ord_id.data(), result.order_id, sizeof(result.order_id));
                    }
                    std::string_view cl_id = sj::od_get_string(item_obj.find_field_unordered("clOrdId"));
                    if (!cl_id.empty()) {
                        adapter::OrderResult::copy_str(cl_id.data(), result.client_order_id, sizeof(result.client_order_id));
                    }
                    break;
                }
            }
        }

        adapter::OrderResult::copy_str(pending.symbol, result.symbol, sizeof(result.symbol));
        int8_t side = (std::strcmp(pending.side, "buy") == 0) ? 1 : -1;

        // Publish to order bus
        order_bus::okx::publish_ack(result.client_order_id, result.order_id,
                                     result.symbol, side);

    } else {
        result.success = false;
        on_reject();  // WsOutputBase stats

        std::string_view error_msg = sj::od_get_string(doc.find_field_unordered("msg"));

        int16_t err_code = 0;
        if (!code.empty()) {
            err_code = static_cast<int16_t>(std::strtol(code.data(), nullptr, 10));
        }
        result.error_code = err_code;

        int8_t side = (std::strcmp(pending.side, "buy") == 0) ? 1 : -1;
        order_bus::okx::publish_reject(pending.request_id, err_code,
                                        pending.symbol,
                                        side);
    }

    if (pending.callback) {
        pending.callback(result);
    }
}

// =============================================================================
// Orders Channel Push (Execution Reports / Fills)
// See: https://www.okx.com/docs-v5/en/#order-book-trading-trade-ws-order-channel
// =============================================================================

void OkxWsOutput::parse_orders_push(ondemand::object& doc) {
    auto data_field = doc.find_field_unordered("data");
    if (data_field.error()) return;
    ondemand::array data_arr;
    if (data_field.get_array().get(data_arr)) return;

    for (auto order : data_arr) {
        ondemand::object order_obj;
        if (order.get_object().get(order_obj)) continue;
        std::string_view state, inst_id, ord_id, cl_ord_id, side_sv;
        double fill_px = 0.0, fill_sz = 0.0, acc_fill_sz = 0.0, fee = 0.0;

        state = sj::od_get_string(order_obj.find_field_unordered("state"));
        inst_id = sj::od_get_string(order_obj.find_field_unordered("instId"));
        ord_id = sj::od_get_string(order_obj.find_field_unordered("ordId"));
        cl_ord_id = sj::od_get_string(order_obj.find_field_unordered("clOrdId"));
        side_sv = sj::od_get_string(order_obj.find_field_unordered("side"));

        // Parse numeric fields (come as strings)
        std::string_view sv;
        sv = sj::od_get_string(order_obj.find_field_unordered("fillPx"));
        if (!sv.empty()) fast_parse::parse_double(sv, fill_px);
        sv = sj::od_get_string(order_obj.find_field_unordered("fillSz"));
        if (!sv.empty()) fast_parse::parse_double(sv, fill_sz);
        sv = sj::od_get_string(order_obj.find_field_unordered("accFillSz"));
        if (!sv.empty()) fast_parse::parse_double(sv, acc_fill_sz);
        sv = sj::od_get_string(order_obj.find_field_unordered("fee"));
        if (!sv.empty()) fast_parse::parse_double(sv, fee);

        int8_t side = (side_sv == "buy") ? 1 : -1;

        // Only publish fills for partially_filled or filled states
        if ((state == "partially_filled" || state == "filled") && fill_sz > 0.0) {
            order_bus::okx::publish_fill(
                std::string(cl_ord_id).c_str(),
                std::string(ord_id).c_str(),
                std::string(inst_id).c_str(),
                side,
                fill_sz,
                fill_px,
                std::abs(fee)  // fee is negative in OKX
            );

            log_event("okx_out", "fill", "sym=%.*s qty=%.8f px=%.8f state=%.*s",
                      static_cast<int>(inst_id.size()), inst_id.data(),
                      fill_sz, fill_px,
                      static_cast<int>(state.size()), state.data());
        }
    }
}

}  // namespace ws
