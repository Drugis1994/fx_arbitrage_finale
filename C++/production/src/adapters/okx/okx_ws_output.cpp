/**
 * okx_ws_output.cpp - OKX Order Execution WebSocket Implementation
 *
 * Only implements venue-specific order/auth logic.
 * All pending order tracking and stats are in WsOutputBase.
 */

#include "okx_ws_output.h"
#include "parsing/fast_parser.h"
#include "utils/timer.h"

#include <ctime>
#include <cstdio>

using namespace simdjson;

namespace ws {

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
    ws_->set_compression_enabled(true);  // OKX supports permessage-deflate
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

    std::string client_id = generate_request_id();

    // Store pending order using WsOutputBase method
    PendingOrder pending;
    pending.request_id = client_id;
    pending.symbol = symbol;
    pending.side = side;
    pending.callback = std::move(cb);
    pending.submit_time_ns = tsc_cycles();
    add_pending(client_id, std::move(pending));

    const uint64_t exp_time_ms = timer::wall_ms() + static_cast<uint64_t>(okx_config_.order_expire_ms);

    // OKX order format - expTime at TOP LEVEL per OKX docs (not inside args!)
    // See: https://www.okx.com/docs-v5/en/#order-book-trading-trade-ws-place-order
    char buf[params::buffers::WS_OUTPUT_BUFFER_SIZE];
    int len = snprintf(buf, sizeof(buf),
        R"({"id":"%s","op":"order","expTime":"%llu","args":[{"instId":"%s","tdMode":"cash","side":"%s","ordType":"market","sz":"%.*f","clOrdId":"%s"}]})",
        client_id.c_str(), (unsigned long long)exp_time_ms,
        symbol, side, params::buffers::DEFAULT_QTY_PRECISION, qty, client_id.c_str());

    ws_->send(std::string(buf, len));
    return client_id;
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

    std::string client_id = generate_request_id();

    PendingOrder pending;
    pending.request_id = client_id;
    pending.symbol = symbol;
    pending.side = side;
    pending.callback = std::move(cb);
    pending.submit_time_ns = tsc_cycles();
    add_pending(client_id, std::move(pending));

    // Map TIF to OKX ordType
    const char* ord_type = "limit";
    if (strcmp(tif, "IOC") == 0) ord_type = "ioc";
    else if (strcmp(tif, "FOK") == 0) ord_type = "fok";

    const uint64_t exp_time_ms = timer::wall_ms() + static_cast<uint64_t>(okx_config_.order_expire_ms);

    // expTime at TOP LEVEL per OKX docs (not inside args!)
    char buf[params::buffers::WS_OUTPUT_BUFFER_SIZE];
    int len = snprintf(buf, sizeof(buf),
        R"({"id":"%s","op":"order","expTime":"%llu","args":[{"instId":"%s","tdMode":"cash","side":"%s","ordType":"%s","sz":"%.*f","px":"%.*f","clOrdId":"%s"}]})",
        client_id.c_str(), (unsigned long long)exp_time_ms,
        symbol, side, ord_type,
        params::buffers::DEFAULT_QTY_PRECISION, qty,
        params::buffers::DEFAULT_PRICE_PRECISION, price, client_id.c_str());

    ws_->send(std::string(buf, len));
    return client_id;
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

    std::string client_id = generate_request_id();

    PendingOrder pending;
    pending.request_id = client_id;
    pending.symbol = symbol;
    pending.callback = std::move(cb);
    pending.submit_time_ns = tsc_cycles();
    add_pending(client_id, std::move(pending));

    // Fast snprintf
    char buf[params::buffers::WS_OUTPUT_BUFFER_MEDIUM];
    int len = snprintf(buf, sizeof(buf),
        R"({"id":"%s","op":"cancel-order","args":[{"instId":"%s","ordId":"%s"}]})",
        client_id.c_str(), symbol, order_id);

    ws_->send(std::string(buf, len));
    return client_id;
}

// =============================================================================
// Required: parse_response_impl
// =============================================================================

void OkxWsOutput::parse_response_impl(std::string_view msg) {
    // Called from handle_message after basic parsing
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

    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    dom::element doc;
    if (parser.parse(buf, msg.size()).get(doc)) return;

    // Check for login response
    std::string_view event;
    if (!doc["event"].get_string().get(event)) {
        if (event == "login") {
            on_login_response(doc);
            return;
        }
        if (event == "error") {
            std::string_view code, error_msg;
            (void)doc["code"].get_string().get(code);
            (void)doc["msg"].get_string().get(error_msg);
            log_event("okx_out", "error", "code=%.*s msg=%.*s",
                      static_cast<int>(code.size()), code.data(),
                      static_cast<int>(error_msg.size()), error_msg.data());
            return;
        }
    }

    // Check for order response
    std::string_view op;
    if (!doc["op"].get_string().get(op)) {
        if (op == "order" || op == "cancel-order") {
            parse_order_response(doc);
        }
        return;
    }

    // Check for orders channel push (execution reports)
    // Format: {"arg":{"channel":"orders","instType":"SPOT"},"data":[{...}]}
    auto arg = doc["arg"];
    if (!arg.error()) {
        std::string_view channel;
        if (!arg["channel"].get_string().get(channel) && channel == "orders") {
            parse_orders_push(doc);
        }
    }
}

// =============================================================================
// Authentication
// =============================================================================

std::string OkxWsOutput::build_login_payload() {
    auto now = std::time(nullptr);
    char ts_buf[params::buffers::TIMESTAMP_BUFFER_SIZE];
    int ts_len = snprintf(ts_buf, sizeof(ts_buf), "%lld", (long long)now);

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

void OkxWsOutput::on_login_response(dom::element& doc) {
    std::string_view code;
    if (!doc["code"].get_string().get(code) && code == "0") {
        authenticated_.store(true, std::memory_order_relaxed);
        log_event("okx_out", "authenticated", "ready for orders");

        // Subscribe to orders channel for fill notifications
        // See: https://www.okx.com/docs-v5/en/#order-book-trading-trade-ws-order-channel
        const char* sub_msg = R"({"op":"subscribe","args":[{"channel":"orders","instType":"SPOT"}]})";
        ws_->send(sub_msg);
        log_event("okx_out", "subscribe", "orders channel (SPOT)");

        order_bus::okx::publish_reconnect();
        emit_connect(true);  // WsOutputBase method
    } else {
        std::string_view error_msg;
        (void)doc["msg"].get_string().get(error_msg);
        log_event("okx_out", "login_failed", "code=%.*s msg=%.*s",
                  static_cast<int>(code.size()), code.data(),
                  static_cast<int>(error_msg.size()), error_msg.data());
    }
}

// =============================================================================
// Order Response Parsing
// =============================================================================

void OkxWsOutput::parse_order_response(dom::element& doc) {
    std::string_view request_id;
    if (doc["id"].get_string().get(request_id)) return;

    // Get pending order using WsOutputBase method
    PendingOrder pending;
    if (!get_pending(std::string(request_id), pending)) return;

    adapter::OrderResult result{};
    result.ts_local = tsc_cycles();

    // Calculate latency using WsOutputBase helper
    add_latency(tsc_to_ns_fast(result.ts_local - pending.submit_time_ns));

    std::string_view code;
    if (!doc["code"].get_string().get(code) && code == "0") {
        result.success = true;
        result.venue_id = venue_id();

        auto data = doc["data"];
        if (!data.error() && data.is_array()) {
            for (auto item : data.get_array().value()) {
                std::string_view sv;
                if (!item["ordId"].get_string().get(sv)) {
                    adapter::OrderResult::copy_str(sv.data(), result.order_id, sizeof(result.order_id));
                }
                if (!item["clOrdId"].get_string().get(sv)) {
                    adapter::OrderResult::copy_str(sv.data(), result.client_order_id, sizeof(result.client_order_id));
                }
                break;
            }
        }

        adapter::OrderResult::copy_str(pending.symbol.c_str(), result.symbol, sizeof(result.symbol));
        int8_t side = (pending.side == "buy") ? 1 : -1;

        // Publish to order bus
        order_bus::okx::publish_ack(result.client_order_id, result.order_id,
                                     result.symbol, side);

    } else {
        result.success = false;
        on_reject();  // WsOutputBase stats

        std::string_view error_msg;
        (void)doc["msg"].get_string().get(error_msg);

        int16_t err_code = 0;
        if (!code.empty()) {
            err_code = static_cast<int16_t>(std::strtol(code.data(), nullptr, 10));
        }
        result.error_code = err_code;

        order_bus::okx::publish_reject(pending.request_id.c_str(), err_code,
                                        pending.symbol.c_str(),
                                        (pending.side == "buy") ? 1 : -1);
    }

    if (pending.callback) {
        pending.callback(result);
    }
}

// =============================================================================
// Orders Channel Push (Execution Reports / Fills)
// See: https://www.okx.com/docs-v5/en/#order-book-trading-trade-ws-order-channel
// =============================================================================

void OkxWsOutput::parse_orders_push(dom::element& doc) {
    auto data = doc["data"];
    if (data.error()) return;

    for (dom::element order : data.get_array().value()) {
        std::string_view state, inst_id, ord_id, cl_ord_id, side_sv;
        double fill_px = 0.0, fill_sz = 0.0, acc_fill_sz = 0.0, fee = 0.0;

        (void)order["state"].get_string().get(state);
        (void)order["instId"].get_string().get(inst_id);
        (void)order["ordId"].get_string().get(ord_id);
        (void)order["clOrdId"].get_string().get(cl_ord_id);
        (void)order["side"].get_string().get(side_sv);

        // Parse numeric fields (come as strings)
        std::string_view sv;
        if (!order["fillPx"].get_string().get(sv) && !sv.empty()) {
            fast_parse::parse_double(sv, fill_px);
        }
        if (!order["fillSz"].get_string().get(sv) && !sv.empty()) {
            fast_parse::parse_double(sv, fill_sz);
        }
        if (!order["accFillSz"].get_string().get(sv) && !sv.empty()) {
            fast_parse::parse_double(sv, acc_fill_sz);
        }
        if (!order["fee"].get_string().get(sv) && !sv.empty()) {
            fast_parse::parse_double(sv, fee);
        }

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
