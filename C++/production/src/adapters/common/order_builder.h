#pragma once
/**
 * order_builder.h - Zero-Allocation Order Message Builders
 *
 * Provides fast order JSON construction for all venues without heap allocation.
 * Uses thread-local buffers with snprintf for maximum performance.
 *
 * Each venue has a specialized builder that produces the exact JSON format
 * required by that exchange's WebSocket API.
 *
 * Performance: ~100-200ns per order vs ~1-2μs with nlohmann/json
 */

#include <cstdint>
#include <cstdio>
#include <cstring>
#include <string_view>
#include "parsing/fast_format.h"
#include "core/config/params.h"

namespace order_build {

// Thread-local order buffer (1KB should be plenty for any order message)
constexpr size_t ORDER_BUFFER_SIZE = params::buffers::ORDER_BUFFER_SIZE;

struct OrderBuffer {
    char data[ORDER_BUFFER_SIZE];
    size_t len = 0;
};

inline OrderBuffer& get_buffer() {
    thread_local OrderBuffer buf;
    return buf;
}

// =============================================================================
// BINANCE WebSocket API Order Builder
// Format: {"id":"req_id","method":"order.place","params":{...}}
// =============================================================================

namespace binance {

// Build market order request with client order ID for crash recovery & deduplication
[[nodiscard]] inline std::string_view market_order(
    std::string_view req_id,
    std::string_view symbol,
    std::string_view side,     // "BUY" or "SELL"
    std::string_view qty,
    std::string_view api_key,
    std::string_view client_order_id,  // For tracking, crash recovery, deduplication
    uint64_t timestamp,
    std::string_view signature
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"id":"%.*s","method":"order.place","params":{"symbol":"%.*s","side":"%.*s","type":"MARKET","quantity":"%.*s","newClientOrderId":"%.*s","apiKey":"%.*s","timestamp":%llu,"signature":"%.*s"}})",
        (int)req_id.size(), req_id.data(),
        (int)symbol.size(), symbol.data(),
        (int)side.size(), side.data(),
        (int)qty.size(), qty.data(),
        (int)client_order_id.size(), client_order_id.data(),
        (int)api_key.size(), api_key.data(),
        (unsigned long long)timestamp,
        (int)signature.size(), signature.data()
    );
    return {buf.data, buf.len};
}

// Build limit order request with client order ID
[[nodiscard]] inline std::string_view limit_order(
    std::string_view req_id,
    std::string_view symbol,
    std::string_view side,
    std::string_view qty,
    std::string_view price,
    std::string_view time_in_force, // "GTC", "IOC", "FOK"
    std::string_view api_key,
    std::string_view client_order_id,
    uint64_t timestamp,
    std::string_view signature
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"id":"%.*s","method":"order.place","params":{"symbol":"%.*s","side":"%.*s","type":"LIMIT","quantity":"%.*s","price":"%.*s","timeInForce":"%.*s","newClientOrderId":"%.*s","apiKey":"%.*s","timestamp":%llu,"signature":"%.*s"}})",
        (int)req_id.size(), req_id.data(),
        (int)symbol.size(), symbol.data(),
        (int)side.size(), side.data(),
        (int)qty.size(), qty.data(),
        (int)price.size(), price.data(),
        (int)time_in_force.size(), time_in_force.data(),
        (int)client_order_id.size(), client_order_id.data(),
        (int)api_key.size(), api_key.data(),
        (unsigned long long)timestamp,
        (int)signature.size(), signature.data()
    );
    return {buf.data, buf.len};
}

// Build signature prehash string for HMAC-SHA256
// Format: apiKey=...&newClientOrderId=...&quantity=...&side=...&symbol=...&timestamp=...&type=MARKET
// NOTE: Parameters MUST be in alphabetical order for Binance signature
[[nodiscard]] inline std::string_view market_order_prehash(
    char* buffer, size_t buffer_size,
    std::string_view api_key,
    std::string_view client_order_id,
    std::string_view qty,
    std::string_view side,
    std::string_view symbol,
    uint64_t timestamp
) {
    int len = snprintf(buffer, buffer_size,
        "apiKey=%.*s&newClientOrderId=%.*s&quantity=%.*s&side=%.*s&symbol=%.*s&timestamp=%llu&type=MARKET",
        (int)api_key.size(), api_key.data(),
        (int)client_order_id.size(), client_order_id.data(),
        (int)qty.size(), qty.data(),
        (int)side.size(), side.data(),
        (int)symbol.size(), symbol.data(),
        (unsigned long long)timestamp
    );
    return {buffer, static_cast<size_t>(len)};
}

// Build signature prehash string for LIMIT orders
// Format: apiKey=...&newClientOrderId=...&price=...&quantity=...&side=...&symbol=...&timeInForce=...&timestamp=...&type=LIMIT
[[nodiscard]] inline std::string_view limit_order_prehash(
    char* buffer, size_t buffer_size,
    std::string_view api_key,
    std::string_view client_order_id,
    std::string_view price,
    std::string_view qty,
    std::string_view side,
    std::string_view symbol,
    std::string_view time_in_force,
    uint64_t timestamp
) {
    int len = snprintf(buffer, buffer_size,
        "apiKey=%.*s&newClientOrderId=%.*s&price=%.*s&quantity=%.*s&side=%.*s&symbol=%.*s&timeInForce=%.*s&timestamp=%llu&type=LIMIT",
        (int)api_key.size(), api_key.data(),
        (int)client_order_id.size(), client_order_id.data(),
        (int)price.size(), price.data(),
        (int)qty.size(), qty.data(),
        (int)side.size(), side.data(),
        (int)symbol.size(), symbol.data(),
        (int)time_in_force.size(), time_in_force.data(),
        (unsigned long long)timestamp
    );
    return {buffer, static_cast<size_t>(len)};
}

} // namespace binance

// =============================================================================
// BYBIT WebSocket API Order Builder
// Format: {"reqId":"...","header":{...},"op":"order.create","args":[{...}]}
// =============================================================================

namespace bybit {

[[nodiscard]] inline std::string_view market_order(
    std::string_view req_id,
    std::string_view symbol,
    std::string_view side,     // "Buy" or "Sell"
    std::string_view qty,
    uint64_t timestamp
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"reqId":"%.*s","header":{"X-BAPI-TIMESTAMP":"%llu","X-BAPI-RECV-WINDOW":"%d"},"op":"order.create","args":[{"category":"spot","symbol":"%.*s","side":"%.*s","orderType":"Market","qty":"%.*s"}]})",
        (int)req_id.size(), req_id.data(),
        (unsigned long long)timestamp,
        params::venues::bybit::RECV_WINDOW_MS,
        (int)symbol.size(), symbol.data(),
        (int)side.size(), side.data(),
        (int)qty.size(), qty.data()
    );
    return {buf.data, buf.len};
}

[[nodiscard]] inline std::string_view limit_order(
    std::string_view req_id,
    std::string_view symbol,
    std::string_view side,
    std::string_view qty,
    std::string_view price,
    std::string_view time_in_force,
    uint64_t timestamp
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"reqId":"%.*s","header":{"X-BAPI-TIMESTAMP":"%llu","X-BAPI-RECV-WINDOW":"%d"},"op":"order.create","args":[{"category":"spot","symbol":"%.*s","side":"%.*s","orderType":"Limit","qty":"%.*s","price":"%.*s","timeInForce":"%.*s"}]})",
        (int)req_id.size(), req_id.data(),
        (unsigned long long)timestamp,
        params::venues::bybit::RECV_WINDOW_MS,
        (int)symbol.size(), symbol.data(),
        (int)side.size(), side.data(),
        (int)qty.size(), qty.data(),
        (int)price.size(), price.data(),
        (int)time_in_force.size(), time_in_force.data()
    );
    return {buf.data, buf.len};
}

[[nodiscard]] inline std::string_view cancel_order(
    std::string_view req_id,
    std::string_view symbol,
    std::string_view order_id,
    uint64_t timestamp
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"reqId":"%.*s","header":{"X-BAPI-TIMESTAMP":"%llu","X-BAPI-RECV-WINDOW":"%d"},"op":"order.cancel","args":[{"category":"spot","symbol":"%.*s","orderId":"%.*s"}]})",
        (int)req_id.size(), req_id.data(),
        (unsigned long long)timestamp,
        params::venues::bybit::RECV_WINDOW_MS,
        (int)symbol.size(), symbol.data(),
        (int)order_id.size(), order_id.data()
    );
    return {buf.data, buf.len};
}

} // namespace bybit

// =============================================================================
// OKX WebSocket API Order Builder
// Format: {"id":"...","op":"order","args":[{...}]}
// =============================================================================

namespace okx {

[[nodiscard]] inline std::string_view market_order(
    std::string_view req_id,
    std::string_view inst_id,
    std::string_view side,     // "buy" or "sell"
    std::string_view qty
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"id":"%.*s","op":"order","args":[{"instId":"%.*s","tdMode":"cash","side":"%.*s","ordType":"market","sz":"%.*s"}]})",
        (int)req_id.size(), req_id.data(),
        (int)inst_id.size(), inst_id.data(),
        (int)side.size(), side.data(),
        (int)qty.size(), qty.data()
    );
    return {buf.data, buf.len};
}

[[nodiscard]] inline std::string_view limit_order(
    std::string_view req_id,
    std::string_view inst_id,
    std::string_view side,
    std::string_view qty,
    std::string_view price,
    std::string_view ord_type  // "limit", "ioc", "fok"
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"id":"%.*s","op":"order","args":[{"instId":"%.*s","tdMode":"cash","side":"%.*s","ordType":"%.*s","sz":"%.*s","px":"%.*s"}]})",
        (int)req_id.size(), req_id.data(),
        (int)inst_id.size(), inst_id.data(),
        (int)side.size(), side.data(),
        (int)ord_type.size(), ord_type.data(),
        (int)qty.size(), qty.data(),
        (int)price.size(), price.data()
    );
    return {buf.data, buf.len};
}

[[nodiscard]] inline std::string_view cancel_order(
    std::string_view req_id,
    std::string_view inst_id,
    std::string_view order_id
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"id":"%.*s","op":"cancel-order","args":[{"instId":"%.*s","ordId":"%.*s"}]})",
        (int)req_id.size(), req_id.data(),
        (int)inst_id.size(), inst_id.data(),
        (int)order_id.size(), order_id.data()
    );
    return {buf.data, buf.len};
}

} // namespace okx

// =============================================================================
// KRAKEN WebSocket v2 API Order Builder
// Format: {"method":"add_order","params":{...},"req_id":123}
// =============================================================================

namespace kraken {

[[nodiscard]] inline std::string_view ioc_order(
    uint64_t req_id,
    std::string_view symbol,
    std::string_view side,     // "buy" or "sell"
    std::string_view qty,
    std::string_view price,
    std::string_view token
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"method":"add_order","params":{"order_type":"limit","side":"%.*s","order_qty":"%.*s","symbol":"%.*s","token":"%.*s","limit_price":"%.*s","time_in_force":"ioc"},"req_id":%llu})",
        (int)side.size(), side.data(),
        (int)qty.size(), qty.data(),
        (int)symbol.size(), symbol.data(),
        (int)token.size(), token.data(),
        (int)price.size(), price.data(),
        (unsigned long long)req_id
    );
    return {buf.data, buf.len};
}

[[nodiscard]] inline std::string_view limit_order(
    uint64_t req_id,
    std::string_view symbol,
    std::string_view side,
    std::string_view qty,
    std::string_view price,
    std::string_view time_in_force,
    std::string_view token
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"method":"add_order","params":{"order_type":"limit","side":"%.*s","order_qty":"%.*s","symbol":"%.*s","token":"%.*s","limit_price":"%.*s","time_in_force":"%.*s"},"req_id":%llu})",
        (int)side.size(), side.data(),
        (int)qty.size(), qty.data(),
        (int)symbol.size(), symbol.data(),
        (int)token.size(), token.data(),
        (int)price.size(), price.data(),
        (int)time_in_force.size(), time_in_force.data(),
        (unsigned long long)req_id
    );
    return {buf.data, buf.len};
}

[[nodiscard]] inline std::string_view cancel_after(
    uint64_t req_id,
    int timeout_sec,
    std::string_view token
) {
    auto& buf = get_buffer();
    buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
        R"({"method":"cancel_after","params":{"timeout":%d,"token":"%.*s"},"req_id":%llu})",
        timeout_sec,
        (int)token.size(), token.data(),
        (unsigned long long)req_id
    );
    return {buf.data, buf.len};
}

} // namespace kraken

// =============================================================================
// GATEIO WebSocket API Order Builder (if needed)
// =============================================================================

namespace gateio {

[[nodiscard]] inline std::string_view spot_order(
    std::string_view req_id,
    std::string_view currency_pair,
    std::string_view side,     // "buy" or "sell"
    std::string_view amount,
    std::string_view type,     // "market" or "limit"
    std::string_view price,    // empty for market orders
    std::string_view time_in_force,
    uint64_t timestamp
) {
    auto& buf = get_buffer();
    if (price.empty()) {
        // Market order (no price)
        buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
            R"({"time":%llu,"channel":"spot.order_place","event":"api","payload":{"req_id":"%.*s","req_param":{"currency_pair":"%.*s","side":"%.*s","amount":"%.*s","type":"%.*s"}}})",
            (unsigned long long)timestamp,
            (int)req_id.size(), req_id.data(),
            (int)currency_pair.size(), currency_pair.data(),
            (int)side.size(), side.data(),
            (int)amount.size(), amount.data(),
            (int)type.size(), type.data()
        );
    } else {
        // Limit order (with price)
        buf.len = snprintf(buf.data, ORDER_BUFFER_SIZE,
            R"({"time":%llu,"channel":"spot.order_place","event":"api","payload":{"req_id":"%.*s","req_param":{"currency_pair":"%.*s","side":"%.*s","amount":"%.*s","type":"%.*s","price":"%.*s","time_in_force":"%.*s"}}})",
            (unsigned long long)timestamp,
            (int)req_id.size(), req_id.data(),
            (int)currency_pair.size(), currency_pair.data(),
            (int)side.size(), side.data(),
            (int)amount.size(), amount.data(),
            (int)type.size(), type.data(),
            (int)price.size(), price.data(),
            (int)time_in_force.size(), time_in_force.data()
        );
    }
    return {buf.data, buf.len};
}

} // namespace gateio

} // namespace order_build
