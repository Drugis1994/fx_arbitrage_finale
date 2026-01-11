#pragma once
/**
 * kraken_ws_protocol.h - Kraken WS v2 protocol constants, enums, and helpers
 */

#include <cstdint>
#include <string_view>

#include "adapters/common/utilities/nonce_utils.h"
#include "core/config/params.h"
#include "kraken_constants.h"

namespace adapter::kraken::ws {

// -----------------------------------------------------------------------------
// Protocol constants (see kraken_constants.h)
// -----------------------------------------------------------------------------

// -----------------------------------------------------------------------------
// Order correlation
// -----------------------------------------------------------------------------
struct ClientOrderId {
    static constexpr size_t kLen = params::buffers::CLIENT_ORDER_ID_LEN;
    char value[kLen + 1]{};

    void generate() {
        adapter::generate_client_order_id(value);
    }

    [[nodiscard]] std::string_view view() const {
        return std::string_view(value, kLen);
    }
};

struct OrderCorrelation {
    uint64_t req_id{0};
    ClientOrderId client_id{};

    void init(uint64_t id) {
        req_id = id;
        client_id.generate();
    }
};

// -----------------------------------------------------------------------------
// Enums + parsing helpers
// -----------------------------------------------------------------------------
enum class Channel : uint8_t {
    Unknown = 0,
    Ticker,
    Trade,
    Book,
    Spread,
    Executions,
    Balances,
    Heartbeat
};

enum class Method : uint8_t {
    Unknown = 0,
    AddOrder,
    CancelAll,
    CancelAllOrdersAfter,
    Subscribe,
    Unsubscribe
};

enum class ReconcileError : uint8_t {
    None = 0,
    TokenFetchFailed,
    WsConnectFailed,
    SubscribeFailed,
    SnapshotParseFailed,
    SnapshotNotSupported,
    TimeoutWaitingSnapshot
};

[[nodiscard]] inline const char* reconcile_error_name(ReconcileError err) noexcept {
    switch (err) {
        case ReconcileError::TokenFetchFailed:     return "token_fetch_failed";
        case ReconcileError::WsConnectFailed:      return "ws_connect_failed";
        case ReconcileError::SubscribeFailed:      return "subscribe_failed";
        case ReconcileError::SnapshotParseFailed:  return "snapshot_parse_failed";
        case ReconcileError::SnapshotNotSupported: return "snapshot_not_supported_in_mode";
        case ReconcileError::TimeoutWaitingSnapshot:return "timeout_waiting_for_snapshot";
        case ReconcileError::None:                 return "none";
        default:                                   return "unknown";
    }
}

[[nodiscard]] inline Channel parse_channel(std::string_view sv) noexcept {
    if (sv.empty()) return Channel::Unknown;
    switch (sv[0]) {
        case 't':
            if (sv == kraken::kWsChannelTicker) return Channel::Ticker;
            return sv == kraken::kWsChannelTrades || sv == kraken::kWsChannelTrade
                ? Channel::Trade
                : Channel::Unknown;
        case 'b':
            return sv == kraken::kWsChannelBook ? Channel::Book : Channel::Balances;
        case 's':
            return sv == kraken::kWsChannelSpread ? Channel::Spread : Channel::Unknown;
        case 'e':
            return sv == kraken::kWsChannelExecutions ? Channel::Executions : Channel::Unknown;
        case 'h':
            return sv == kraken::kWsChannelHeartbeat ? Channel::Heartbeat : Channel::Unknown;
        default:
            return Channel::Unknown;
    }
}

[[nodiscard]] inline Method parse_method(std::string_view sv) noexcept {
    if (sv.empty()) return Method::Unknown;
    switch (sv[0]) {
        case 'a': return sv == kraken::kWsMethodAddOrder ? Method::AddOrder : Method::Unknown;
        case 'c':
            if (sv == kraken::kWsMethodCancelAllOrdersAfter) return Method::CancelAllOrdersAfter;
            return sv == kraken::kWsMethodCancelAll ? Method::CancelAll : Method::Unknown;
        case 's': return sv == kraken::kWsMethodSubscribe ? Method::Subscribe : Method::Unknown;
        case 'u': return sv == kraken::kWsMethodUnsubscribe ? Method::Unsubscribe : Method::Unknown;
        default:  return Method::Unknown;
    }
}

enum class ExecType : uint8_t {
    Unknown = 0,
    PendingNew,
    New,
    Trade,
    Filled,
    IcebergRefill,
    Canceled,
    Expired,
    Restated,
    Status
};

[[nodiscard]] inline ExecType parse_exec_type(std::string_view sv) noexcept {
    if (sv.empty()) return ExecType::Unknown;
    switch (sv[0]) {
        case 'p': return sv == "pending_new" ? ExecType::PendingNew : ExecType::Unknown;
        case 'n': return sv == "new" ? ExecType::New : ExecType::Unknown;
        case 't': return sv == kraken::kExecTypeTrade ? ExecType::Trade : ExecType::Unknown;
        case 'f': return sv == "filled" ? ExecType::Filled : ExecType::Unknown;
        case 'i': return sv == "iceberg_refill" ? ExecType::IcebergRefill : ExecType::Unknown;
        case 'c': return sv == "canceled" ? ExecType::Canceled : ExecType::Unknown;
        case 'e': return sv == "expired" ? ExecType::Expired : ExecType::Unknown;
        case 'r': return sv == "restated" ? ExecType::Restated : ExecType::Unknown;
        case 's': return sv == "status" ? ExecType::Status : ExecType::Unknown;
        default:  return ExecType::Unknown;
    }
}

enum class OrderStatus : uint8_t {
    Unknown = 0,
    PendingNew,
    New,
    PartiallyFilled,
    Filled,
    Canceled,
    Expired
};

[[nodiscard]] inline OrderStatus parse_order_status(std::string_view sv) noexcept {
    if (sv.empty()) return OrderStatus::Unknown;
    switch (sv[0]) {
        case 'p':
            if (sv == "pending_new") return OrderStatus::PendingNew;
            if (sv == "partially_filled") return OrderStatus::PartiallyFilled;
            return OrderStatus::Unknown;
        case 'n': return sv == "new" ? OrderStatus::New : OrderStatus::Unknown;
        case 'f': return sv == "filled" ? OrderStatus::Filled : OrderStatus::Unknown;
        case 'c': return sv == "canceled" ? OrderStatus::Canceled : OrderStatus::Unknown;
        case 'e': return sv == "expired" ? OrderStatus::Expired : OrderStatus::Unknown;
        default:  return OrderStatus::Unknown;
    }
}

[[nodiscard]] inline int8_t parse_side(std::string_view side) noexcept {
    if (side.empty()) return 0;
    const char c = side[0];
    if (c == 'b' || c == 'B') return 1;
    if (c == 's' || c == 'S') return -1;
    return 0;
}

} // namespace adapter::kraken::ws
