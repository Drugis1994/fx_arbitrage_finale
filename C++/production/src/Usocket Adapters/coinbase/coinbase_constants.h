#pragma once

namespace adapter {
namespace coinbase {

// Base endpoints (Advanced Trade / CDP).
constexpr const char* kRestBaseUrl = "https://api.coinbase.com";
// Public REST base (Exchange/Pro) used for unauthenticated metadata fallback.
constexpr const char* kRestPublicBaseUrl = "https://api.exchange.coinbase.com";
constexpr const char* kWsBaseUrl = "wss://advanced-trade-ws.coinbase.com";
constexpr const char* kWsUserBaseUrl = "wss://advanced-trade-ws-user.coinbase.com";

// REST paths.
constexpr const char* kPathProducts = "/api/v3/brokerage/products";
constexpr const char* kPathProductsPublic = "/products";
constexpr const char* kPathAccounts = "/api/v3/brokerage/accounts";
constexpr const char* kPathOrders = "/api/v3/brokerage/orders";
constexpr const char* kPathOrdersBatchCancel = "/api/v3/brokerage/orders/batch_cancel";
constexpr const char* kPathOrdersHistoricalBatch =
    "/api/v3/brokerage/orders/historical/batch";
constexpr const char* kPathTransactionSummary = "/api/v3/brokerage/transaction_summary";
constexpr const char* kPathTime = "/api/v3/brokerage/time";

// WebSocket channels.
constexpr const char* kChannelHeartbeats = "heartbeats";
constexpr const char* kChannelTicker = "ticker";
constexpr const char* kChannelMarketTrades = "market_trades";
// Subscribe with "level2"; server payloads use channel="l2_data".
constexpr const char* kChannelLevel2 = "level2";
constexpr const char* kChannelL2Data = "l2_data";
constexpr const char* kChannelUser = "user";
constexpr const char* kChannelSubscriptions = "subscriptions";

// WebSocket message types.
constexpr const char* kTypeSubscribe = "subscribe";
constexpr const char* kTypeUnsubscribe = "unsubscribe";
constexpr const char* kTypeSubscriptions = "subscriptions";
constexpr const char* kTypeError = "error";
constexpr const char* kTypeSnapshot = "snapshot";

// Common JSON fields.
constexpr const char* kFieldType = "type";
constexpr const char* kFieldChannel = "channel";
constexpr const char* kFieldProductIds = "product_ids";
constexpr const char* kFieldJwt = "jwt";
constexpr const char* kFieldSequenceNum = "sequence_num";
constexpr const char* kFieldEvents = "events";
constexpr const char* kFieldOrders = "orders";
constexpr const char* kFieldStatus = "status";
constexpr const char* kFieldMessage = "message";
constexpr const char* kFieldReason = "reason";

} // namespace coinbase
} // namespace adapter
