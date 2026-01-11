#pragma once

#include <string_view>

namespace adapter::kraken {

// WS endpoints (v2).
constexpr const char* kWsPublicV2 = "wss://ws.kraken.com/v2";
constexpr const char* kWsPrivateV2 = "wss://ws-auth.kraken.com/v2";
constexpr const char* kWsPublicV2Beta = "wss://beta-ws.kraken.com/v2";
constexpr const char* kWsPrivateV2Beta = "wss://beta-ws-auth.kraken.com/v2";

// REST base + paths.
constexpr const char* kRestBaseUrl = "https://api.kraken.com";
constexpr const char* kRestPathGetWebSocketsToken = "/0/private/GetWebSocketsToken";

// WS v2 channels.
constexpr const char* kWsChannelBook = "book";
constexpr const char* kWsChannelTrades = "trades";
constexpr const char* kWsChannelTicker = "ticker";
constexpr const char* kWsChannelInstrument = "instrument";
constexpr const char* kWsChannelExecutions = "executions";
constexpr const char* kWsChannelBalances = "balances";
constexpr const char* kWsChannelStatus = "status";
constexpr const char* kWsChannelHeartbeat = "heartbeat";
constexpr const char* kWsChannelPing = "ping";
// WS v1 channels (legacy, for compatibility only).
constexpr const char* kWsChannelTrade = "trade";
constexpr const char* kWsChannelSpread = "spread";

// WS v2 methods.
constexpr const char* kWsMethodSubscribe = "subscribe";
constexpr const char* kWsMethodUnsubscribe = "unsubscribe";
constexpr const char* kWsMethodAddOrder = "add_order";
constexpr const char* kWsMethodAmendOrder = "amend_order";
constexpr const char* kWsMethodCancelOrder = "cancel_order";
constexpr const char* kWsMethodCancelAll = "cancel_all";
constexpr const char* kWsMethodBatchAdd = "batch_add";
constexpr const char* kWsMethodBatchCancel = "batch_cancel";
constexpr const char* kWsMethodEditOrder = "edit_order";
constexpr const char* kWsMethodCancelAllOrdersAfter = "cancel_all_orders_after";
constexpr const char* kWsMethodPing = "ping";
constexpr const char* kWsMethodPong = "pong";

// Order params.
constexpr const char* kOrderTypeLimit = "limit";
constexpr const char* kTimeInForceIoc = "ioc";

// Execution types (used in user stream parsing).
constexpr const char* kExecTypeTrade = "trade";

// JSON fields used across Kraken modules.
constexpr const char* kJsonFieldMethod = "method";
constexpr const char* kJsonFieldParams = "params";
constexpr const char* kJsonFieldChannel = "channel";
constexpr const char* kJsonFieldType = "type";
constexpr const char* kJsonFieldData = "data";
constexpr const char* kJsonFieldSymbol = "symbol";
constexpr const char* kJsonFieldBids = "bids";
constexpr const char* kJsonFieldAsks = "asks";
constexpr const char* kJsonFieldPrice = "price";
constexpr const char* kJsonFieldQty = "qty";
constexpr const char* kJsonFieldChecksum = "checksum";
constexpr const char* kJsonFieldReqId = "req_id";
constexpr const char* kJsonFieldSuccess = "success";
constexpr const char* kJsonFieldError = "error";
constexpr const char* kJsonFieldTimeIn = "time_in";
constexpr const char* kJsonFieldTimeOut = "time_out";

// Common JSON parameters (v2).
constexpr const char* kJsonFieldToken = "token";
constexpr const char* kJsonFieldDepth = "depth";
constexpr const char* kJsonFieldSnapshot = "snapshot";
constexpr const char* kJsonFieldEventTrigger = "event_trigger";

// Pre-built ping payloads (v1/v2).
constexpr std::string_view kWsPingPayloadV1 = R"({"event":"ping"})";
constexpr std::string_view kWsPingPayloadV2 = R"({"method":"ping"})";

// Select WS URL based on target and beta flag.
std::string_view ws_url(bool is_private, bool use_beta);

} // namespace adapter::kraken
