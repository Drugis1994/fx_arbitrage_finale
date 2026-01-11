#pragma once

#include <cstdint>
#include <string>
#include <string_view>

namespace adapter {
namespace binance {

// Base endpoints (SBE market data + WS API + REST fallback).
// Docs: https://developers.binance.com/docs/binance-spot-api-docs/sbe-market-data-streams
constexpr const char* kWsSbeBaseUrl = "wss://stream-sbe.binance.com:443";
constexpr const char* kWsSbeBaseUrlAlt = "wss://stream-sbe.binance.com:9443";
constexpr const char* kWsApiBaseUrl = "wss://ws-api.binance.com:443/ws-api/v3";
constexpr const char* kWsApiBaseUrlAlt = "wss://ws-api.binance.com:9443/ws-api/v3";
constexpr const char* kRestBaseUrl = "https://api.binance.com";

// Binance disconnects WebSocket connections after ~24h. Use proactive rotation (23h).
// Docs: https://developers.binance.com/docs/binance-spot-api-docs/websocket-api/general-api-information
constexpr uint64_t kWsMaxConnectionMs = 23ULL * 60ULL * 60ULL * 1000ULL;

// Default SBE schema for Spot API (override via config/env if provided).
// Docs: https://developers.binance.com/docs/binance-spot-api-docs/faqs/sbe_faq
// Current live schema reference: spot_prod_latest.xml -> spot_3_1.xml.
constexpr uint32_t kDefaultSbeSchemaId = 3;
constexpr uint32_t kDefaultSbeSchemaVersion = 1;

// SBE stream schema (market data).
// Docs: https://developers.binance.com/docs/binance-spot-api-docs/sbe-market-data-streams
constexpr uint16_t kSbeStreamSchemaId = 1;
constexpr uint16_t kSbeStreamSchemaVersion = 0;
constexpr uint16_t kSbeTemplateTrades = 10000;
constexpr uint16_t kSbeTemplateBestBidAsk = 10001;
constexpr uint16_t kSbeTemplateDepthSnapshot = 10002;
constexpr uint16_t kSbeTemplateDepthDiff = 10003;

// WebSocket stream control (text frames).
constexpr const char* kWsStreamSubscribe = "SUBSCRIBE";
constexpr const char* kWsStreamUnsubscribe = "UNSUBSCRIBE";

// WebSocket API methods (WS API).
constexpr const char* kWsApiExchangeInfo = "exchangeInfo";
constexpr const char* kWsApiDepth = "depth";
constexpr const char* kWsApiOrderPlace = "order.place";
constexpr const char* kWsApiOrderCancel = "order.cancel";
constexpr const char* kWsApiOrderCancelReplace = "order.cancelReplace";
constexpr const char* kWsApiOrderStatus = "order.status";
constexpr const char* kWsApiOpenOrdersStatus = "openOrders.status";
constexpr const char* kWsApiAccountStatus = "account.status";
constexpr const char* kWsApiAccountCommission = "account.commission";
constexpr const char* kWsApiSessionLogon = "session.logon";
constexpr const char* kWsApiSessionStatus = "session.status";
constexpr const char* kWsApiSessionLogout = "session.logout";
constexpr const char* kWsApiUserDataSubscribe = "userDataStream.subscribe";
constexpr const char* kWsApiUserDataSubscribeSignature = "userDataStream.subscribe.signature";
constexpr const char* kWsApiUserDataUnsubscribe = "userDataStream.unsubscribe";

// Common JSON fields (control + WS API).
constexpr const char* kJsonFieldMethod = "method";
constexpr const char* kJsonFieldParams = "params";
constexpr const char* kJsonFieldId = "id";

// Stream suffixes (symbols must be lowercase per Binance docs).
constexpr const char* kStreamDepth = "@depth";
constexpr const char* kStreamTrade = "@trade";
constexpr const char* kStreamBestBidAsk = "@bestBidAsk";
constexpr const char* kStreamDepth20 = "@depth20";

// SBE/HTTP headers.
// Docs: https://developers.binance.com/docs/binance-spot-api-docs/sbe-market-data-streams
// (SBE market data requires X-MBX-APIKEY header; no timestamp/signature for handshake).
constexpr const char* kHeaderApiKey = "X-MBX-APIKEY";
constexpr const char* kHeaderAcceptSbe = "Accept: application/sbe";
constexpr const char* kHeaderSbe = "X-MBX-SBE";

// WS API request params.
// Docs: https://developers.binance.com/docs/binance-spot-api-docs/faqs/sbe_faq
constexpr const char* kParamTimeUnit = "MICROSECOND";
constexpr const char* kParamReturnRateLimits = "false";

// Build WebSocket stream URL (ensures /ws if no path is provided).
std::string build_ws_stream_url(std::string_view base_url);

// Build WS API URL with optional SBE response format parameters.
std::string build_ws_api_url(bool use_sbe, uint32_t schema_id, uint32_t schema_version, bool use_alt = false);

// Stream builders (lowercase symbols).
std::string make_stream_depth(std::string_view symbol);
std::string make_stream_trade(std::string_view symbol);
std::string make_stream_best_bid_ask(std::string_view symbol);
std::string make_stream_depth20(std::string_view symbol);

} // namespace binance
} // namespace adapter
