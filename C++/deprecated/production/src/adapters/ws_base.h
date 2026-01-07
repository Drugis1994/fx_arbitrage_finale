#pragma once
#error "ws_base disabled; OrderSocketExecutor is the only execution path"
/**
 * ws_base.h - Common Base Classes for Venue WebSocket Handlers
 *
 * This is a compatibility header that includes the split modules:
 * - ws_types.h       : Common types, callbacks, statistics
 * - ws_input_base.h  : WsInputBase CRTP for market data handlers
 * - ws_output_base.h : WsOutputBase CRTP for order execution handlers
 * - ws_util.h        : Symbol normalization and parsing utilities
 *
 * For new code, prefer including the specific headers you need.
 *
 * Usage:
 *   class BinanceWsInput : public WsInputBase<BinanceWsInput> { ... };
 *   class BinanceWsOutput : public WsOutputBase<BinanceWsOutput> { ... };
 *
 * Thread model:
 * - WsInputBase: Callbacks fire on io_context thread
 * - WsOutputBase: place_*() thread-safe, responses on io_context thread
 */

// Common types, callbacks, configurations, statistics
#include "common/Websocket/ws_types.h"

// CRTP base for market data input handlers
#include "common/Websocket/ws_input_base.h"

// CRTP base for order execution output handlers
#include "common/Websocket/ws_output_base.h"

// Symbol normalization and parsing utilities
#include "common/Websocket/ws_util.h"

// Dependencies that were in the original header (for compatibility)
#include "common/Websocket/ws_client_async.h"
#include "common/symbol_cache.h"
#include "common/parsing/fast_parser.h"
#include "venue/venue_stream.h"
#include "order_event_bus/order_event_types.h"
