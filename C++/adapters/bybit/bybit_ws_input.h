#pragma once
/**
 * bybit_ws_input.h - Bybit Incoming (Public) WebSocket Handler
 *
 * Extracted parser for Bybit public feed. Uses adapter state and global
 * wrappers for symbol cache and callbacks.
 */

#include <string_view>

namespace adapter {

class BybitAdapter;

class BybitWsIn {
public:
    static void handle_message(BybitAdapter& adapter, std::string_view msg);
};

} // namespace adapter
