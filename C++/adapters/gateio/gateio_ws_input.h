#pragma once
/**
 * gateio_ws_input.h - Gate.io Incoming (Public) WebSocket Handler
 *
 * Extracted parser for Gate.io public feed. Uses adapter state and global
 * wrappers for symbol cache and callbacks.
 */

#include <string_view>

namespace adapter {

class GateioAdapter;

class GateioWsIn {
public:
    static void handle_message(GateioAdapter& adapter, std::string_view msg);
};

} // namespace adapter
