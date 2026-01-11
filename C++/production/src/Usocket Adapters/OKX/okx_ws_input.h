#pragma once
/**
 * okx_ws_input.h - OKX Incoming (Public) WebSocket Handler
 *
 * Extracted parser for OKX public feed. Uses global wrappers and venue ID
 * mapping via the adapter state.
 */

#include <string_view>

namespace adapter {

class OkxAdapter;

class OkxWsIn {
public:
    static void handle_message(OkxAdapter& adapter, std::string_view msg);
};

} // namespace adapter
