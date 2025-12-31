#pragma once
/**
 * kucoin_ws_input.h - KuCoin Incoming (Public) WebSocket Handler
 *
 * Extracted parser for KuCoin public feed. Uses adapter state and global
 * wrappers for symbol cache and callbacks.
 */

#include <string_view>

namespace adapter {

class KucoinAdapter;

class KucoinWsIn {
public:
    static void handle_message(KucoinAdapter& adapter, std::string_view msg);
};

} // namespace adapter
