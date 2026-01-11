#pragma once
/**
 * coinbase_ws_input.h - Coinbase Incoming (Public) WebSocket Handler
 *
 * Parses Advanced Trade (CDP) public channels.
 * Uses adapter state for symbol cache and callbacks.
 */

#include <string_view>

namespace simdjson { namespace dom { class element; } }

namespace adapter {

class CoinbaseAdapter;

class CoinbaseWsIn {
public:
    static void handle_message(CoinbaseAdapter& adapter, std::string_view msg);

private:
    static void handle_cdp_message(CoinbaseAdapter& adapter,
                                   simdjson::dom::element& doc,
                                   std::string_view raw_msg);
};

} // namespace adapter
