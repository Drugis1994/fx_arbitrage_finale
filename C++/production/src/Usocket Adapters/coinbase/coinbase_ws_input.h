#pragma once
/**
 * coinbase_ws_input.h - Coinbase Incoming (Public) WebSocket Handler
 *
 * Parses Advanced Trade (CDP) public channels.
 * Uses adapter state for symbol cache and callbacks.
 */

#include <string_view>
#include <simdjson.h>

namespace adapter {

class CoinbaseAdapter;

class CoinbaseWsIn {
public:
    static void handle_message(CoinbaseAdapter& adapter, std::string_view msg);

private:
    static void handle_cdp_message(CoinbaseAdapter& adapter,
                                   simdjson::ondemand::object& doc,
                                   std::string_view raw_msg);
};

} // namespace adapter
