#pragma once
/**
 * kraken_ws_input.h - Kraken Incoming (Public) WebSocket Handler
 *
 * Parses Kraken WS v1 array messages and subscription events.
 * Reference: https://docs.kraken.com/websockets/
 */

#include <string_view>

namespace simdjson { namespace dom { class element; } }

namespace adapter {

class KrakenAdapter;

class KrakenWsIn {
public:
    static void handle_message(KrakenAdapter& adapter, std::string_view msg);
    static void request_book_resync(KrakenAdapter& adapter, const char* reason, const char* symbol);

private:
    static bool handle_event(KrakenAdapter& adapter, simdjson::dom::element& doc);
};

} // namespace adapter
