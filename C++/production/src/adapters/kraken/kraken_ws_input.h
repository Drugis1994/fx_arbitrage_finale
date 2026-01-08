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
    static uint64_t resync_count();
    static uint64_t checksum_ok();
    static uint64_t checksum_fail();
    static uint64_t checksum_seen();
    static uint32_t truncation_depth();

private:
    static void handle_event(KrakenAdapter& adapter, simdjson::dom::element& doc);
};

} // namespace adapter
