#pragma once
#error "coinbase_ws_output disabled; OrderSocketExecutor is the only execution path"
/**
 * coinbase_ws_output.h - Coinbase Outgoing (Private/User) WebSocket Handler
 *
 * Manages user channel connection, JWT refresh, and order lifecycle events.
 */

#include <string_view>
#include <vector>

namespace simdjson { namespace dom { class element; } }

namespace adapter {

class CoinbaseAdapter;

class CoinbaseWsOut {
public:
    static void start(CoinbaseAdapter& adapter, const std::vector<std::string>& symbols);
    static void stop(CoinbaseAdapter& adapter);
    static void handle_message(CoinbaseAdapter& adapter, std::string_view msg);
    static void handle_user_channel(CoinbaseAdapter& adapter, simdjson::dom::element& doc);

private:
    static void schedule_refresh(CoinbaseAdapter& adapter);
    static void refresh_subscription(CoinbaseAdapter& adapter);
};

} // namespace adapter
