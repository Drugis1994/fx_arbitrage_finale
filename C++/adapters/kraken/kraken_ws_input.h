#pragma once
/**
 * kraken_ws_input.h - Kraken Market Data WebSocket (Using ws_base.h)
 *
 * Kraken WebSocket API: https://docs.kraken.com/websockets/
 *
 * Note: Kraken WS uses unique array format: [channelID, data, channelName, pair]
 */

#include "../ws_base.h"
#include "utils/logger.h"

#include <simdjson.h>
#include <unordered_map>
#include <mutex>
#include "../common/flat_orderbook.h"
#include "../common/string_hash.h"

namespace ws {

struct KrakenInputConfig : adapter::WsConfigBase {
    KrakenInputConfig() {
        venue_id = 4;  // Kraken venue ID
        ws_url = "wss://ws.kraken.com";
        ping_interval_sec = 30;
    }
    int depth_levels{10};  // 10, 25, 100, 500, 1000
};

class KrakenWsInput : public adapter::WsInputBase<KrakenWsInput> {
public:
    explicit KrakenWsInput(boost::asio::io_context& ioc) : WsInputBase(ioc) {}

    void parse_message_impl(std::string_view msg);
    std::string build_ws_url_impl() const { return config_.ws_url.empty() ? "wss://ws.kraken.com" : config_.ws_url; }
    std::string build_subscribe_payload_impl(const std::vector<std::string>& symbols, int channels) const;

    void set_config(const KrakenInputConfig& cfg) { config_ = cfg; set_venue_id(cfg.venue_id); }

private:
    void parse_ticker(std::string_view pair, simdjson::dom::object& data);
    void parse_trade(std::string_view pair, simdjson::dom::array& trades);
    void parse_book(std::string_view pair, simdjson::dom::array& arr, bool is_snapshot);

    void init_quote_kraken(venue_quote_t& q, std::string_view pair);
    void init_trade_kraken(venue_trade_t& t, std::string_view pair);

    KrakenInputConfig config_;

    // Orderbook state (flat_map for cache-friendly access)
    struct OrderBook {
        flat_book::bids_t bids;
        flat_book::asks_t asks;
        bool ready{false};
    };
    std::mutex books_mtx_;
    std::unordered_map<std::string, OrderBook, hft::string_hash, hft::string_equal> books_;
};

}  // namespace ws
