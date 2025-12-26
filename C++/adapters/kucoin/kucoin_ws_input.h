#pragma once
/**
 * kucoin_ws_input.h - KuCoin Market Data WebSocket (Using ws_base.h)
 *
 * KuCoin WebSocket API: https://www.kucoin.com/docs/websocket/basic-info/introduction/overview
 *
 * Note: KuCoin requires fetching a token via REST before connecting
 */

#include "../ws_base.h"
#include "utils/logger.h"

#include <simdjson.h>
#include <unordered_map>
#include <mutex>
#include "../common/flat_orderbook.h"
#include "../common/string_hash.h"

namespace ws {

struct KucoinInputConfig : adapter::WsConfigBase {
    KucoinInputConfig() {
        venue_id = 6;  // KuCoin venue ID
        // Note: ws_url must be fetched dynamically via POST /api/v1/bullet-public
        ping_interval_sec = 30;
    }
    int depth_levels{5};  // 5, 50
};

class KucoinWsInput : public adapter::WsInputBase<KucoinWsInput> {
public:
    explicit KucoinWsInput(boost::asio::io_context& ioc) : WsInputBase(ioc) {}

    void parse_message_impl(std::string_view msg);
    std::string build_ws_url_impl() const { return config_.ws_url; }  // Must be set after token fetch
    std::string build_subscribe_payload_impl(const std::vector<std::string>& symbols, int channels) const;

    void set_config(const KucoinInputConfig& cfg) { config_ = cfg; set_venue_id(cfg.venue_id); }
    void set_ws_url(const std::string& url) { config_.ws_url = url; }

private:
    void parse_ticker(std::string_view symbol, simdjson::dom::object& data);
    void parse_match(simdjson::dom::object& data);
    void parse_depth(std::string_view symbol, simdjson::dom::object& data);

    void init_quote_kucoin(venue_quote_t& q, std::string_view symbol);
    void init_trade_kucoin(venue_trade_t& t, std::string_view symbol);

    KucoinInputConfig config_;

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
