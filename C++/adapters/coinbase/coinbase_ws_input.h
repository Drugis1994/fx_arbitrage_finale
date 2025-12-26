#pragma once
/**
 * coinbase_ws_input.h - Coinbase Market Data WebSocket (Using ws_base.h)
 *
 * Coinbase Advanced Trade WebSocket: https://docs.cloud.coinbase.com/advanced-trade-api/docs/ws-overview
 */

#include "../ws_base.h"
#include "../common/auth/jwt_es256.h"
#include "utils/logger.h"

#include <simdjson.h>
#include <unordered_map>
#include <mutex>
#include "../common/flat_orderbook.h"
#include "../common/string_hash.h"

namespace ws {

struct CoinbaseInputConfig : adapter::WsConfigBase {
    CoinbaseInputConfig() {
        venue_id = 7;  // Coinbase venue ID
        ws_url = "wss://advanced-trade-ws.coinbase.com";
        ping_interval_sec = 30;
        compression_enabled = true;  // Coinbase recommends permessage-deflate
    }
    std::string api_key;
    std::string api_secret;  // For JWT signing
};

class CoinbaseWsInput : public adapter::WsInputBase<CoinbaseWsInput> {
public:
    explicit CoinbaseWsInput(boost::asio::io_context& ioc) : WsInputBase(ioc) {}

    void parse_message_impl(std::string_view msg);
    std::string build_ws_url_impl() const { return config_.ws_url.empty() ? "wss://advanced-trade-ws.coinbase.com" : config_.ws_url; }
    std::string build_subscribe_payload_impl(const std::vector<std::string>& symbols, int channels) const;

    void set_config(const CoinbaseInputConfig& cfg) {
        config_ = cfg;
        set_venue_id(cfg.venue_id);
        set_compression_enabled(cfg.compression_enabled);
    }
    void set_credentials(const std::string& key, const std::string& secret) {
        config_.api_key = key;
        config_.api_secret = secret;
    }

private:
    void parse_ticker(simdjson::dom::element& events);
    void parse_market_trades(simdjson::dom::element& events);
    void parse_level2(simdjson::dom::element& events);

    void init_quote_coinbase(venue_quote_t& q, std::string_view product_id);
    void init_trade_coinbase(venue_trade_t& t, std::string_view product_id);

    CoinbaseInputConfig config_;

    // Orderbook state (flat_map for cache-friendly access)
    struct OrderBook {
        flat_book::bids_t bids;
        flat_book::asks_t asks;
        bool ready{false};
    };
    std::mutex books_mtx_;
    std::unordered_map<std::string, OrderBook, hft::string_hash, hft::string_equal> books_;

    // Sequence gap detection per product
    struct SequenceState {
        int64_t last_seq{-1};
        uint64_t gap_count{0};
        uint64_t msg_count{0};

        bool check_and_update(int64_t seq) {
            msg_count++;
            if (last_seq >= 0 && seq != last_seq + 1) {
                gap_count++;
                int64_t missed = seq - last_seq - 1;
                log_warn("coinbase", "seq_gap", "missed %lld messages (last=%lld, got=%lld, gaps=%llu)",
                         static_cast<long long>(missed),
                         static_cast<long long>(last_seq),
                         static_cast<long long>(seq),
                         static_cast<unsigned long long>(gap_count));
                last_seq = seq;
                return false;  // Gap detected
            }
            last_seq = seq;
            return true;  // No gap
        }
    };
    std::mutex seq_mtx_;
    std::unordered_map<std::string, SequenceState, hft::string_hash, hft::string_equal> seq_states_;

    void check_sequence(std::string_view product_id, int64_t seq);
};

}  // namespace ws
