#pragma once
/**
 * bybit_ws_input.h - Bybit Market Data WebSocket (Using ws_base.h)
 *
 * Inherits from WsInputBase - only implements venue-specific parsing.
 *
 * Bybit V5 WebSocket API: https://bybit-exchange.github.io/docs/v5/ws/connect
 *
 * Channels:
 * - tickers.{symbol}     - BBO quotes (best bid/offer)
 * - publicTrade.{symbol} - Trades
 * - orderbook.50.{symbol} - Depth (50 levels)
 */

#include "../ws_base.h"
#include "utils/logger.h"

#include <simdjson.h>
#include <unordered_map>
#include <mutex>
#include "../common/flat_orderbook.h"
#include "../common/string_hash.h"

namespace ws {

// =============================================================================
// Bybit-specific configuration
// =============================================================================
struct BybitInputConfig : adapter::WsConfigBase {
    BybitInputConfig() {
        venue_id = 3;  // Bybit venue ID
        ws_url = "wss://stream.bybit.com/v5/public/spot";
        ping_interval_sec = 20;  // Bybit requires ping every 20s
    }
    int depth_levels{50};  // 1, 50, 200, 500
};

// =============================================================================
// BybitWsInput - Inherits all boilerplate from WsInputBase
// =============================================================================
class BybitWsInput : public adapter::WsInputBase<BybitWsInput> {
public:
    explicit BybitWsInput(boost::asio::io_context& ioc)
        : WsInputBase(ioc) {}

    // -------------------------------------------------------------------------
    // Required implementations for WsInputBase
    // -------------------------------------------------------------------------

    void parse_message_impl(std::string_view msg);

    std::string build_ws_url_impl() const {
        return config_.ws_url.empty() ? "wss://stream.bybit.com/v5/public/spot" : config_.ws_url;
    }

    std::string build_subscribe_payload_impl(const std::vector<std::string>& symbols, int channels) const;

    // -------------------------------------------------------------------------
    // Bybit-specific configuration
    // -------------------------------------------------------------------------
    void set_config(const BybitInputConfig& cfg) {
        config_ = cfg;
        set_venue_id(cfg.venue_id);
    }

private:
    // Parsers for each channel type
    void parse_tickers(std::string_view symbol, simdjson::ondemand::object& data);
    void parse_trades(std::string_view symbol, simdjson::ondemand::array& data);
    void parse_orderbook(std::string_view symbol, simdjson::ondemand::object& data, bool is_snapshot);

    // Helpers
    void init_quote_bybit(venue_quote_t& q, std::string_view symbol);
    void init_trade_bybit(venue_trade_t& t, std::string_view symbol);

    BybitInputConfig config_;

    // Orderbook state (flat_map for cache-friendly access)
    struct OrderBook {
        flat_book::bids_t bids;
        flat_book::asks_t asks;
        bool ready{false};
        uint64_t last_u{0};  // Last update ID for gap detection
    };
    std::mutex books_mtx_;
    std::unordered_map<std::string, OrderBook, hft::string_hash, hft::string_equal> books_;

    // Sequence gap detection
    struct SequenceState {
        uint64_t last_u{0};
        uint64_t gap_count{0};
        uint64_t msg_count{0};

        bool check_and_update(uint64_t u) {
            msg_count++;
            if (last_u > 0 && u != last_u + 1) {
                gap_count++;
                uint64_t missed = u - last_u - 1;
                log_warn("bybit", "seq_gap", "missed %llu updates (last=%llu, got=%llu, gaps=%llu)",
                         static_cast<unsigned long long>(missed),
                         static_cast<unsigned long long>(last_u),
                         static_cast<unsigned long long>(u),
                         static_cast<unsigned long long>(gap_count));
                last_u = u;
                return false;
            }
            last_u = u;
            return true;
        }
    };
    std::mutex seq_mtx_;
    std::unordered_map<std::string, SequenceState, hft::string_hash, hft::string_equal> seq_states_;

    void check_sequence(std::string_view symbol, uint64_t u);
};

}  // namespace ws
