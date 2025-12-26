#pragma once
/**
 * gateio_ws_input.h - Gate.io Market Data WebSocket (Using ws_base.h)
 *
 * Gate.io WebSocket API: https://www.gate.io/docs/developers/apiv4/ws/en/
 */

#include "../ws_base.h"
#include "utils/logger.h"

#include <simdjson.h>
#include <unordered_map>
#include <mutex>
#include "../common/flat_orderbook.h"
#include "../common/string_hash.h"

namespace ws {

struct GateioInputConfig : adapter::WsConfigBase {
    GateioInputConfig() {
        venue_id = 5;  // GateIO venue ID
        ws_url = "wss://api.gateio.ws/ws/v4/";
        ping_interval_sec = 15;
    }
};

class GateioWsInput : public adapter::WsInputBase<GateioWsInput> {
public:
    explicit GateioWsInput(boost::asio::io_context& ioc) : WsInputBase(ioc) {}

    void parse_message_impl(std::string_view msg);
    std::string build_ws_url_impl() const { return config_.ws_url.empty() ? "wss://api.gateio.ws/ws/v4/" : config_.ws_url; }
    std::string build_subscribe_payload_impl(const std::vector<std::string>& symbols, int channels) const;

    void set_config(const GateioInputConfig& cfg) { config_ = cfg; set_venue_id(cfg.venue_id); }

private:
    void parse_book_ticker(simdjson::dom::element& result);
    void parse_trades(simdjson::dom::element& result);
    void parse_order_book(simdjson::dom::element& result);

    void init_quote_gateio(venue_quote_t& q, std::string_view symbol);
    void init_trade_gateio(venue_trade_t& t, std::string_view symbol);

    GateioInputConfig config_;

    // Orderbook state (flat_map for cache-friendly access)
    struct OrderBook {
        flat_book::bids_t bids;
        flat_book::asks_t asks;
        bool ready{false};
    };
    std::mutex books_mtx_;
    std::unordered_map<std::string, OrderBook, hft::string_hash, hft::string_equal> books_;

    // Sequence gap detection per symbol
    struct SequenceState {
        int64_t last_u{-1};
        uint64_t gap_count{0};
        uint64_t msg_count{0};

        bool check_and_update(int64_t u) {
            msg_count++;
            if (last_u >= 0 && u != last_u + 1) {
                gap_count++;
                int64_t missed = u - last_u - 1;
                log_warn("gateio", "seq_gap", "missed %lld updates (last=%lld, got=%lld, gaps=%llu)",
                         static_cast<long long>(missed),
                         static_cast<long long>(last_u),
                         static_cast<long long>(u),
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

    void check_sequence(std::string_view symbol, int64_t u);
};

}  // namespace ws
