#pragma once
/**
 * okx_ws_input.h - OKX Market Data WebSocket (Using ws_base.h)
 *
 * Inherits from WsInputBase - only implements venue-specific parsing.
 *
 * OKX WebSocket API: https://www.okx.com/docs-v5/en/#websocket-api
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
// OKX-specific configuration (extends WsConfigBase)
// =============================================================================
struct OkxInputConfig : adapter::WsConfigBase {
    OkxInputConfig() {
        venue_id = 2;  // OKX venue ID
        ws_url = "wss://ws.okx.com:8443/ws/v5/public";
        ping_interval_sec = 25;  // OKX requires ping every 30s
        compression_enabled = true;  // OKX supports permessage-deflate
    }
};

// =============================================================================
// OkxWsInput - Inherits all boilerplate from WsInputBase
// =============================================================================
class OkxWsInput : public adapter::WsInputBase<OkxWsInput> {
public:
    explicit OkxWsInput(boost::asio::io_context& ioc)
        : WsInputBase(ioc) {}

    // -------------------------------------------------------------------------
    // Required implementations for WsInputBase
    // -------------------------------------------------------------------------

    /** Parse incoming WebSocket message */
    void parse_message_impl(std::string_view msg);

    /** Build WebSocket URL (can include streams in URL for some venues) */
    std::string build_ws_url_impl() const {
        return config_.ws_url.empty() ? "wss://ws.okx.com:8443/ws/v5/public" : config_.ws_url;
    }

    /** Build subscription payload to send after connect */
    std::string build_subscribe_payload_impl(const std::vector<std::string>& symbols, int channels) const;

    // -------------------------------------------------------------------------
    // Optional: OKX-specific configuration
    // -------------------------------------------------------------------------
    void set_config(const OkxInputConfig& cfg) {
        config_ = cfg;
        set_venue_id(cfg.venue_id);
        set_compression_enabled(cfg.compression_enabled);
    }

private:
    // Message parsers
    void parse_bbo(std::string_view inst_id, simdjson::dom::array& data);
    void parse_trades(std::string_view inst_id, simdjson::dom::array& data);
    void parse_books(std::string_view inst_id, simdjson::dom::array& data, bool is_snapshot);

    // Helper to init quote/trade structs
    void init_quote_okx(venue_quote_t& q, std::string_view inst_id);
    void init_trade_okx(venue_trade_t& t, std::string_view inst_id);

    // Config
    OkxInputConfig config_;

    // Orderbook state (flat_map for cache-friendly incremental updates)
    struct OrderBook {
        flat_book::bids_t bids;
        flat_book::asks_t asks;
        bool ready{false};
    };
    std::mutex books_mtx_;
    std::unordered_map<std::string, OrderBook, hft::string_hash, hft::string_equal> books_;

    // Sequence gap detection per instrument
    struct SequenceState {
        int64_t last_seq{-1};
        uint64_t gap_count{0};
        uint64_t msg_count{0};

        bool check_and_update(int64_t seq) {
            msg_count++;
            if (last_seq >= 0 && seq != last_seq + 1) {
                gap_count++;
                int64_t missed = seq - last_seq - 1;
                log_warn("okx", "seq_gap", "missed %lld updates (last=%lld, got=%lld, gaps=%llu)",
                         static_cast<long long>(missed),
                         static_cast<long long>(last_seq),
                         static_cast<long long>(seq),
                         static_cast<unsigned long long>(gap_count));
                last_seq = seq;
                return false;
            }
            last_seq = seq;
            return true;
        }
    };
    std::mutex seq_mtx_;
    std::unordered_map<std::string, SequenceState, hft::string_hash, hft::string_equal> seq_states_;

    void check_sequence(std::string_view inst_id, int64_t seq);
};

}  // namespace ws
