// kraken_adapter.cpp - Kraken adapter implementation
// Refactored using BaseAdapter CRTP
// Split files: kraken_book_snapshot.cpp, kraken_rest_orders.cpp,
//              kraken_exchange_info.cpp, kraken_async_orders.cpp

#include "kraken_adapter.h"
#include "base_adapter_impl.h"
#include "utils/logger.h"
#include "core/config/params.h"
#include "./kraken_ws_input.h"
#include <nlohmann/json.hpp>
#include <algorithm>

using json = nlohmann::json;

namespace adapter {

// =============================================================================
// C Interface Trampolines
// =============================================================================
DEFINE_ADAPTER_TRAMPOLINES(KrakenAdapter, kraken)

// =============================================================================
// Extra State Initialization
// =============================================================================

void KrakenAdapter::init_extra_state(const venue_config_t* cfg) {
    // Kraken only supports specific depth levels: 10, 25, 100, 500, 1000
    int requested = cfg->depth_levels > 0 ? cfg->depth_levels : params::venues::kraken::DEPTH_LEVELS;

    // Map to nearest supported depth
    if (requested <= params::venues::kraken::DEPTH_THRESHOLD_10) {
        depth_levels_ = params::venues::kraken::DEPTH_THRESHOLD_10;
    } else if (requested <= params::venues::kraken::DEPTH_THRESHOLD_25) {
        depth_levels_ = params::venues::kraken::DEPTH_THRESHOLD_25;
    } else if (requested <= params::venues::kraken::DEPTH_THRESHOLD_100) {
        depth_levels_ = params::venues::kraken::DEPTH_THRESHOLD_100;
    } else if (requested <= params::venues::kraken::DEPTH_THRESHOLD_500) {
        depth_levels_ = params::venues::kraken::DEPTH_THRESHOLD_500;
    } else {
        depth_levels_ = params::venues::kraken::DEPTH_MAX;
    }

    if (depth_levels_ != requested) {
        log_event("kraken", "depth_adjusted", "requested=%d using=%d", requested, depth_levels_);
    }
}

void KrakenAdapter::configure_ws_client(WsClientAsync& client) {
    // Kraken docs recommend 500-1000ms between subscriptions to avoid rate limiting.
    // 200ms was too aggressive and could cause 429 errors or dropped subscriptions.
    client.set_sub_delay_ms(params::network::KRAKEN_SUB_DELAY_MS);
}

// =============================================================================
// Symbol Handling & Subscribe Payload
// =============================================================================

std::string KrakenAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    std::vector<std::string> kr_syms;
    for (const auto& sym : symbols) {
        kr_syms.push_back(symbol_to_venue(sym));
    }

    std::vector<std::string> messages;
    const size_t kMaxPairsPerMsg = params::buffers::KRAKEN_BATCH_SIZE;

    auto enqueue_batches = [&](const char* name, bool include_depth) {
        for (size_t i = 0; i < kr_syms.size(); i += kMaxPairsPerMsg) {
            size_t end = std::min(i + kMaxPairsPerMsg, kr_syms.size());
            std::vector<std::string> batch(kr_syms.begin() + i, kr_syms.begin() + end);
            json sub;
            sub["event"] = "subscribe";
            sub["pair"] = batch;
            sub["subscription"] = {{"name", name}};
            if (include_depth) {
                sub["subscription"]["depth"] = depth_levels_;
            }
            messages.push_back(sub.dump());
        }
    };

    // Subscribe to ticker for CHANNEL_QUOTES (event-driven BBO updates)
    if (channels & CHANNEL_QUOTES) {
        enqueue_batches("ticker", false);
    }

    // Subscribe to book for CHANNEL_DEPTH
    if (channels & CHANNEL_DEPTH) {
        enqueue_batches("book", true);
    }

    // Subscribe to trade for CHANNEL_TRADES
    if (channels & CHANNEL_TRADES) {
        enqueue_batches("trade", false);
    }

    if (messages.empty()) return "";

    // Return newline-separated messages
    std::string result;
    for (size_t i = 0; i < messages.size(); ++i) {
        if (i > 0) result += '\n';
        result += messages[i];
    }
    return result;
}

// =============================================================================
// WebSocket Message Handler
// =============================================================================

void KrakenAdapter::handle_ws_message(std::string_view msg) {
    KrakenWsIn::handle_message(*this, msg);
}

} // namespace adapter

// =============================================================================
// C Factory Function
// =============================================================================

venue_stream_t* kraken_stream_create(const venue_config_t* cfg) {
    using namespace adapter;

    auto* stream = create_adapter_stream<KrakenAdapter>(cfg, "kraken");
    WIRE_ADAPTER_INTERFACE(stream, KrakenAdapter, kraken);

    // Initialize WS API if credentials present
    auto* adapter = static_cast<KrakenAdapter*>(stream->state);
    adapter->init_ws_order_api();

    return stream;
}
