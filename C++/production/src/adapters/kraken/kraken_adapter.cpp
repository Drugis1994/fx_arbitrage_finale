// kraken_adapter.cpp - Kraken adapter implementation
// Refactored using BaseAdapter CRTP
// Split files: kraken_book_snapshot.cpp, kraken_rest_orders.cpp,
//              kraken_exchange_info.cpp

#include "kraken_adapter.h"
#include "base_adapter_impl.h"
#include "utils/logger.h"
#include "core/config/params.h"
#include "./kraken_ws_input.h"
#include <algorithm>

namespace adapter {

// =============================================================================
// C Interface Trampolines
// =============================================================================
DEFINE_ADAPTER_TRAMPOLINES(KrakenAdapter, kraken)

int KrakenAdapter::connect_impl(const char** symbols, size_t n_symbols, int channels) {
    int rc = BaseAdapter<KrakenAdapter>::connect_impl(symbols, n_symbols, channels);
    if (rc != 0) {
        return rc;
    }
    checksum_books_.clear();
    checksum_books_.resize(n_symbols);
    return 0;
}

// =============================================================================
// Extra State Initialization
// =============================================================================

void KrakenAdapter::init_extra_state(const venue_config_t* cfg) {
    // Kraken only supports specific depth levels: 10, 25, 100, 500, 1000
    int requested = cfg->depth_levels > 0 ? cfg->depth_levels : params::venues::kraken::DEPTH_LEVELS;
    if (requested > params::buffers::ORDERBOOK_CAPACITY) {
        requested = params::buffers::ORDERBOOK_CAPACITY;
    }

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
    client.set_origin_header("https://www.kraken.com");
    client.set_host_header("ws.kraken.com");
}

static std::string build_json_array(const std::vector<std::string>& items) {
    size_t total = 2;  // []
    for (const auto& item : items) {
        total += item.size() + 3;
    }
    std::string out;
    out.reserve(total);
    out.push_back('[');
    for (size_t i = 0; i < items.size(); ++i) {
        if (i > 0) out.push_back(',');
        out.push_back('"');
        out.append(items[i]);
        out.push_back('"');
    }
    out.push_back(']');
    return out;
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
    auto enqueue_batches = [&](const char* name, bool include_depth, size_t batch_size) {
        if (batch_size == 0) return;
        for (size_t i = 0; i < kr_syms.size(); i += batch_size) {
            size_t end = std::min(i + batch_size, kr_syms.size());
            std::vector<std::string> batch(kr_syms.begin() + i, kr_syms.begin() + end);
            std::string msg;
            std::string pairs_json = build_json_array(batch);
            msg.reserve(64 + pairs_json.size());
            msg += R"({"event":"subscribe","pair":)";
            msg += pairs_json;
            msg += R"(,"subscription":{"name":")";
            msg += name;
            msg += '"';
            if (include_depth) {
                msg += R"(,"depth":)";
                msg += std::to_string(depth_levels_);
            }
            msg += "}}";
            messages.push_back(std::move(msg));
        }
    };

    // Subscribe to ticker for CHANNEL_QUOTES (event-driven BBO updates)
    if (channels & CHANNEL_QUOTES) {
        enqueue_batches("ticker", false, params::venues::kraken::SUBSCRIBE_BATCH);
    }

    // Subscribe to book for CHANNEL_DEPTH
    if (channels & CHANNEL_DEPTH) {
        enqueue_batches("book", true, params::venues::kraken::DEPTH_SUBSCRIBE_BATCH);
    }

    // Subscribe to trade for CHANNEL_TRADES
    if (channels & CHANNEL_TRADES) {
        enqueue_batches("trade", false, params::venues::kraken::SUBSCRIBE_BATCH);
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

void KrakenAdapter::on_disconnect() {
    // WS order API disabled.
}

} // namespace adapter

// =============================================================================
// C Factory Function
// =============================================================================

venue_stream_t* kraken_stream_create(const venue_config_t* cfg) {
    using namespace adapter;

    TRACE_ONCE("adapter_create", "adapter=kraken");
    auto* stream = create_adapter_stream<KrakenAdapter>(cfg, "kraken");
    WIRE_ADAPTER_INTERFACE(stream, KrakenAdapter, kraken);

    return stream;
}
