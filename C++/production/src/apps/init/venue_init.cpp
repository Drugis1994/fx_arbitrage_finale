// apps/init/venue_init.cpp - Venue initialization implementation
#include "venue_init.h"
#include "../events/order_state.h"
#if defined(COINBASE_USOCKET_ONLY)
#include "coinbase_adapter.h"
#elif defined(BINANCE_SBE_USOCKET_ONLY)
#include "binance_sbe_adapter.h"
#elif defined(OKX_USOCKET_ONLY)
#include "okx_adapter.h"
#elif defined(DISABLE_KRAKEN)
#include "binance_adapter.h"
#include "coinbase_adapter.h"
#include "okx_adapter.h"
#else
#include "binance_adapter.h"
#include "kraken_adapter.h"
#include "coinbase_adapter.h"
#include "okx_adapter.h"
#endif
#include "core/config/params.h"
#include "utils/logger.h"
#include <algorithm>
#include <cstdio>

namespace venue_init {

std::vector<std::string> uniq(const std::vector<std::string>& v) {
    std::vector<std::string> out = v;
    std::sort(out.begin(), out.end());
    out.erase(std::unique(out.begin(), out.end()), out.end());
    return out;
}

int order_side_from_str(const char* side) {
    if (!side || !side[0]) return 0;
    char c = side[0];
    if (c == 'b' || c == 'B') return 1;
    if (c == 's' || c == 'S') return -1;
    return 0;
}

venue_stream_t* create_stream(const std::string& type, const venue_config_t* cfg) {
#if defined(COINBASE_USOCKET_ONLY)
    if (type == "coinbase_usocket" || type == "coinbase_native" || type == "coinbase") {
        return coinbase_stream_create(cfg);
    }
    return nullptr;
#elif defined(BINANCE_SBE_USOCKET_ONLY)
    if (type == "binance_sbe" || type == "binance_sbe_native") {
        return binance_sbe_stream_create(cfg);
    }
    return nullptr;
#elif defined(OKX_USOCKET_ONLY)
    if (type == "okx_native" || type == "okx") {
        return okx_stream_create(cfg);
    }
    return nullptr;
#elif defined(DISABLE_KRAKEN)
    if (type == "binance_native" || type == "binance") {
        return binance_stream_create(cfg);
    }
    if (type == "kraken_native" || type == "kraken") {
        log_warn("venue_init", "kraken_disabled", "Kraken adapter disabled in this build");
        return nullptr;
    }
    if (type == "coinbase_native" || type == "coinbase") {
        return coinbase_stream_create(cfg);
    }
    if (type == "okx_native" || type == "okx") {
        return okx_stream_create(cfg);
    }
    return nullptr;
#else
    if (type == "binance_native" || type == "binance") {
        return binance_stream_create(cfg);
    }
    if (type == "kraken_native" || type == "kraken") {
        return kraken_stream_create(cfg);
    }
    if (type == "coinbase_native" || type == "coinbase") {
        return coinbase_stream_create(cfg);
    }
    if (type == "okx_native" || type == "okx") {
        return okx_stream_create(cfg);
    }
    return nullptr;
#endif
}

int connect_venue_stream(VenueCtx& v, runtime_ctx* ctx) {
    std::vector<const char*> syms;
    for (const auto& s : v.instruments) syms.push_back(s.c_str());

    // Set runtime context for zero-string hot path (resolves indices during connect)
    v.stream->set_runtime_ctx(v.stream, ctx);

    int channels = CHANNEL_QUOTES | CHANNEL_TRADES | CHANNEL_DEPTH | CHANNEL_ORDERS;
    if (v.name == "coinbase") {
        // Coinbase ticker can include extra products; keep ticker+L2 to ensure data flow, filter by sym_cache.
        channels = CHANNEL_QUOTES | CHANNEL_TRADES | CHANNEL_DEPTH | CHANNEL_ORDERS;
        fprintf(stderr, "⚡ Coinbase WS: level2 + ticker + trades (market_trades on)\n");
    }
    int rc = v.stream->connect(v.stream, syms.data(), syms.size(), channels);
    if (rc == 0) {
        printf("🟢 Streaming started for venue %s (id=%d)\n", v.name.c_str(), v.id);
    } else {
        fprintf(stderr, "⚠️  Failed to connect venue %s\n", v.name.c_str());
    }
    return rc;
}

// RUNTIME-DEAD under current config (sync-only, async/burst disabled)
void cancel_all_orders(VenueCtx& v) {
    if (!v.stream || !v.stream->cancel_order) {
        fprintf(stderr, "⚠️  cancel_all: %s missing cancel_order\n", v.name.c_str());
        return;
    }

    bool canceled_any = false;
    if (v.stream->get_open_orders) {
        std::array<venue_order_t, params::health::MAX_VENUE_ORDERS> orders{};
        size_t n_out = 0;
        int rc = v.stream->get_open_orders(v.stream, orders.data(), orders.size(), &n_out);
        if (rc == 0 && n_out > 0) {
            for (size_t i = 0; i < n_out; ++i) {
                const auto& ord = orders[i];
                if (!ord.order_id[0])
                    continue;
                std::string cancel_id = ord.order_id;
                if (v.name == "binance" && ord.symbol[0]) {
                    cancel_id = std::string(ord.symbol) + "|" + ord.order_id;
                }
                int crc = v.stream->cancel_order(v.stream, cancel_id.c_str());
                if (crc != 0) {
                    fprintf(stderr, "⚠️  cancel_all: %s cancel failed order_id=%s\n",
                            v.name.c_str(), ord.order_id);
                } else {
                    canceled_any = true;
                }
            }
            return;
        }
    }

    std::vector<std::string> ids;
    order_state::collect_active_order_ids(v.id, ids);
    for (const auto& id : ids) {
        int rc = v.stream->cancel_order(v.stream, id.c_str());
        if (rc != 0) {
            fprintf(stderr, "⚠️  cancel_all: %s cancel failed order_id=%s\n",
                    v.name.c_str(), id.c_str());
        } else {
            canceled_any = true;
        }
    }

    if (!canceled_any) {
        fprintf(stderr, "⚠️  cancel_all: %s no active orders found\n", v.name.c_str());
    }
}

}  // namespace venue_init
