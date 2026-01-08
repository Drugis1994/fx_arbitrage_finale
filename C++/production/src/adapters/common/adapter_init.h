#pragma once
// Adapter initialization helpers - extracted from base_adapter.h

#include "adapter_traits.h"
#include "adapter_state.h"
#include "../order_event_bus/order_event_bus_core.h"
#include "utils/timer.h"
#include "utils/ticks.h"
#include "utils/logger.h"

namespace adapter {

// =============================================================================
// Helper: Initialize adapter state from config
// =============================================================================
template<typename AdapterClass>
void init_adapter_state(AdapterClass *adapter, const venue_config_t *cfg) {
    using Traits = AdapterTraits<AdapterClass>;
    auto &s = adapter->get_state();

    auto order_bus_id_from_name = [](const char* name) -> int {
        if (!name) return -1;
        if (strcmp(name, "binance") == 0) return order_bus::VENUE_BINANCE;
        if (strcmp(name, "okx") == 0) return order_bus::VENUE_OKX;
        if (strcmp(name, "kraken") == 0) return order_bus::VENUE_KRAKEN;
        if (strcmp(name, "bybit") == 0) return order_bus::VENUE_BYBIT;
        if (strcmp(name, "coinbase") == 0) return order_bus::VENUE_COINBASE;
        if (strcmp(name, "gateio") == 0) return order_bus::VENUE_GATEIO;
        if (strcmp(name, "kucoin") == 0) return order_bus::VENUE_KUCOIN;
        return -1;
    };

    s.venue_id = cfg->venue_id;
    s.order_bus_id = order_bus_id_from_name(Traits::name);
    if (s.order_bus_id < 0) {
        log_warn(Traits::name, "order_bus_id", "unknown venue name '%s'", Traits::name);
    }
    s.rest_url = cfg->rest_url ? cfg->rest_url : Traits::default_rest_url;
    s.ws_url = cfg->ws_url ? cfg->ws_url : Traits::default_ws_url;
    s.api_key = cfg->api_key ? cfg->api_key : "";
    s.api_secret = cfg->api_secret ? cfg->api_secret : "";
    s.api_passphrase = cfg->api_passphrase ? cfg->api_passphrase : "";
    s.ed25519_private_key = cfg->ed25519_private_key ? cfg->ed25519_private_key : "";
    s.use_fix = cfg->use_fix != 0;
    s.ws_ping_sec = cfg->ws_ping_interval_sec > 0 ? cfg->ws_ping_interval_sec : params::network::DEFAULT_PING_SEC;
    s.depth_levels = cfg->depth_levels > 0 ? cfg->depth_levels : params::buffers::DEPTH_LEVELS;
    if (s.depth_levels > params::buffers::ORDERBOOK_CAPACITY) {
        s.depth_levels = params::buffers::ORDERBOOK_CAPACITY;
    }
    s.rest_rate = cfg->rate_limit_per_sec > 0 ? cfg->rate_limit_per_sec : Traits::default_rate_limit;
    s.rest_burst = cfg->rate_limit_burst > 0 ? cfg->rate_limit_burst : Traits::default_rate_burst;
    s.conn_stats.msg_count_start.store(ticks_now_cycles());
    s.max_connection_age_cycles = ticks_ns_to_cycles(CommonState::MAX_CONNECTION_AGE_NS);

    // HFT: Use shared loop if provided
    if (cfg->shared_ioc) {
        s.loop = static_cast<usockets_hft::Loop *>(cfg->shared_ioc);
        s.owns_loop = false;
    }
}

} // namespace adapter
