// apps/init/venue_init.h - Venue initialization utilities
#pragma once

#include <string>
#include <vector>
#include "venue/venue_stream.h"
#include "../types.h"

namespace venue_init {

// =============================================================================
// Utility Functions
// =============================================================================

// Get unique sorted vector
std::vector<std::string> uniq(const std::vector<std::string>& v);

// Convert side string to int (1=buy, -1=sell, 0=unknown)
int order_side_from_str(const char* side);

// Create venue stream from type string
venue_stream_t* create_stream(const std::string& type, const venue_config_t* cfg);

// =============================================================================
// Venue Operations (require runtime_ctx)
// =============================================================================

// Connect venue stream to market data
int connect_venue_stream(VenueCtx& v, struct runtime_ctx* ctx);

// Cancel all open orders on venue
void cancel_all_orders(VenueCtx& v);

}  // namespace venue_init
