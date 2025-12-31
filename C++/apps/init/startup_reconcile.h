// startup_reconcile.h - Startup reconciliation declarations
// Split from Run.cpp for modularity

#pragma once

#include "../types.h"

namespace startup {

// Reconcile venue state at startup
// Returns true if reconciliation succeeded
bool reconcile_venue(VenueCtx& v, bool require_open_orders);

} // namespace startup
