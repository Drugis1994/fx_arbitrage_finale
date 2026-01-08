// startup_reconcile.cpp - Startup reconciliation for venues
// Split from Run.cpp for modularity

#include "startup_reconcile.h"
#include "../types.h"
#include "venue_init.h"
#include "../events/order_handler.h"
#include "balance_cache.h"
#include "inventory_ledger.h"
#include "tsc_timer.h"
#include "utils/ticks.h"
#include "core/config/params.h"
#include <stdio.h>
#include <array>

using namespace venue_init;

namespace startup {

bool reconcile_venue(VenueCtx& v, bool require_open_orders) {
    if (!v.stream) {
        fprintf(stderr, "⚠️  reconcile: %s missing stream\n", v.name.c_str());
        return false;
    }

    bool ok = true;
    uint64_t now = ticks_now_cycles();

    if (!v.stream->get_balances) {
        fprintf(stderr, "⚠️  reconcile: %s missing get_balances\n", v.name.c_str());
        ok = false;
    } else {
        std::array<venue_balance_t, params::health::MAX_VENUE_BALANCES> balances{};
        size_t n_out = 0;
        int rc = v.stream->get_balances(v.stream, balances.data(), balances.size(), &n_out);
        if (rc != 0) {
            fprintf(stderr, "⚠️  reconcile: %s get_balances failed\n", v.name.c_str());
            ok = false;
        } else {
            for (size_t i = 0; i < n_out; ++i) {
                const auto& bal = balances[i];
                uint64_t ts = bal.ts_local_cycles ? static_cast<uint64_t>(bal.ts_local_cycles) : now;
                balance_cache_update(v.id, bal.currency, bal.free, bal.locked, ts);
                double total = bal.total > 0.0 ? bal.total : (bal.free + bal.locked);
                inventory_ledger_on_balance(v.id, bal.currency, total, ts);
            }
        }
    }

    if (require_open_orders) {
        if (!v.stream->get_open_orders) {
            fprintf(stderr, "⚠️  reconcile: %s missing get_open_orders (fail-closed)\n", v.name.c_str());
            ok = false;
        } else {
            std::array<venue_order_t, params::health::MAX_VENUE_ORDERS> orders{};
            size_t n_out = 0;
            int rc = v.stream->get_open_orders(v.stream, orders.data(), orders.size(), &n_out);
            if (rc != 0) {
                fprintf(stderr, "⚠️  reconcile: %s get_open_orders failed (fail-closed)\n", v.name.c_str());
                ok = false;
            } else {
                for (size_t i = 0; i < n_out; ++i) {
                    const auto& ord = orders[i];
                    if (!ord.order_id[0] && !ord.client_order_id[0])
                        continue;
                    adapter::OrderEvent ev{};
                    ev.venue_id = v.id;
                    ev.type = adapter::OrderEventType::SNAPSHOT;
                    if (ord.client_order_id[0]) ev.client_order_id = ord.client_order_id;
                    if (ord.order_id[0]) ev.venue_order_id = ord.order_id;
                    if (ord.symbol[0]) ev.symbol = ord.symbol;
                    ev.side = static_cast<int8_t>(order_side_from_str(ord.side));
                    ev.filled_qty = ord.filled;
                    if (ord.size > 0.0 && ord.filled >= 0.0) {
                        double rem = ord.size - ord.filled;
                        if (rem > 0.0) ev.remaining_qty = rem;
                    }
                    if (ord.avg_price > 0.0) ev.avg_price = ord.avg_price;
                    else if (ord.price > 0.0) ev.avg_price = ord.price;
                    ev.ts_local_cycles = ord.ts_local_cycles ? static_cast<int64_t>(ord.ts_local_cycles)
                                                  : static_cast<int64_t>(now);
                    order_handler::on_order_event(ev, nullptr);
                }
            }
        }
    }

    return ok;
}

} // namespace startup
