#include "test_framework.h"

#include "core/runtime/runtime.h"
#include "core/utils/timer.h"
#include "core/venue/venue_stream.h"
#include "core/venue/venue_types.h"
#include "risk/balance_cache.h"
#include "instrument_registry.h"
#include "trading_bot.h"

#include <atomic>
#include <cstring>

extern "C" bool venue_is_healthy(int /*venue_id*/) {
    return true;
}

namespace {

struct FakeVenueState {
    venue_stream_t stream{};
    double taker_fee_bps = 10.0;
    double maker_fee_bps = 5.0;
    std::atomic<int> async_calls{0};
    std::atomic<int> sync_calls{0};
    std::atomic<uint64_t> next_order_id{1};
    bool partial_on_first = false;
};

static FakeVenueState* fake_state(venue_stream_t* self) {
    return self ? static_cast<FakeVenueState*>(self->state) : nullptr;
}

static double fake_get_taker_fee_bps(venue_stream_t* self) {
    FakeVenueState* st = fake_state(self);
    return st ? st->taker_fee_bps : 0.0;
}

static double fake_get_maker_fee_bps(venue_stream_t* self) {
    FakeVenueState* st = fake_state(self);
    return st ? st->maker_fee_bps : 0.0;
}

static int fake_get_depth_snapshot(venue_stream_t* /*self*/, const char* /*symbol*/,
                                   venue_depth_level_t* bids, size_t* n_bids,
                                   venue_depth_level_t* asks, size_t* n_asks,
                                   size_t max_levels) {
    if (!bids || !asks || max_levels == 0)
        return -1;
    bids[0].price = 1.0;
    bids[0].size = 1000.0;
    asks[0].price = 1.0;
    asks[0].size = 1000.0;
    if (n_bids) *n_bids = 1;
    if (n_asks) *n_asks = 1;
    return 0;
}

static async_order_t* fake_place_market_async(venue_stream_t* self, const char* /*symbol*/,
                                              const char* /*side*/, double size,
                                              on_async_order_cb cb, void* user) {
    FakeVenueState* st = fake_state(self);
    if (!st)
        return nullptr;

    int call_num = st->async_calls.fetch_add(1, std::memory_order_relaxed) + 1;

    async_order_t* order = new async_order_t{};
    order->id = st->next_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = self->venue_id;
    order->submit_time_cycles = ticks_now_cycles();
    order->complete_time_cycles = order->submit_time_cycles + ticks_ns_to_cycles(1000000ULL);
    order->fill.price = 0.0005;  // price doesn't need to be realistic for the test
    if (call_num == 1 && !st->partial_on_first) {
        order->fill.size = size;
        order->status.store(ASYNC_ORDER_FILLED, std::memory_order_release);
    } else {
        order->fill.size = size * 0.5;  // partial fill to trigger unwind
        order->error_msg = "Partial fill";
        order->status.store(ASYNC_ORDER_PARTIAL, std::memory_order_release);
    }

    if (cb) {
        cb(order, user);
    }

    return order;
}

static void fake_free_async_order(venue_stream_t* /*self*/, async_order_t* order) {
    delete order;
}

static int fake_place_market(venue_stream_t* self, const char* /*symbol*/, const char* /*side*/,
                             double size, venue_fill_t* out_fill) {
    FakeVenueState* st = fake_state(self);
    if (st)
        st->sync_calls.fetch_add(1, std::memory_order_relaxed);
    if (out_fill) {
        out_fill->price = 1.0;
        out_fill->size = size;
    }
    return 0;
}

static void init_fake_venue(FakeVenueState* st, int venue_id) {
    memset(st, 0, sizeof(*st));
    st->taker_fee_bps = 10.0;
    st->maker_fee_bps = 5.0;
    st->stream.name = "fake";
    st->stream.venue_id = venue_id;
    st->stream.get_taker_fee_bps = fake_get_taker_fee_bps;
    st->stream.get_maker_fee_bps = fake_get_maker_fee_bps;
    st->stream.get_depth_snapshot = fake_get_depth_snapshot;
    st->stream.place_market_async = fake_place_market_async;
    st->stream.free_async_order = fake_free_async_order;
    st->stream.place_market = fake_place_market;
    st->stream.state = st;
}

}  // namespace

int main() {
    TEST_HEADER("Async Unwind Test (Partial Fill)");
    TestResults results;
    (void)tsc_init();

    const int venue_id = 1;
    const char* instruments[] = {"USD/BTC", "BTC/ETH", "ETH/USD"};
    runtime_ctx* rt = runtime_create(instruments, 3, "USD");
    if (!rt) {
        results.fail("runtime_create");
        results.summary();
        return results.exit_code();
    }

    if (!runtime_register_venue_with_start(rt, venue_id, "USD", instruments, 3)) {
        results.fail("runtime_register_venue_with_start");
        runtime_destroy(rt);
        results.summary();
        return results.exit_code();
    }
    runtime_seal_venues(rt);

    instrument_registry* ireg = instrument_registry_create();
    instrument_register_pair(ireg, venue_id, "USD/BTC", "USD/BTC");
    instrument_register_pair(ireg, venue_id, "BTC/ETH", "BTC/ETH");
    instrument_register_pair(ireg, venue_id, "ETH/USD", "ETH/USD");

    int usd = runtime_get_ccy_index(rt, "USD");
    int btc = runtime_get_ccy_index(rt, "BTC");
    int eth = runtime_get_ccy_index(rt, "ETH");

    // Push both directions so exit planning and runtime_venue_best succeed.
    uint64_t now_cycles = ticks_now_cycles();
    runtime_push_tick_by_indices(rt, usd, btc, venue_id, 0.0005, 0.0006, now_cycles);
    runtime_push_tick_by_indices(rt, btc, usd, venue_id, 2000.0, 2100.0, now_cycles);
    runtime_push_tick_by_indices(rt, btc, eth, venue_id, 15.0, 16.0, now_cycles);
    runtime_push_tick_by_indices(rt, eth, btc, venue_id, 0.06, 0.07, now_cycles);
    runtime_push_tick_by_indices(rt, eth, usd, venue_id, 2000.0, 2010.0, now_cycles);
    runtime_push_tick_by_indices(rt, usd, eth, venue_id, 0.00049, 0.0005, now_cycles);

    FakeVenueState venue{};
    init_fake_venue(&venue, venue_id);

    TradingConfig cfg = trading_config_default();
    cfg.max_notional_start = 100.0;
    cfg.max_slip_bps = 0.0;
    cfg.max_exit_slip_bps = 0.0;
    cfg.max_snap_age_ms = 1000.0;
    cfg.print_decisions = false;

    auto run_case = [&](const char* name, bool partial_first) {
        venue.async_calls.store(0, std::memory_order_relaxed);
        venue.sync_calls.store(0, std::memory_order_relaxed);
        venue.next_order_id.store(1, std::memory_order_relaxed);
        venue.partial_on_first = partial_first;

        TradingBot bot{};
        if (!trading_bot_init(&bot, rt, "USD", &cfg, &venue.stream, venue_id, ireg)) {
            results.fail("trading_bot_init");
            return;
        }

        uint64_t now = ticks_now_cycles();
        balance_cache_update(venue_id, "USD", 100000.0, 0.0, now);
        balance_cache_update(venue_id, "BTC", 100000.0, 0.0, now);
        balance_cache_update(venue_id, "ETH", 100000.0, 0.0, now);

        int started = trading_bot_start_triangle_async(&bot, btc, eth, 0, 0, 0, 1, 50.0);
        results.check(started == 1, name);

        for (int i = 0; i < 5 && trading_bot_is_executing(&bot); ++i) {
            trading_bot_tick_async(&bot);
        }

        results.check(venue.async_calls.load(std::memory_order_relaxed) > 0,
                      "async order submitted");
        results.check(venue.sync_calls.load(std::memory_order_relaxed) > 0,
                      "unwind exit placed");
        results.check(!trading_bot_is_executing(&bot),
                      "execution returns idle after unwind");

        trading_bot_cleanup(&bot);
    };

    run_case("start async triangle (L2 partial)", false);
    run_case("start async triangle (L1 partial)", true);
    instrument_registry_destroy(ireg);
    runtime_destroy(rt);

    results.summary();
    return results.exit_code();
}
