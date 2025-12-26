/**
 * order_event_bus_test.cpp - Test the new per-venue order event bus system
 *
 * Tests:
 * 1. Basic publish/drain for each venue
 * 2. Fee calculation fallback
 * 3. OrderStateStore integration
 * 4. PositionTracker integration
 * 5. Handler logging
 * 6. Statistics tracking
 *
 * Build:
 *   clang++ -std=c++20 -O2 -I.. -o order_event_bus_test \
 *       order_event_bus_test.cpp \
 *       ../adapters/order_event_bus/order_event_bus_core.cpp \
 *       ../infra/tsc_timer.cpp
 */

#include "../adapters/order_event_bus/order_event_bus_core.h"
#include "../adapters/binance/order_event_bus_binance.h"
#include "../adapters/okx/order_event_bus_okx.h"
#include "../adapters/bybit/order_event_bus_bybit.h"
#include "../adapters/kraken/order_event_bus_kraken.h"
#include "../adapters/coinbase/order_event_bus_coinbase.h"
#include "../adapters/gateio/order_event_bus_gateio.h"
#include "../adapters/kucoin/order_event_bus_kucoin.h"
#include "../adapters/order_event_bus/order_state_store.h"
#include "../adapters/order_event_bus/position_tracker.h"
#include "../adapters/order_event_bus/order_event_handler.h"

#include <cstdio>
#include <cassert>
#include <cmath>
#include <thread>
#include <chrono>

// Test counters
static int tests_passed = 0;
static int tests_failed = 0;

#define TEST(name) printf("\n=== TEST: %s ===\n", name)
#define ASSERT(cond, msg) do { \
    if (!(cond)) { \
        printf("  FAIL: %s (line %d)\n", msg, __LINE__); \
        tests_failed++; \
        return; \
    } else { \
        printf("  PASS: %s\n", msg); \
        tests_passed++; \
    } \
} while(0)

#define ASSERT_EQ(a, b, msg) ASSERT((a) == (b), msg)
#define ASSERT_NEAR(a, b, eps, msg) ASSERT(std::abs((a) - (b)) < (eps), msg)

// =============================================================================
// Test: OrderEvent struct size and alignment
// =============================================================================
void test_struct_layout() {
    TEST("OrderEvent struct layout");

    ASSERT_EQ(sizeof(order_bus::OrderEvent), 192, "OrderEvent is 192 bytes (3 cache lines)");
    ASSERT_EQ(alignof(order_bus::OrderEvent), 64, "OrderEvent is 64-byte aligned");

    order_bus::OrderEvent ev{};
    ASSERT_EQ(ev.venue_id, -1, "Default venue_id is -1");
    ASSERT_EQ(static_cast<int>(ev.type), static_cast<int>(order_bus::EventType::PENDING),
              "Default type is PENDING");
    ASSERT_EQ(ev.side, 0, "Default side is 0 (unknown)");
}

// =============================================================================
// Test: Fee calculation
// =============================================================================
void test_fee_calculation() {
    TEST("Fee calculation utility");

    // Test fee calculation: price=100, qty=1, fee=10bps -> 0.1
    // 10 bps = 0.10% = 0.001, so 100 * 1 * 0.001 = 0.1
    double fee = order_bus::fee::calculate(100.0, 1.0, 10.0);
    ASSERT_NEAR(fee, 0.1, 0.0001, "Fee calc: 100*1*0.001 = 0.1");

    // Test with different bps values
    double fee2 = order_bus::fee::calculate(50000.0, 0.1, 10.0);
    ASSERT_NEAR(fee2, 5.0, 0.001, "Fee calc: 50000*0.1*0.001 = 5.0");
}

// =============================================================================
// Test: String conversion functions
// =============================================================================
void test_str_functions() {
    TEST("str:: conversion functions");

    ASSERT(strcmp(order_bus::str::venue(order_bus::VENUE_BINANCE), "binance") == 0,
           "venue(0) = binance");
    ASSERT(strcmp(order_bus::str::venue(order_bus::VENUE_KUCOIN), "kucoin") == 0,
           "venue(6) = kucoin");

    ASSERT(strcmp(order_bus::str::event_type(order_bus::EventType::FILLED), "FILLED") == 0,
           "event_type(FILLED) = FILLED");
    ASSERT(strcmp(order_bus::str::event_type(order_bus::EventType::PARTIAL_CANCELED), "PARTIAL_CANCELED") == 0,
           "event_type(PARTIAL_CANCELED) = PARTIAL_CANCELED");

    ASSERT(strcmp(order_bus::str::side_short(1), "B") == 0, "side_short(1) = B");
    ASSERT(strcmp(order_bus::str::side_short(-1), "S") == 0, "side_short(-1) = S");
    ASSERT(strcmp(order_bus::str::side_short(0), "?") == 0, "side_short(0) = ?");
}

// =============================================================================
// Test: Status parsing from venue strings
// =============================================================================
void test_status_parsing() {
    TEST("Status parsing from venue strings");

    // Binance
    ASSERT(order_bus::status::from_binance("NEW") == order_bus::EventType::ACKED,
           "Binance NEW -> ACKED");
    ASSERT(order_bus::status::from_binance("PARTIALLY_FILLED") == order_bus::EventType::PARTIAL,
           "Binance PARTIALLY_FILLED -> PARTIAL");
    ASSERT(order_bus::status::from_binance("FILLED") == order_bus::EventType::FILLED,
           "Binance FILLED -> FILLED");

    // OKX
    ASSERT(order_bus::status::from_okx("live") == order_bus::EventType::ACKED,
           "OKX live -> ACKED");
    ASSERT(order_bus::status::from_okx("filled") == order_bus::EventType::FILLED,
           "OKX filled -> FILLED");

    // Bybit
    ASSERT(order_bus::status::from_bybit("New") == order_bus::EventType::ACKED,
           "Bybit New -> ACKED");
    ASSERT(order_bus::status::from_bybit("PartiallyFilledCanceled") == order_bus::EventType::PARTIAL_CANCELED,
           "Bybit PartiallyFilledCanceled -> PARTIAL_CANCELED");
}

// =============================================================================
// Test: Basic publish and drain
// =============================================================================
static int drain_count = 0;
static order_bus::OrderEvent last_event;

void test_callback(const order_bus::OrderEvent& ev, void* /*user*/) {
    drain_count++;
    last_event = ev;
}

void test_publish_drain() {
    TEST("Publish and drain");

    // Set callback
    order_bus::set_callback(test_callback, nullptr);
    drain_count = 0;

    // Publish from each venue (commission from API is required)
    order_bus::binance::publish_fill("cid_bn1", "vid_bn1", "BTCUSDT", 1, 0.1, 50000.0, 5.0);
    order_bus::okx::publish_fill("cid_okx1", "vid_okx1", "BTC-USDT", -1, 0.2, 49000.0, 9.8);
    order_bus::bybit::publish_fill("cid_bb1", "vid_bb1", "BTCUSDT", 1, 0.3, 51000.0, 15.3);

    // Drain
    size_t drained = order_bus::drain_all(64);
    ASSERT_EQ(drained, 3, "Drained 3 events");
    ASSERT_EQ(drain_count, 3, "Callback called 3 times");

    // Check stats
    ASSERT_EQ(order_bus::binance::published(), 1, "Binance published 1");
    ASSERT_EQ(order_bus::okx::published(), 1, "OKX published 1");
    ASSERT_EQ(order_bus::bybit::published(), 1, "Bybit published 1");
}

// =============================================================================
// Test: Commission passthrough (fees come from API)
// =============================================================================
void test_commission_passthrough() {
    TEST("Commission passthrough from API");

    order_bus::set_callback(test_callback, nullptr);
    drain_count = 0;

    // Publish with commission from API (required parameter)
    double api_commission = 130.0;  // Simulated fee from Kraken API
    order_bus::kraken::publish_fill("cid_kr1", "vid_kr1", "XBTUSD", 1, 1.0, 50000.0, api_commission);

    order_bus::drain_all(64);

    ASSERT_NEAR(last_event.commission, 130.0, 0.001, "Commission passed through correctly");
    ASSERT_EQ(last_event.venue_id, order_bus::VENUE_KRAKEN, "Last event is from Kraken");
}

// =============================================================================
// Test: OrderStateStore
// =============================================================================
void test_order_state_store() {
    TEST("OrderStateStore");

    auto& store = order_bus::get_order_store();

    // Create an order
    auto* state = store.create_order(order_bus::VENUE_BINANCE, "test_cid_1", "ETHUSDT", 1, 10.0);
    ASSERT(state != nullptr, "Order created");
    ASSERT(state->status == order_bus::OrderStatus::PENDING, "Initial status is PENDING");
    ASSERT_NEAR(state->original_qty, 10.0, 0.001, "Original qty is 10");

    // Apply ACK event
    order_bus::OrderEvent ack_ev{};
    ack_ev.venue_id = order_bus::VENUE_BINANCE;
    ack_ev.type = order_bus::EventType::ACKED;
    order_bus::copy_str("test_cid_1", ack_ev.client_order_id, sizeof(ack_ev.client_order_id));
    order_bus::copy_str("exchange_oid_1", ack_ev.venue_order_id, sizeof(ack_ev.venue_order_id));
    ack_ev.ts_local = timer::mono_ns();

    store.apply_event(ack_ev);
    ASSERT(state->status == order_bus::OrderStatus::ACKED, "Status is ACKED after ack event");

    // Apply FILL event
    order_bus::OrderEvent fill_ev{};
    fill_ev.venue_id = order_bus::VENUE_BINANCE;
    fill_ev.type = order_bus::EventType::FILLED;
    order_bus::copy_str("test_cid_1", fill_ev.client_order_id, sizeof(fill_ev.client_order_id));
    fill_ev.filled_qty = 10.0;
    fill_ev.avg_price = 2000.0;
    fill_ev.commission = 2.0;
    fill_ev.ts_local = timer::mono_ns();

    store.apply_event(fill_ev);
    ASSERT(state->status == order_bus::OrderStatus::FILLED, "Status is FILLED after fill event");
    ASSERT_NEAR(state->filled_qty, 10.0, 0.001, "Filled qty is 10");
    ASSERT_NEAR(state->commission, 2.0, 0.001, "Commission accumulated");
}

// =============================================================================
// Test: PositionTracker
// =============================================================================
void test_position_tracker() {
    TEST("PositionTracker");

    auto& tracker = order_bus::get_position_tracker();
    tracker.reset();  // Start fresh

    // Buy 1 BTC at 50000
    tracker.apply_fill(order_bus::VENUE_BINANCE, "BTCUSDT", 1, 1.0, 50000.0, 5.0);

    double net = tracker.net_qty(order_bus::VENUE_BINANCE, "BTCUSDT");
    ASSERT_NEAR(net, 1.0, 0.001, "Net position is 1.0 after buy");

    // Sell 0.5 BTC at 51000 (partial close, realize profit)
    tracker.apply_fill(order_bus::VENUE_BINANCE, "BTCUSDT", -1, 0.5, 51000.0, 2.5);

    net = tracker.net_qty(order_bus::VENUE_BINANCE, "BTCUSDT");
    ASSERT_NEAR(net, 0.5, 0.001, "Net position is 0.5 after partial sell");

    // Realized P&L: (51000 - 50000) * 0.5 = 500
    double pnl = tracker.total_realized_pnl(order_bus::VENUE_BINANCE);
    ASSERT_NEAR(pnl, 500.0, 0.1, "Realized PnL is 500 after profitable partial close");

    double comm = tracker.total_commission(order_bus::VENUE_BINANCE);
    ASSERT_NEAR(comm, 7.5, 0.001, "Total commission is 7.5 (5 + 2.5)");
}

// =============================================================================
// Test: Connection events
// =============================================================================
void test_connection_events() {
    TEST("Connection events (disconnect/reconnect)");

    order_bus::set_callback(test_callback, nullptr);
    drain_count = 0;

    order_bus::coinbase::publish_disconnect();
    order_bus::coinbase::publish_reconnect();

    size_t drained = order_bus::drain_venue(order_bus::VENUE_COINBASE, 64);
    ASSERT_EQ(drained, 2, "Drained 2 connection events");
}

// =============================================================================
// Test: Venue-specific publish functions
// =============================================================================
void test_all_venues() {
    TEST("All venue publish functions");

    order_bus::set_callback(nullptr, nullptr);  // Don't need callback

    // Reset stats by draining
    order_bus::drain_all(1024);

    // Each venue publishes different event types
    order_bus::binance::publish_ack("bn_ack", "vid1", "BTCUSDT", 1);
    order_bus::okx::publish_partial("okx_part", "vid2", "ETH-USDT", -1, 5.0, 2000.0, 2.0, 2000.0, 5.0, 0.5);
    order_bus::bybit::publish_partial_canceled("bb_pc", "vid3", "BTCUSDT", 1, 0.5, 50000.0, 25.0);
    order_bus::kraken::publish_canceled("kr_can", "vid4", "XBTUSD", -1, 0.0);
    order_bus::coinbase::publish_expired("cb_exp", "vid5", "BTC-USD", 1);
    order_bus::gateio::publish_reject("gt_rej", 1001, "BTC_USDT", -1);
    order_bus::kucoin::publish_fill("kc_fill", "vid7", "BTC-USDT", 1, 0.1, 50000.0, 5.0);

    size_t total = order_bus::drain_all(64);
    ASSERT_EQ(total, 7, "All 7 venues published successfully");

    printf("  Published: binance=%llu, okx=%llu, bybit=%llu, kraken=%llu, coinbase=%llu, gateio=%llu, kucoin=%llu\n",
           (unsigned long long)order_bus::binance::published(),
           (unsigned long long)order_bus::okx::published(),
           (unsigned long long)order_bus::bybit::published(),
           (unsigned long long)order_bus::kraken::published(),
           (unsigned long long)order_bus::coinbase::published(),
           (unsigned long long)order_bus::gateio::published(),
           (unsigned long long)order_bus::kucoin::published());
}

// =============================================================================
// Test: Handler integration
// =============================================================================
void test_handler() {
    TEST("Handler integration");

    // Install handler with logging
    order_bus::HandlerConfig cfg{};
    cfg.log_all_events = true;
    cfg.log_fills = true;
    cfg.update_order_state = true;
    cfg.update_positions = true;
    order_bus::install_handler(cfg);

    // Publish a fill and drain (should log and update stores)
    order_bus::gateio::publish_fill("handler_test", "gt_vid", "BTC_USDT", 1, 0.01, 55000.0, 1.1);

    size_t drained = order_bus::drain_all(64);
    ASSERT_EQ(drained, 1, "Handler drained 1 event");

    // Check position was updated
    double net = order_bus::get_position_tracker().net_qty(order_bus::VENUE_GATEIO, "BTC_USDT");
    ASSERT_NEAR(net, 0.01, 0.0001, "Position updated by handler");
}

// =============================================================================
// Main
// =============================================================================
int main() {
    printf("======================================\n");
    printf("Order Event Bus Test Suite\n");
    printf("======================================\n");

    test_struct_layout();
    test_fee_calculation();
    test_str_functions();
    test_status_parsing();
    test_publish_drain();
    test_commission_passthrough();
    test_order_state_store();
    test_position_tracker();
    test_connection_events();
    test_all_venues();
    test_handler();

    printf("\n======================================\n");
    printf("Results: %d passed, %d failed\n", tests_passed, tests_failed);
    printf("======================================\n");

    return tests_failed > 0 ? 1 : 0;
}
