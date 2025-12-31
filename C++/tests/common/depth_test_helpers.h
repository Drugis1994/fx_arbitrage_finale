#pragma once
/**
 * depth_test_helpers.h - Common utilities for depth/orderbook testing
 *
 * Provides helper functions for creating and printing order book snapshots
 * in tests. Use these instead of duplicating the logic in each test file.
 */

#include "trading/execution/depth_simulator.h"
#include <cstdio>

namespace test_helpers {

/**
 * Create a depth snapshot with specified bid/ask levels.
 * Caller is responsible for calling depth_snapshot_destroy() when done.
 */
inline depth_snapshot_t* create_book(
    int n_bids, const double* bid_px, const double* bid_qty,
    int n_asks, const double* ask_px, const double* ask_qty,
    int max_levels = 20) {

    depth_snapshot_t* snap = depth_snapshot_create(max_levels);
    snap->ready = 1;
    snap->n_bids = n_bids;
    snap->n_asks = n_asks;

    for (int i = 0; i < n_bids; ++i) {
        snap->bids[i].price = bid_px[i];
        snap->bids[i].quantity = bid_qty[i];
    }
    for (int i = 0; i < n_asks; ++i) {
        snap->asks[i].price = ask_px[i];
        snap->asks[i].quantity = ask_qty[i];
    }
    return snap;
}

// Alias for backward compatibility
inline depth_snapshot_t* make_book(
    int n_bids, const double* bid_px, const double* bid_qty,
    int n_asks, const double* ask_px, const double* ask_qty) {
    return create_book(n_bids, bid_px, bid_qty, n_asks, ask_px, ask_qty);
}

/**
 * Print a depth snapshot in a readable format.
 */
inline void print_book(const char* name, const depth_snapshot_t* s) {
    printf("\n%s:\n", name);
    printf("  ASKS:\n");
    for (int i = static_cast<int>(s->n_asks) - 1; i >= 0; --i)
        printf("    [%d] %.4f @ %.6f\n", i, s->asks[i].quantity, s->asks[i].price);
    printf("  ----- spread -----\n");
    printf("  BIDS:\n");
    for (size_t i = 0; i < s->n_bids; ++i)
        printf("    [%zu] %.4f @ %.6f\n", i, s->bids[i].quantity, s->bids[i].price);
}

/**
 * Print a depth snapshot with a title header.
 */
inline void print_book_titled(const char* title, const depth_snapshot_t* s) {
    printf("\n=== %s ===\n", title);
    print_book("", s);
}

}  // namespace test_helpers

// Expose in global namespace for backward compatibility with existing tests
using test_helpers::create_book;
using test_helpers::make_book;
using test_helpers::print_book;
