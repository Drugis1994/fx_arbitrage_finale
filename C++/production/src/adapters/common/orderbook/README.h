#pragma once
// =============================================================================
// ORDERBOOK IMPLEMENTATIONS - SELECTION GUIDE
// =============================================================================
//
// This directory contains 4 orderbook implementations optimized for different
// use cases. Choose based on your latency requirements and threading model.
//
// =============================================================================
// QUICK REFERENCE
// =============================================================================
//
// | Implementation     | Latency     | Use Case                              |
// |--------------------|-------------|---------------------------------------|
// | HftOrderBook       | ~15-50ns    | Hot-path tick processing, pair arb    |
// | SlotOrderBook      | ~30ns       | High-frequency snapshots, tick-based  |
// | FlatOrderbook      | ~200ns      | Simple order tracking, backtesting    |
// | OrderbookHandler   | N/A         | Template for WS message parsing       |
//
// =============================================================================
// 1. HftOrderBook (hft_orderbook.h)
// =============================================================================
//
// WHEN TO USE:
//   - Hot-path tick processing where latency matters (arbitrage bots)
//   - Multiple trading threads need concurrent read access
//   - You need both BBO and full depth in different threads
//
// FEATURES:
//   - Double-buffered: readers never block writers
//   - SeqLock for lock-free BBO reads (~15ns)
//   - Pre-computed top 10 levels
//   - SoA layout for cache efficiency
//   - Integrates with FlatOrderbook (trading/) for T3 pair arb
//
// THREAD SAFETY:
//   - Single writer (WebSocket thread)
//   - Multiple concurrent readers (trading threads)
//   - Readers NEVER block, even during updates
//
// EXAMPLE:
//   HftOrderBook book;
//   // Writer (WS thread):
//   auto& back = book.begin_write();
//   back.set_bid(100.0, 1.5);
//   book.end_write();
//
//   // Reader (trading thread):
//   const auto& front = book.front();
//   double best_bid = front.best_bid();
//
// =============================================================================
// 2. SlotOrderBook (slot_orderbook.h)
// =============================================================================
//
// WHEN TO USE:
//   - Extreme latency requirements (<30ns per update)
//   - Integer tick-based price levels (avoids FP comparison issues)
//   - Single-threaded orderbook updates only
//
// FEATURES:
//   - Pre-allocated slots: ZERO heap allocation on hot path
//   - Linear scan: cache-hot N=50 beats any hashmap
//   - Integer ticks: deterministic price comparisons
//   - memmove-based insert/remove: predictable latency
//
// LIMITATIONS:
//   - Single writer only (wrap with HftOrderBook for multi-reader)
//   - Fixed max depth (default 50 levels)
//   - Requires tick size conversion
//
// EXAMPLE:
//   SlotOrderBook<50> bids;
//   bids.set_level(tick_price, quantity);
//   auto [px, qty] = bids.best();
//
// =============================================================================
// 3. FlatOrderbook (flat_orderbook.h)
// =============================================================================
//
// WHEN TO USE:
//   - Simple order tracking without extreme latency requirements
//   - Backtesting and simulation
//   - When you need std::map-like API with better cache performance
//
// FEATURES:
//   - boost::flat_map: contiguous memory, 2-5x better cache perf
//   - Drop-in replacement for std::map<double, double>
//   - Pre-reserved capacity to avoid hot-path reallocations
//
// LATENCY:
//   - ~200ns per update (still fast, but not HFT-grade)
//   - Good for order tracking, not tick processing
//
// EXAMPLE:
//   flat_book::bids_t bids;
//   flat_book::asks_t asks;
//   flat_book::reserve_levels(bids, asks, 100);
//   flat_book::update_bid(bids, 100.0, 1.5);
//
// =============================================================================
// 4. OrderbookHandler (orderbook_handler.h)
// =============================================================================
//
// WHEN TO USE:
//   - Implementing a new exchange adapter
//   - Need common logic for snapshot/delta handling
//   - Want automatic sequence gap detection and resync
//
// PURPOSE:
//   - NOT a storage class - this is a processing template
//   - Consolidates ~400 lines of duplicated adapter code
//   - Provides consistent behavior across all exchange adapters
//
// FEATURES:
//   - Mutex locking for book access
//   - Sequence gap detection
//   - Snapshot vs delta handling
//   - Double-buffer write orchestration
//   - BBO emission from updated book
//   - Automatic resync triggering on gaps
//
// EXAMPLE:
//   orderbook::handle_update(
//       adapter, symbol, entry,
//       is_snapshot, update_id, prev_id,
//       bids_range, asks_range,
//       [](auto& lvl) { return std::pair{px, qty}; }
//   );
//
// =============================================================================
// ARCHITECTURAL NOTES
// =============================================================================
//
// Trading System Flow:
//
//   [WebSocket] --> [HftOrderBook.begin_write()] --> [back buffer]
//        |                                              |
//        |                                              v
//        |                                      [HftOrderBook.end_write()]
//        |                                              |
//        v                                              v
//   [Trading Thread] <-- [HftOrderBook.front()] <-- [front buffer]
//        |
//        v
//   [pair_eval.h] <-- reads BBO for arbitrage calculations
//
// Memory Layout (HftOrderBook):
//
//   +-------------------+-------------------+
//   | Front Buffer      | Back Buffer       |
//   | (readers)         | (writer)          |
//   +-------------------+-------------------+
//   | TopLevels (seqlock protected)         |
//   +---------------------------------------+
//   | FlatOrderbook (for T3 pair arb)       |
//   +---------------------------------------+
//
// =============================================================================
