#pragma once
// =============================================================================
// Market Data Helpers - Consolidates Quote/Trade Emission Logic
// =============================================================================
//
// PHASE 1 CONSOLIDATION: Reduces ~110 lines of duplicated code across adapters.
//
// Usage:
//   #include "market_data_helpers.h"
//
//   // Instead of 8 lines of quote setup + emission:
//   md::emit_quote(adapter, sym_sv, entry, bid, bid_size, ask, ask_size);
//
//   // Instead of 6 lines of trade setup + emission:
//   md::emit_trade(adapter, sym_sv, entry, price, size, is_buy);
//

#include "venue/venue_types.h"
#include "utils/timer.h"

namespace adapter {
namespace md {

// =============================================================================
// Quote Emission Helper
// =============================================================================
// Consolidates the pattern:
//   venue_quote_t quote{};
//   adapter.init_quote(quote, sym, entry);
//   quote.bid = bid; quote.bid_size = bid_size;
//   quote.ask = ask; quote.ask_size = ask_size;
//   quote.ts_local_cycles = tsc_cycles();
//   adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);

// Timestamp batching: pass ts_cycles=0 to use local cycles internally, or pass pre-computed cycles timestamp
template<typename Adapter>
[[gnu::always_inline]]
inline void emit_quote(Adapter& adapter,
                       std::string_view symbol,
                       const SymbolEntry* entry,
                       double bid, double bid_size,
                       double ask, double ask_size,
                       uint64_t ts_cycles = 0) {
    auto& state = adapter.get_state();
    if (!state.cb_quote) [[unlikely]] return;

    venue_quote_t quote{};
    adapter.init_quote(quote, symbol, entry);
    quote.source = VENUE_QUOTE_SOURCE_WS;
    quote.bid = bid;
    quote.bid_size = bid_size;
    quote.ask = ask;
    quote.ask_size = ask_size;
    quote.ts_local_cycles = ts_cycles ? ts_cycles : tsc_cycles();
    state.cb_quote(&quote, state.cb_quote_user);
}

// Overload for string symbol (copies to std::string_view)
template<typename Adapter>
[[gnu::always_inline]]
inline void emit_quote(Adapter& adapter,
                       const std::string& symbol,
                       const SymbolEntry* entry,
                       double bid, double bid_size,
                       double ask, double ask_size,
                       uint64_t ts_cycles = 0) {
    emit_quote(adapter, std::string_view(symbol), entry, bid, bid_size, ask, ask_size, ts_cycles);
}

// =============================================================================
// Trade Emission Helper
// =============================================================================
// Consolidates the pattern:
//   venue_trade_t trade{};
//   adapter.init_trade(trade, sym, entry);
//   trade.price = price;
//   trade.size = size;
//   trade.is_buy = is_buy ? 1 : 0;
//   trade.ts_local_cycles = tsc_cycles();
//   adapter.state_.cb_trade(&trade, adapter.state_.cb_trade_user);

// Timestamp batching: pass ts_cycles=0 to use local cycles internally, or pass pre-computed cycles timestamp
template<typename Adapter>
[[gnu::always_inline]]
inline void emit_trade(Adapter& adapter,
                       std::string_view symbol,
                       const SymbolEntry* entry,
                       double price, double size, bool is_buy,
                       uint64_t ts_cycles = 0) {
    auto& state = adapter.get_state();
    if (!state.cb_trade) [[unlikely]] return;

    venue_trade_t trade{};
    adapter.init_trade(trade, symbol, entry);
    trade.price = price;
    trade.size = size;
    trade.is_buy = is_buy ? 1 : 0;
    trade.ts_local_cycles = ts_cycles ? ts_cycles : tsc_cycles();
    state.cb_trade(&trade, state.cb_trade_user);
}

// Overload for string symbol
template<typename Adapter>
[[gnu::always_inline]]
inline void emit_trade(Adapter& adapter,
                       const std::string& symbol,
                       const SymbolEntry* entry,
                       double price, double size, bool is_buy,
                       uint64_t ts_cycles = 0) {
    emit_trade(adapter, std::string_view(symbol), entry, price, size, is_buy, ts_cycles);
}

// =============================================================================
// Quote from Book Helper
// =============================================================================
// Consolidates the pattern for emitting BBO from an updated orderbook:
//   const auto& updated = book.front();
//   if (updated.ready && !updated.bids_empty() && !updated.asks_empty()) {
//       adapter.init_quote(quote, sym, entry);
//       quote.bid = updated.best_bid_price();
//       quote.bid_size = updated.best_bid_size();
//       quote.ask = updated.best_ask_price();
//       quote.ask_size = updated.best_ask_size();
//       quote.ts_local_cycles = tsc_cycles();
//       adapter.state_.cb_quote(&quote, adapter.state_.cb_quote_user);
//   }

// Timestamp batching: pass ts_cycles=0 to use local cycles internally, or pass pre-computed timestamp
template<typename Adapter, typename Book>
[[gnu::always_inline]]
inline bool emit_quote_from_book(Adapter& adapter,
                                 std::string_view symbol,
                                 const SymbolEntry* entry,
                                 const Book& book,
                                 uint64_t ts_cycles = 0) {
    auto& state = adapter.get_state();
    if (!state.cb_quote) [[unlikely]] return false;
    if (!book.ready || book.bids_empty() || book.asks_empty()) [[unlikely]] return false;

    venue_quote_t quote{};
    adapter.init_quote(quote, symbol, entry);
    quote.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
    quote.bid = book.best_bid_price();
    quote.bid_size = book.best_bid_size();
    quote.ask = book.best_ask_price();
    quote.ask_size = book.best_ask_size();
    quote.ts_local_cycles = ts_cycles ? ts_cycles : tsc_cycles();
    state.cb_quote(&quote, state.cb_quote_user);
    return true;
}

// Overload for string symbol
template<typename Adapter, typename Book>
[[gnu::always_inline]]
inline bool emit_quote_from_book(Adapter& adapter,
                                 const std::string& symbol,
                                 const SymbolEntry* entry,
                                 const Book& book,
                                 uint64_t ts_cycles = 0) {
    return emit_quote_from_book(adapter, std::string_view(symbol), entry, book, ts_cycles);
}

}  // namespace md
}  // namespace adapter
