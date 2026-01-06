#pragma once
// =============================================================================
// OrderBook Handler - Template for Orderbook Update Processing
// =============================================================================
//
// PHASE 2 CONSOLIDATION: Reduces ~400+ lines of duplicated orderbook logic.
//
// Common logic abstracted:
//   - Mutex locking for book access
//   - Sequence gap detection
//   - Snapshot/delta handling
//   - Double-buffer write operations
//   - BBO emission from updated book
//   - Resync triggering on gaps
//
// Usage:
//   #include "orderbook/orderbook_handler.h"
//
//   // In your adapter's handle_message:
//   orderbook::handle_update(
//       adapter,
//       symbol,
//       entry,
//       is_snapshot,
//       update_id,
//       prev_update_id,        // -1 if not available
//       bids_range,            // Iterable of [price, qty] levels
//       asks_range,
//       [](auto& iter) { /* extract px, qty from level */ }
//   );
//

#include "orderbook/hft_orderbook.h"
#include "market_data_helpers.h"
#include "utils/timer.h"
#include <mutex>
#include <string>
#include <string_view>

#if USE_SLOT_ORDERBOOK
#include "ticks/tick_convert.h"
#include "ticks/tick_sizes.h"
#endif

namespace adapter {
namespace orderbook {

// =============================================================================
// Update Result - What happened during the update
// =============================================================================
enum class UpdateResult {
    OK,            // Update applied successfully
    RESYNC_NEEDED, // Sequence gap detected, need resync
    NO_EMIT,       // Update applied but no quote emitted (book not ready)
    SKIPPED        // No callback registered
};

// =============================================================================
// Orderbook Update Handler
// =============================================================================
// Handles the common pattern across all adapters:
//   1. Lock books_mtx
//   2. Get or create book for symbol
//   3. Check sequence numbers (from front buffer)
//   4. If gap detected, clear book and request resync
//   5. Otherwise, apply updates to back buffer
//   6. Swap buffers (end_write)
//   7. Emit quote from updated book

template<typename Adapter>
struct OrderBookUpdater {
    Adapter& adapter_;
    std::string symbol_;
    const SymbolEntry* entry_;
    bool is_snapshot_;
    uint64_t update_id_;
    int64_t prev_update_id_;  // -1 if not available

    bool emit_quote_ = false;
    bool need_resync_ = false;
    venue_quote_t quote_{};

    OrderBookUpdater(Adapter& adapter, std::string_view symbol, const SymbolEntry* entry,
                     bool is_snapshot, uint64_t update_id, int64_t prev_update_id = -1)
        : adapter_(adapter)
        , symbol_(symbol)
        , entry_(entry)
        , is_snapshot_(is_snapshot)
        , update_id_(update_id)
        , prev_update_id_(prev_update_id)
    {}

    // Check sequence and prepare for update
    // Returns false if resync needed (caller should not apply updates)
    bool begin_update(hft::HftOrderBook& book) {
        const auto& front = book.front();

        // Sequence gap detection (venue-agnostic logic)
        if (!is_snapshot_ && prev_update_id_ >= 0) {
            // OKX-style: prevSeqId should match current update_id
            if (!front.ready || front.update_id == 0 ||
                static_cast<uint64_t>(prev_update_id_) != front.update_id) {
                need_resync_ = true;
                book.clear();
                return false;
            }
        } else if (!is_snapshot_ && update_id_ > 0) {
            // Bybit-style: update_id should be sequential
            if (!front.ready || front.update_id == 0) {
                need_resync_ = true;
                book.clear();
                return false;
            }
            if (update_id_ <= front.update_id || update_id_ != front.update_id + 1) {
                need_resync_ = true;
                book.clear();
                return false;
            }
        }

        return true;
    }

    // Apply updates to the book and finalize
    // LevelParser: lambda(level) -> (price, qty)
    template<typename BidsRange, typename AsksRange, typename LevelParser>
    void apply_updates(hft::HftOrderBook& book,
                       BidsRange&& bids,
                       AsksRange&& asks,
                       LevelParser&& parse_level) {
        auto& back = book.begin_write();

        if (is_snapshot_) [[unlikely]] {
            back.bids.clear();
            back.asks.clear();
        }

#if USE_SLOT_ORDERBOOK
        // Slot-based: get tick info and convert prices to ticks
        const char* canonical = entry_ ? entry_->canonical : symbol_.c_str();
        tick::TickInfo info = tick::get_info(canonical);
        if (!info.supported) info = tick::get_info(symbol_.c_str());
        if (info.supported) {
            back.set_tick_info(info);
            book.set_tick_info(info);
        }

        for (auto& lvl : bids) {
            auto [px, qty] = parse_level(lvl);
            if (info.supported) {
                back.set_bid(tick::bid_to_tick(px, info.tick_recip), qty);
            }
        }
        for (auto& lvl : asks) {
            auto [px, qty] = parse_level(lvl);
            if (info.supported) {
                back.set_ask(tick::ask_to_tick(px, info.tick_recip), qty);
            }
        }
#else
        for (auto& lvl : bids) {
            auto [px, qty] = parse_level(lvl);
            if (is_snapshot_) [[unlikely]] {
                if (qty > 0.0) back.update_bid(px, qty);
            } else {
                back.update_bid(px, qty);  // qty=0 means delete
            }
        }
        for (auto& lvl : asks) {
            auto [px, qty] = parse_level(lvl);
            if (is_snapshot_) [[unlikely]] {
                if (qty > 0.0) back.update_ask(px, qty);
            } else {
                back.update_ask(px, qty);  // qty=0 means delete
            }
        }
#endif

        if (is_snapshot_) [[unlikely]] {
            back.ready = true;
        }
        if (update_id_ > 0) {
            back.update_id = update_id_;
        }

        book.end_write();

        // Check if we should emit quote
        const auto& updated = book.front();
        if (adapter_.state_.cb_quote && updated.ready &&
            !updated.bids_empty() && !updated.asks_empty()) [[likely]] {
            adapter_.init_quote(quote_, symbol_, entry_);
            quote_.source = VENUE_QUOTE_SOURCE_SYNTHETIC;
            quote_.bid = updated.best_bid_price();
            quote_.bid_size = updated.best_bid_size();
            quote_.ask = updated.best_ask_price();
            quote_.ask_size = updated.best_ask_size();
            quote_.ts_local = tsc_cycles();
            emit_quote_ = true;
        }
    }

    // Call after releasing lock to emit quote or trigger resync
    void finalize(const char* resync_reason) {
        if (need_resync_) {
            adapter_.request_book_resync(resync_reason, symbol_.c_str());
        } else if (emit_quote_) [[likely]] {
            adapter_.state_.cb_quote(&quote_, adapter_.state_.cb_quote_user);
        }
    }
};

// =============================================================================
// Convenience function for common case
// =============================================================================
// Full orderbook update handler in one call

template<typename Adapter, typename BidsRange, typename AsksRange, typename LevelParser>
UpdateResult handle_update(
    Adapter& adapter,
    std::string_view symbol,
    const SymbolEntry* entry,
    bool is_snapshot,
    uint64_t update_id,
    int64_t prev_update_id,
    BidsRange&& bids,
    AsksRange&& asks,
    LevelParser&& parse_level,
    const char* resync_reason = "seq_gap"
) {
    if (!adapter.state_.cb_quote) [[unlikely]] {
        return UpdateResult::SKIPPED;
    }

    OrderBookUpdater<Adapter> updater(adapter, symbol, entry, is_snapshot, update_id, prev_update_id);

    // HOT PATH: O(1) book access via instrument_id - NO LOCK, NO HASH
    hft::HftOrderBook* book_ptr = nullptr;
    if (entry) [[likely]] {
        book_ptr = adapter.state_.get_book_fast(entry->instrument_id);
    }
    if (!book_ptr) [[unlikely]] {
        std::lock_guard<std::mutex> lock(adapter.state_.books_mtx);
        std::string sym(symbol);
        book_ptr = &adapter.state_.get_or_create_book(sym);
    }
    auto& book = *book_ptr;

    {
        if (!updater.begin_update(book)) {
            // Need resync - call finalize
        } else {
            updater.apply_updates(book, std::forward<BidsRange>(bids),
                                  std::forward<AsksRange>(asks),
                                  std::forward<LevelParser>(parse_level));
        }
    }

    updater.finalize(resync_reason);

    if (updater.need_resync_) return UpdateResult::RESYNC_NEEDED;
    if (updater.emit_quote_) return UpdateResult::OK;
    return UpdateResult::NO_EMIT;
}

}  // namespace orderbook
}  // namespace adapter
