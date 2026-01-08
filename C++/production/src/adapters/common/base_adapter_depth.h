#pragma once
// base_adapter_depth.h - Depth snapshot methods for BaseAdapter
// Split from base_adapter.h for better organization
//
// This file is included by base_adapter.h and provides:
// - submit_depth_image()
// - get_depth_snapshot()

// NOTE: This file is meant to be included inside the BaseAdapter template class
// It uses state_, derived() etc. from the parent class

public:
    // =========================================================================
    // Depth Snapshot (shared implementation)
    // =========================================================================
    void submit_depth_image(const char *symbol, const venue_depth_level_t *bids, size_t n_bids,
                            const venue_depth_level_t *asks, size_t n_asks) {
        std::string venue_sym = derived().symbol_to_venue(symbol);

        const auto* entry = state_.sym_cache.lookup(venue_sym);
        if (!entry) return;

        // O(1) book access by instrument_id (no lock)
        hft::HftOrderBook* book_ptr = state_.get_book_fast(entry->instrument_id);
        if (!book_ptr) return;

        // Update book using HftOrderBook batch update (handles double-buffering)
        std::vector<std::pair<double, double>> bid_updates, ask_updates;
        bid_updates.reserve(n_bids);
        ask_updates.reserve(n_asks);

        for (size_t i = 0; i < n_bids; ++i) {
            bid_updates.emplace_back(bids[i].price, bids[i].size);
        }
        for (size_t i = 0; i < n_asks; ++i) {
            ask_updates.emplace_back(asks[i].price, asks[i].size);
        }

        book_ptr->batch_update(bid_updates, ask_updates, true /* is_snapshot */);
    }

    int get_depth_snapshot(const char *symbol, venue_depth_level_t *bids, size_t *n_bids,
                           venue_depth_level_t *asks, size_t *n_asks, size_t max_levels) {
        std::string venue_sym = derived().symbol_to_venue(symbol);

        const auto* entry = state_.sym_cache.lookup(venue_sym);
        if (!entry) {
            *n_bids = 0;
            *n_asks = 0;
            return -1;
        }

        // Fast path: try lock-free top levels first (covers most sizing needs)
        hft::HftOrderBook* book_ptr = state_.get_book_fast(entry->instrument_id);
        if (!book_ptr) {
            *n_bids = 0;
            *n_asks = 0;
            return -1;
        }

        if (!book_ptr->is_ready()) {
            *n_bids = 0;
            *n_asks = 0;
            return -1;
        }

        // If max_levels == 1, use BBO fast path (avoids top-level copy)
        if (max_levels <= 1) {
            double bid = 0.0, bid_size = 0.0, ask = 0.0, ask_size = 0.0;
            if (!book_ptr->read_bbo(bid, bid_size, ask, ask_size)) {
                *n_bids = 0;
                *n_asks = 0;
                return -1;
            }
            bids[0].price = bid;
            bids[0].size = bid_size;
            asks[0].price = ask;
            asks[0].size = ask_size;
            *n_bids = (bid > 0.0) ? 1 : 0;
            *n_asks = (ask > 0.0) ? 1 : 0;
            return 0;
        }

        // If max_levels <= TOP_LEVELS, use lock-free seqlock path
        if (max_levels <= hft::TOP_LEVELS) {
            hft::TopLevels top;
            if (!book_ptr->read_top_levels(top)) {
                *n_bids = 0;
                *n_asks = 0;
                return -1;
            }

            size_t bi = std::min(static_cast<size_t>(top.bid_count), max_levels);
            for (size_t i = 0; i < bi; ++i) {
                bids[i].price = top.bid_prices[i];
                bids[i].size = top.bid_sizes[i];
            }
            *n_bids = bi;

            size_t ai = std::min(static_cast<size_t>(top.ask_count), max_levels);
            for (size_t i = 0; i < ai; ++i) {
                asks[i].price = top.ask_prices[i];
                asks[i].size = top.ask_sizes[i];
            }
            *n_asks = ai;

            return 0;
        }

        // Full depth path: read from front buffer (still lock-free due to double-buffer)
        const hft::FullBook& book = book_ptr->front();

        size_t bi = std::min(static_cast<size_t>(book.bids.count), max_levels);
        for (size_t i = 0; i < bi; ++i) {
            bids[i].price = book.bids.levels[i].price;
            bids[i].size = book.bids.levels[i].qty;
        }
        *n_bids = bi;

        size_t ai = std::min(static_cast<size_t>(book.asks.count), max_levels);
        for (size_t i = 0; i < ai; ++i) {
            asks[i].price = book.asks.levels[i].price;
            asks[i].size = book.asks.levels[i].qty;
        }
        *n_asks = ai;

        return 0;
    }
