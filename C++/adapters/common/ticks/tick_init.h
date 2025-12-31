#pragma once
// =============================================================================
// Tick Init - Startup Initialization for Tick Table
// =============================================================================
//
// Call once at application startup to populate tick/lot sizes from REST APIs.
//
// Usage:
//   #include "ticks/tick_init.h"
//
//   int main() {
//       // Initialize tick table (blocks until complete)
//       tick_init::init("configs/instrument_lists");
//
//       // Now tick::get_info(venue_id, symbol) works with accurate values
//       auto info = tick::get_info(1, "BTCUSDT");
//   }
//

#include "ticks/tick_table.h"
#include "ticks/tick_fetcher.h"
#include <filesystem>
#include <iostream>
#include <thread>
#include <vector>
#include <future>

namespace tick_init {

// =============================================================================
// VENUE FILE MAPPING
// =============================================================================

struct VenueFile {
    uint8_t venue_id;
    const char* filename;
};

constexpr VenueFile VENUE_FILES[] = {
    {tick_table::BINANCE,  "binance.txt"},
    {tick_table::BYBIT,    "bybit.txt"},
    {tick_table::OKX,      "okx.txt"},
    {tick_table::COINBASE, "coinbase.txt"},
    {tick_table::KRAKEN,   "kraken.txt"},
    {tick_table::GATEIO,   "gateio.txt"},
    {tick_table::KUCOIN,   "kucoin.txt"},
};

// =============================================================================
// INITIALIZATION
// =============================================================================

/**
 * Initialize tick table from instrument list files and REST APIs.
 *
 * @param instrument_lists_dir  Path to directory containing venue .txt files
 * @param http_fetcher          Function to fetch HTTP GET requests
 * @param parallel              Fetch from venues in parallel (default: true)
 * @return Number of symbols loaded, -1 on error
 */
inline int init(
    const std::string& instrument_lists_dir,
    tick_fetcher::HttpFetcher http_fetcher,
    bool parallel = true
) {
    namespace fs = std::filesystem;

    std::cerr << "[tick_init] Loading instrument lists from: " << instrument_lists_dir << "\n";

    // Step 1: Load symbols from instrument list files
    auto& table = tick_table::TickTable::instance();
    int files_loaded = 0;

    for (const auto& vf : VENUE_FILES) {
        fs::path filepath = fs::path(instrument_lists_dir) / vf.filename;
        if (fs::exists(filepath)) {
            if (table.load_symbols(filepath.string(), vf.venue_id)) {
                std::cerr << "[tick_init] Loaded symbols from: " << vf.filename << "\n";
                ++files_loaded;
            }
        }
    }

    if (files_loaded == 0) {
        std::cerr << "[tick_init] WARNING: No instrument list files found\n";
    }

    // Step 2: Fetch tick/lot sizes from REST APIs
    std::cerr << "[tick_init] Fetching tick sizes from REST APIs...\n";

    [[maybe_unused]] int total_symbols = 0;

    if (parallel) {
        // Parallel fetch for all venues
        std::vector<std::future<int>> futures;
        for (const auto& vf : VENUE_FILES) {
            futures.push_back(std::async(std::launch::async, [&, vid = vf.venue_id]() {
                return tick_fetcher::fetch_venue_ticks(vid, http_fetcher);
            }));
        }

        for (auto& f : futures) {
            int count = f.get();
            if (count > 0) total_symbols += count;
        }
    } else {
        // Sequential fetch
        for (const auto& vf : VENUE_FILES) {
            int count = tick_fetcher::fetch_venue_ticks(vf.venue_id, http_fetcher);
            if (count > 0) total_symbols += count;
        }
    }

    table.set_initialized();

    std::cerr << "[tick_init] Initialization complete: "
              << table.count_supported() << " supported / "
              << table.count_all() << " total symbols\n";

    return static_cast<int>(table.count_supported());
}

/**
 * Check if tick table is initialized.
 */
inline bool is_initialized() {
    return tick_table::TickTable::instance().is_initialized();
}

/**
 * Get initialization stats.
 */
inline std::pair<size_t, size_t> get_stats() {
    auto& table = tick_table::TickTable::instance();
    return {table.count_supported(), table.count_all()};
}

}  // namespace tick_init