#pragma once
// =============================================================================
// Tick Table - Dynamic Instrument Configuration via REST + Hashmap
// =============================================================================
//
// DESIGN: Startup fetch + hashmap for O(1) lookup
//   - Reads symbols from configs/instrument_lists/{venue}.txt
//   - Fetches tick/lot sizes from venue REST APIs at startup
//   - Stores in hashmap: key = (venue_id << 56) | hash(symbol)
//   - Provides O(1) lookup via get_info(venue_id, symbol)
//
// FAIL-CLOSED: Unknown symbols return supported=false
//
// Usage:
//   // At startup (once)
//   tick_table::init("configs/instrument_lists");
//
//   // Runtime lookup
//   auto info = tick_table::get_info(venue_id, "BTCUSDT");
//   if (!info.supported) return;  // DO NOT TRADE
//

#include <cstdint>
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>
#include <mutex>
#include <fstream>
#include <sstream>
#include <atomic>
#include "core/config/params.h"

namespace tick_table {

// =============================================================================
// TICK ENTRY STRUCTURE
// =============================================================================

struct TickEntry {
    double tick_size = 0.0;    // Minimum price increment
    double tick_recip = 0.0;   // 1/tick_size for fast conversion
    double lot_size = 0.0;     // Minimum quantity increment
    double lot_recip = 0.0;    // 1/lot_size for fast conversion
    bool supported = false;    // false = FAIL-CLOSED
};

// =============================================================================
// VENUE IDS (must match your venue_id assignments)
// =============================================================================

// IMPORTANT: These MUST match config.optimized.json venue IDs!
enum VenueId : uint8_t {
    BINANCE  = 1,
    OKX      = 2,
    KRAKEN   = 3,   // Was incorrectly 4
    COINBASE = 4,   // Was incorrectly 3
    BYBIT    = 5,
    GATEIO   = 6,
    KUCOIN   = 7,
};

// =============================================================================
// HASH FUNCTION (FNV-1A)
// =============================================================================

namespace detail {

// FNV-1a constants from params.h
constexpr uint64_t FNV_OFFSET = params::tuning::FNV_OFFSET;
constexpr uint64_t FNV_PRIME = params::tuning::FNV_PRIME;

inline uint64_t fnv1a(const char* str) noexcept {
    uint64_t hash = FNV_OFFSET;
    while (*str) {
        hash ^= static_cast<uint64_t>(*str++);
        hash *= FNV_PRIME;
    }
    return hash;
}

inline uint64_t fnv1a(std::string_view sv) noexcept {
    uint64_t hash = FNV_OFFSET;
    for (char c : sv) {
        hash ^= static_cast<uint64_t>(c);
        hash *= FNV_PRIME;
    }
    return hash;
}

// Composite key: venue_id in top 8 bits, symbol hash in lower 56 bits
inline uint64_t make_key(uint8_t venue_id, std::string_view symbol) noexcept {
    return (static_cast<uint64_t>(venue_id) << 56) | (fnv1a(symbol) & 0x00FFFFFFFFFFFFFFULL);
}

}  // namespace detail

// =============================================================================
// TICK TABLE STORAGE (thread-safe singleton)
// =============================================================================

class TickTable {
public:
    static TickTable& instance() {
        static TickTable inst;
        return inst;
    }

    // Load symbols from instrument list file
    // Format: BASE/QUOTE per line, headers start with #!
    bool load_symbols(const std::string& filepath, uint8_t venue_id) {
        std::ifstream file(filepath);
        if (!file.is_open()) return false;

        std::string line;
        while (std::getline(file, line)) {
            // Skip empty lines and headers
            if (line.empty() || line[0] == '#') continue;

            // Trim whitespace
            size_t start = line.find_first_not_of(" \t\r\n");
            size_t end = line.find_last_not_of(" \t\r\n");
            if (start == std::string::npos) continue;

            std::string symbol = line.substr(start, end - start + 1);
            if (symbol.empty()) continue;

            // Register symbol as pending (will be populated by REST fetch)
            uint64_t key = detail::make_key(venue_id, symbol);
            std::lock_guard<std::mutex> lock(mtx_);
            // Insert with supported=false until REST fetch populates it
            if (entries_.find(key) == entries_.end()) {
                entries_[key] = TickEntry{};  // supported=false by default
                pending_symbols_[venue_id].push_back(symbol);
            }
        }
        return true;
    }

    // Set tick info for a symbol (called after REST fetch)
    void set_info(uint8_t venue_id, std::string_view symbol,
                  double tick_size, double lot_size) {
        uint64_t key = detail::make_key(venue_id, symbol);
        std::lock_guard<std::mutex> lock(mtx_);
        entries_[key] = TickEntry{
            tick_size,
            tick_size > 0 ? 1.0 / tick_size : 0.0,
            lot_size,
            lot_size > 0 ? 1.0 / lot_size : 0.0,
            true  // Now supported
        };
    }

    // O(1) lookup
    TickEntry get_info(uint8_t venue_id, std::string_view symbol) const {
        uint64_t key = detail::make_key(venue_id, symbol);
        std::lock_guard<std::mutex> lock(mtx_);
        auto it = entries_.find(key);
        if (it != entries_.end()) {
            return it->second;
        }
        return TickEntry{};  // supported=false
    }

    // Get pending symbols for a venue (for REST fetcher)
    std::vector<std::string> get_pending_symbols(uint8_t venue_id) {
        std::lock_guard<std::mutex> lock(mtx_);
        auto it = pending_symbols_.find(venue_id);
        if (it != pending_symbols_.end()) {
            return it->second;
        }
        return {};
    }

    // Clear pending after fetch
    void clear_pending(uint8_t venue_id) {
        std::lock_guard<std::mutex> lock(mtx_);
        pending_symbols_.erase(venue_id);
    }

    // Check if initialized
    bool is_initialized() const { return initialized_.load(); }
    void set_initialized() { initialized_.store(true); }

    // Get count of supported symbols
    size_t count_supported() const {
        std::lock_guard<std::mutex> lock(mtx_);
        size_t count = 0;
        for (const auto& [k, v] : entries_) {
            if (v.supported) ++count;
        }
        return count;
    }

    // Get count of all registered symbols
    size_t count_all() const {
        std::lock_guard<std::mutex> lock(mtx_);
        return entries_.size();
    }

private:
    TickTable() = default;
    ~TickTable() = default;
    TickTable(const TickTable&) = delete;
    TickTable& operator=(const TickTable&) = delete;

    mutable std::mutex mtx_;
    std::unordered_map<uint64_t, TickEntry> entries_;
    std::unordered_map<uint8_t, std::vector<std::string>> pending_symbols_;
    std::atomic<bool> initialized_{false};
};

// =============================================================================
// CONVENIENCE FUNCTIONS
// =============================================================================

// Get tick info (main API)
inline TickEntry get_info(uint8_t venue_id, std::string_view symbol) {
    return TickTable::instance().get_info(venue_id, symbol);
}

// Check if symbol is supported
inline bool is_supported(uint8_t venue_id, std::string_view symbol) {
    return TickTable::instance().get_info(venue_id, symbol).supported;
}

// =============================================================================
// QUANTITY ROUNDING (copied from tick_sizes.h for compatibility)
// =============================================================================

inline double round_qty_down(double qty, double lot_recip) noexcept {
    return static_cast<double>(static_cast<int64_t>(qty * lot_recip)) / lot_recip;
}

inline double round_qty(double qty, double lot_recip) noexcept {
    return static_cast<double>(static_cast<int64_t>(qty * lot_recip + 0.5)) / lot_recip;
}

// =============================================================================
// PRICE ROUNDING (side-correct)
// =============================================================================

// Round bid DOWN to tick (conservative for buying)
inline double round_bid(double price, double tick_recip) noexcept {
    return static_cast<double>(static_cast<int64_t>(price * tick_recip)) / tick_recip;
}

// Round ask UP to tick (conservative for selling)
inline double round_ask(double price, double tick_recip) noexcept {
    return static_cast<double>(static_cast<int64_t>(price * tick_recip + 0.999999999)) / tick_recip;
}

}  // namespace tick_table