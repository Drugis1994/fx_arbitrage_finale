// apps/events/venue_id_mapper.h - Robust bidirectional venue ID mapping
#pragma once
/**
 * VenueIdMapper - Professional bidirectional mapping between ID systems
 *
 * Problem: We have two venue ID systems that must interoperate:
 *   1. order_bus IDs (0-indexed enum): VENUE_BINANCE=0, VENUE_OKX=1, etc.
 *   2. config IDs (1-indexed from JSON): binance=1, okx=2, etc.
 *
 * This class provides:
 *   - Compile-time initialization to INVALID state (not 0!)
 *   - Bidirectional lookup: order_bus_id ↔ config_id
 *   - Name-based lookup with O(1) hash
 *   - Validation and error checking
 *   - Thread-safe after initialization
 */

#include "adapters/order_event_bus/order_event_types.h"
#include "core/config/params.h"
#include <array>
#include <string_view>
#include <cstring>

namespace order_handler {

// Invalid ID sentinel - never a valid venue ID
inline constexpr int VENUE_ID_INVALID = -1;

/**
 * VenueIdMapper - Singleton for venue ID translation
 *
 * Usage:
 *   // At startup (in Run.cpp):
 *   VenueIdMapper::instance().register_venue("binance", 1);
 *   VenueIdMapper::instance().register_venue("okx", 2);
 *
 *   // At runtime:
 *   int cfg_id = VenueIdMapper::instance().to_config_id(order_bus::VENUE_BINANCE);  // → 1
 *   int bus_id = VenueIdMapper::instance().to_order_bus_id(1);  // → 0
 */
class VenueIdMapper {
public:
    static constexpr int MAX_VENUES = order_bus::VENUE_COUNT;
    // NOTE: Uses params::buffers::MAX_VENUES - see core/config/params.h
    static constexpr int MAX_CONFIG_ID = params::buffers::MAX_VENUES;  // Config IDs typically 1-7

    // Singleton access (thread-safe in C++11+)
    static VenueIdMapper& instance() {
        static VenueIdMapper mapper;
        return mapper;
    }

    // =========================================================================
    // Registration (call at startup)
    // =========================================================================

    /**
     * Register a venue with its config ID.
     * Maps: name → order_bus_id, order_bus_id ↔ config_id
     *
     * @param name      Venue name (e.g., "binance")
     * @param config_id Config ID from JSON (e.g., 1)
     * @return true if registration succeeded
     */
    bool register_venue(std::string_view name, int config_id) {
        int bus_id = name_to_order_bus_id(name);
        if (bus_id == VENUE_ID_INVALID) {
            return false;  // Unknown venue name
        }
        if (config_id < 0 || config_id >= MAX_CONFIG_ID) {
            return false;  // Config ID out of range
        }

        // Store bidirectional mapping
        order_bus_to_config_[bus_id] = config_id;
        if (config_id < MAX_CONFIG_ID) {
            config_to_order_bus_[config_id] = bus_id;
            if (config_to_health_[config_id] == VENUE_ID_INVALID &&
                next_health_index_ < params::health::MAX_VENUES) {
                config_to_health_[config_id] = next_health_index_++;
            }
        }
        return true;
    }

    /**
     * Reset all mappings to invalid state.
     * Call before re-registering (e.g., config reload).
     */
    void reset() {
        order_bus_to_config_.fill(VENUE_ID_INVALID);
        config_to_order_bus_.fill(VENUE_ID_INVALID);
        config_to_health_.fill(VENUE_ID_INVALID);
        next_health_index_ = 0;
    }

    // =========================================================================
    // Lookup (call at runtime)
    // =========================================================================

    /**
     * Convert order_bus ID to config ID.
     * @return Config ID, or VENUE_ID_INVALID if not mapped
     */
    [[nodiscard]] int to_config_id(int order_bus_id) const noexcept {
        if (order_bus_id < 0 || order_bus_id >= MAX_VENUES) {
            return VENUE_ID_INVALID;
        }
        return order_bus_to_config_[order_bus_id];
    }

    /**
     * Convert config ID to order_bus ID.
     * @return order_bus ID, or VENUE_ID_INVALID if not mapped
     */
    [[nodiscard]] int to_order_bus_id(int config_id) const noexcept {
        if (config_id < 0 || config_id >= MAX_CONFIG_ID) {
            return VENUE_ID_INVALID;
        }
        return config_to_order_bus_[config_id];
    }

    /**
     * Convert config ID to health index (0..n_venues-1) based on registration order.
     * @return health index, or VENUE_ID_INVALID if not mapped
     */
    [[nodiscard]] int to_health_id(int config_id) const noexcept {
        if (config_id < 0 || config_id >= MAX_CONFIG_ID) {
            return VENUE_ID_INVALID;
        }
        return config_to_health_[config_id];
    }

    /**
     * Check if an order_bus ID is registered.
     */
    [[nodiscard]] bool is_registered(int order_bus_id) const noexcept {
        return to_config_id(order_bus_id) != VENUE_ID_INVALID;
    }

    // =========================================================================
    // Static utilities (no instance needed)
    // =========================================================================

    /**
     * Convert venue name to order_bus ID.
     * This is a static mapping based on the order_bus::VenueId enum.
     * @return order_bus ID, or VENUE_ID_INVALID if unknown
     */
    static int name_to_order_bus_id(std::string_view name) noexcept {
        // O(1) dispatch based on first character + length
        // All venue names have unique (first_char, length) pairs
        if (name.empty()) return VENUE_ID_INVALID;

        switch (name[0]) {
            case 'b':
                if (name == "binance") return order_bus::VENUE_BINANCE;
                if (name == "bybit")   return order_bus::VENUE_BYBIT;
                break;
            case 'o':
                if (name == "okx")     return order_bus::VENUE_OKX;
                break;
            case 'k':
                if (name == "kraken")  return order_bus::VENUE_KRAKEN;
                if (name == "kucoin")  return order_bus::VENUE_KUCOIN;
                break;
            case 'c':
                if (name == "coinbase") return order_bus::VENUE_COINBASE;
                break;
            case 'g':
                if (name == "gateio")  return order_bus::VENUE_GATEIO;
                break;
        }
        return VENUE_ID_INVALID;
    }

    /**
     * Convert order_bus ID to venue name.
     */
    static const char* order_bus_id_to_name(int order_bus_id) noexcept {
        return order_bus::str::venue(order_bus_id);
    }

private:
    // Private constructor - use instance()
    VenueIdMapper() {
        reset();  // Initialize all to VENUE_ID_INVALID
    }

    // Prevent copying
    VenueIdMapper(const VenueIdMapper&) = delete;
    VenueIdMapper& operator=(const VenueIdMapper&) = delete;

    // Bidirectional mapping arrays
    std::array<int, MAX_VENUES> order_bus_to_config_;
    std::array<int, MAX_CONFIG_ID> config_to_order_bus_;
    std::array<int, MAX_CONFIG_ID> config_to_health_;
    int next_health_index_{0};
};

// =============================================================================
// Convenience functions (for backward compatibility and simpler syntax)
// =============================================================================

/**
 * Map order_bus venue ID to config venue ID.
 * Returns the original ID if not mapped (for backward compatibility).
 */
inline int map_order_bus_venue_id(int order_bus_id) noexcept {
    int config_id = VenueIdMapper::instance().to_config_id(order_bus_id);
    return (config_id != VENUE_ID_INVALID) ? config_id : order_bus_id;
}

/**
 * Get order_bus ID from venue name.
 */
inline int order_bus_id_from_name(std::string_view name) noexcept {
    return VenueIdMapper::name_to_order_bus_id(name);
}

}  // namespace order_handler
