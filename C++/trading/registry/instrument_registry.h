#pragma once
#include <stddef.h>

#ifdef __cplusplus
extern "C"
{
#endif

    // Opaque registry mapping canonical symbols to per-venue aliases.
    typedef struct instrument_registry instrument_registry;

    // Create/destroy registry.
    instrument_registry *instrument_registry_create(void);
    void instrument_registry_destroy(instrument_registry *reg);

    // Normalize a symbol to canonical form (e.g., "btc-usdt" -> "BTC/USDT").
    // Returns out on success, NULL on failure.
    const char *instrument_canonicalize(const char *symbol, char *out, size_t out_sz);

    // Register a mapping from canonical -> venue-specific symbol for a venue_id.
    // Both canonical and venue_symbol are copied internally.
    void instrument_register_pair(instrument_registry *reg, int venue_id, const char *canonical, const char *venue_symbol);

    // Lookup the venue-specific symbol for a canonical name. Returns NULL if missing.
    // inverted=1 swaps base/quote for lookup before falling back.
    const char *instrument_to_venue_dir(const instrument_registry *reg, int venue_id, const char *canonical, int inverted);

#ifdef __cplusplus
}
#endif
