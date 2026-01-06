#pragma once

#include "risk/risk_controller.h"

#ifdef __cplusplus
extern "C" {
#endif

// Register per-venue symbol limits (canonical symbol, e.g., "BTC/USDT")
void symbol_limits_register(int venue_id, const char *canonical, const symbol_limits_t *limits);

// Lookup per-venue symbol limits; returns false if not found (out is defaulted)
bool symbol_limits_lookup(int venue_id, const char *canonical, symbol_limits_t *out);

// Default limits (conservative)
symbol_limits_t symbol_limits_default(void);

#ifdef __cplusplus
}
#endif
