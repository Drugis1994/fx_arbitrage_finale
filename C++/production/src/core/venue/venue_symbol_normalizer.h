#pragma once

#include <string>
#include <string_view>

// =============================================================================
// Unified Symbol Normalization
// =============================================================================
// Consolidates all symbol conversion logic in one place:
// - Canonical form: "BASE/QUOTE" (uppercase, slash separator)
// - Venue-specific formats: BTCUSDT (binance), BTC-USDT (coinbase), XBT/USD (kraken)
// - Currency aliases: XBT→BTC, ETH2→ETH, etc.

// Known venue identifiers (for to_venue/from_venue)
constexpr const char* VENUE_BINANCE = "binance";
constexpr const char* VENUE_KRAKEN = "kraken";
constexpr const char* VENUE_KRAKEN_WS = "kraken_ws";
constexpr const char* VENUE_COINBASE = "coinbase";
constexpr const char* VENUE_BYBIT = "bybit";
constexpr const char* VENUE_OKX = "okx";
constexpr const char* VENUE_GATEIO = "gateio";
constexpr const char* VENUE_KUCOIN = "kucoin";

// -----------------------------------------------------------------------------
// Core Functions
// -----------------------------------------------------------------------------

// Convert any symbol format to canonical "BASE/QUOTE" form.
// Handles: "BTCUSDT", "btc-usdt", "BTC_USDT", "BTC/USDT", "XBT/USD"
// Returns empty string on failure.
std::string sym_to_canonical(std::string_view sym);

// Convert canonical symbol to venue-specific format.
// Examples:
//   sym_to_venue("BTC/USDT", "binance")  → "BTCUSDT"
//   sym_to_venue("BTC/USDT", "coinbase") → "BTC-USDT"
//   sym_to_venue("BTC/USD", "kraken")    → "XBTUSD"
std::string sym_to_venue(std::string_view canonical, std::string_view venue);

// Convert venue-specific symbol to canonical form.
// Examples:
//   sym_from_venue("BTCUSDT", "binance")   → "BTC/USDT"
//   sym_from_venue("BTC-USDT", "coinbase") → "BTC/USDT"
//   sym_from_venue("XBT/USD", "kraken")    → "BTC/USD"
std::string sym_from_venue(std::string_view venue_sym, std::string_view venue);

// -----------------------------------------------------------------------------
// Utility Functions
// -----------------------------------------------------------------------------

// Parse symbol into base and quote currencies.
// Returns true if successful, false if not a valid pair.
bool sym_parse(std::string_view sym, std::string& base, std::string& quote);

// Normalize a single currency code (handles aliases).
// Examples: "xbt" → "BTC", "eth2" → "ETH", "btc" → "BTC"
std::string ccy_normalize(std::string_view ccy);
