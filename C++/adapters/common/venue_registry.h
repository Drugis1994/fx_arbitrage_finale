#pragma once
// venue_registry.h - Centralized venue configuration registry
// Eliminates duplicate venue-specific constants across adapters

#include <string_view>
#include <cstdint>

namespace adapter {

// =============================================================================
// Venue IDs (0-based for array indexing, matches order_event_types.h)
// NOTE: These are DIFFERENT from config.json venue IDs (1-based)!
//       Config: binance=1, okx=2, kraken=3, coinbase=4, bybit=5, gateio=6, kucoin=7
//       Array:  binance=0, okx=1, kraken=2, bybit=3, coinbase=4, gateio=5, kucoin=6
// =============================================================================
enum class VenueId : int {
    Binance = 0,
    OKX = 1,
    Kraken = 2,
    Bybit = 3,
    Coinbase = 4,
    GateIO = 5,
    KuCoin = 6,
    Count = 7
};

// =============================================================================
// Venue Configuration - Static compile-time config per venue
// =============================================================================
struct VenueConfig {
    const char* name;
    const char* display_name;

    // REST API
    const char* rest_base_url;
    const char* fee_endpoint;
    const char* exchange_info_endpoint;
    const char* balances_endpoint;

    // WebSocket
    const char* ws_public_url;
    const char* ws_private_url;
    const char* ws_ping_payload;
    int ws_ping_interval_sec;

    // Default fees (bps) - used when API fails
    double default_maker_fee_bps;
    double default_taker_fee_bps;

    // Rate limiting
    int rest_rate_per_sec;
    int ws_rate_per_sec;

    // Authentication type
    enum class AuthType { None, HmacSha256, HmacSha256Base64, Ed25519 };
    AuthType auth_type;

    // Response parsing hints
    const char* fee_maker_path;   // JSON path to maker fee (e.g., "result.list[0].makerFeeRate")
    const char* fee_taker_path;   // JSON path to taker fee
    const char* success_code;     // Expected success code (e.g., "0", "200", "ok")
};

// =============================================================================
// Venue Registry - Get config by ID
// =============================================================================
constexpr VenueConfig VENUE_CONFIGS[] = {
    // Binance (index 0 = VenueId::Binance)
    {
        .name = "binance",
        .display_name = "Binance",
        .rest_base_url = "https://api.binance.com",
        .fee_endpoint = "/api/v3/account",
        .exchange_info_endpoint = "/api/v3/exchangeInfo",
        .balances_endpoint = "/api/v3/account",
        .ws_public_url = "wss://stream.binance.com:9443/ws",
        .ws_private_url = "wss://stream.binance.com:9443/ws",
        .ws_ping_payload = "",
        .ws_ping_interval_sec = 180,
        .default_maker_fee_bps = 10.0,
        .default_taker_fee_bps = 10.0,
        .rest_rate_per_sec = 20,
        .ws_rate_per_sec = 5,
        .auth_type = VenueConfig::AuthType::HmacSha256,
        .fee_maker_path = "makerCommission",
        .fee_taker_path = "takerCommission",
        .success_code = ""
    },
    // OKX (index 1 = VenueId::OKX)
    {
        .name = "okx",
        .display_name = "OKX",
        .rest_base_url = "https://www.okx.com",
        .fee_endpoint = "/api/v5/account/trade-fee?instType=SPOT",
        .exchange_info_endpoint = "/api/v5/public/instruments?instType=SPOT",
        .balances_endpoint = "/api/v5/account/balance",
        .ws_public_url = "wss://ws.okx.com:8443/ws/v5/public",
        .ws_private_url = "wss://ws.okx.com:8443/ws/v5/private",
        .ws_ping_payload = "ping",
        .ws_ping_interval_sec = 25,
        .default_maker_fee_bps = 8.0,
        .default_taker_fee_bps = 10.0,
        .rest_rate_per_sec = 20,
        .ws_rate_per_sec = 20,
        .auth_type = VenueConfig::AuthType::HmacSha256Base64,
        .fee_maker_path = "data[0].maker",
        .fee_taker_path = "data[0].taker",
        .success_code = "0"
    },
    // Kraken (index 2 = VenueId::Kraken)
    {
        .name = "kraken",
        .display_name = "Kraken",
        .rest_base_url = "https://api.kraken.com",
        .fee_endpoint = "/0/private/TradeVolume",
        .exchange_info_endpoint = "/0/public/AssetPairs",
        .balances_endpoint = "/0/private/Balance",
        .ws_public_url = "wss://ws.kraken.com/v2",
        .ws_private_url = "wss://ws-auth.kraken.com/v2",
        .ws_ping_payload = R"({"method":"ping"})",
        .ws_ping_interval_sec = 30,
        .default_maker_fee_bps = 16.0,
        .default_taker_fee_bps = 26.0,
        .rest_rate_per_sec = 15,
        .ws_rate_per_sec = 10,
        .auth_type = VenueConfig::AuthType::HmacSha256Base64,
        .fee_maker_path = "result.fees.*.fee",
        .fee_taker_path = "result.fees.*.fee",
        .success_code = ""
    },
    // Bybit (index 3 = VenueId::Bybit)
    {
        .name = "bybit",
        .display_name = "Bybit",
        .rest_base_url = "https://api.bybit.com",
        .fee_endpoint = "/v5/account/fee-rate?category=spot",
        .exchange_info_endpoint = "/v5/market/instruments-info?category=spot",
        .balances_endpoint = "/v5/account/wallet-balance?accountType=UNIFIED",
        .ws_public_url = "wss://stream.bybit.com/v5/public/spot",
        .ws_private_url = "wss://stream.bybit.com/v5/private",
        .ws_ping_payload = R"({"op":"ping"})",
        .ws_ping_interval_sec = 20,
        .default_maker_fee_bps = 10.0,
        .default_taker_fee_bps = 10.0,
        .rest_rate_per_sec = 20,
        .ws_rate_per_sec = 20,
        .auth_type = VenueConfig::AuthType::HmacSha256,
        .fee_maker_path = "result.list[0].makerFeeRate",
        .fee_taker_path = "result.list[0].takerFeeRate",
        .success_code = "0"
    },
    // Coinbase (index 4 = VenueId::Coinbase)
    {
        .name = "coinbase",
        .display_name = "Coinbase",
        .rest_base_url = "https://api.coinbase.com",
        .fee_endpoint = "/api/v3/brokerage/transaction_summary",
        .exchange_info_endpoint = "/api/v3/brokerage/products",
        .balances_endpoint = "/api/v3/brokerage/accounts",
        .ws_public_url = "wss://advanced-trade-ws.coinbase.com",
        .ws_private_url = "wss://advanced-trade-ws.coinbase.com",
        .ws_ping_payload = "",
        .ws_ping_interval_sec = 30,
        .default_maker_fee_bps = 40.0,
        .default_taker_fee_bps = 60.0,
        .rest_rate_per_sec = 10,
        .ws_rate_per_sec = 8,
        .auth_type = VenueConfig::AuthType::Ed25519,
        .fee_maker_path = "fee_tier.maker_fee_rate",
        .fee_taker_path = "fee_tier.taker_fee_rate",
        .success_code = ""
    },
    // GateIO (index 5 = VenueId::GateIO)
    {
        .name = "gateio",
        .display_name = "Gate.io",
        .rest_base_url = "https://api.gateio.ws",
        .fee_endpoint = "/api/v4/wallet/fee",
        .exchange_info_endpoint = "/api/v4/spot/currency_pairs",
        .balances_endpoint = "/api/v4/spot/accounts",
        .ws_public_url = "wss://api.gateio.ws/ws/v4/",
        .ws_private_url = "wss://api.gateio.ws/ws/v4/",
        .ws_ping_payload = "",
        .ws_ping_interval_sec = 30,
        .default_maker_fee_bps = 10.0,
        .default_taker_fee_bps = 10.0,
        .rest_rate_per_sec = 10,
        .ws_rate_per_sec = 10,
        .auth_type = VenueConfig::AuthType::HmacSha256,
        .fee_maker_path = "maker_fee",
        .fee_taker_path = "taker_fee",
        .success_code = ""
    },
    // KuCoin (index 6 = VenueId::KuCoin)
    {
        .name = "kucoin",
        .display_name = "KuCoin",
        .rest_base_url = "https://api.kucoin.com",
        .fee_endpoint = "/api/v1/base-fee",
        .exchange_info_endpoint = "/api/v2/symbols",
        .balances_endpoint = "/api/v1/accounts",
        .ws_public_url = "",  // Dynamic - requires bullet endpoint
        .ws_private_url = "",
        .ws_ping_payload = R"({"type":"ping"})",
        .ws_ping_interval_sec = 30,
        .default_maker_fee_bps = 10.0,
        .default_taker_fee_bps = 10.0,
        .rest_rate_per_sec = 10,
        .ws_rate_per_sec = 10,
        .auth_type = VenueConfig::AuthType::HmacSha256Base64,
        .fee_maker_path = "data.makerFeeRate",
        .fee_taker_path = "data.takerFeeRate",
        .success_code = "200000"
    },
};

// =============================================================================
// Helper Functions
// =============================================================================
inline const VenueConfig& get_venue_config(int venue_id) {
    if (venue_id < 0 || venue_id >= static_cast<int>(VenueId::Count)) {
        return VENUE_CONFIGS[0];  // Fallback to Binance
    }
    return VENUE_CONFIGS[venue_id];
}

inline const VenueConfig& get_venue_config(VenueId id) {
    return get_venue_config(static_cast<int>(id));
}

inline VenueId venue_id_from_name(std::string_view name) {
    for (int i = 0; i < static_cast<int>(VenueId::Count); ++i) {
        if (name == VENUE_CONFIGS[i].name) {
            return static_cast<VenueId>(i);
        }
    }
    return static_cast<VenueId>(-1);  // Invalid/not found
}

inline const char* venue_name(int venue_id) {
    return get_venue_config(venue_id).name;
}

inline double venue_default_maker_fee(int venue_id) {
    return get_venue_config(venue_id).default_maker_fee_bps;
}

inline double venue_default_taker_fee(int venue_id) {
    return get_venue_config(venue_id).default_taker_fee_bps;
}

} // namespace adapter
