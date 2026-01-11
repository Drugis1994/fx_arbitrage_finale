#pragma once

#include "binance_constants.h"
#include "adapters/common/auth/ed25519_sign.h"

#include <cstdint>
#include <memory>
#include <string>
#include <vector>

struct VenueConfig;

namespace adapter {
namespace binance {

struct BinanceConfig {
    std::string api_key;
    std::string api_secret;
    std::string rest_base_url;
    std::string ws_sbe_base_url;

    uint32_t sbe_schema_id{binance::kDefaultSbeSchemaId};
    uint32_t sbe_schema_version{binance::kDefaultSbeSchemaVersion};

    // SBE + WS API session auth require Ed25519 keys (never log key material).
    // Docs: https://developers.binance.com/docs/binance-spot-api-docs/sbe-market-data-streams
    // Docs: https://developers.binance.com/docs/binance-spot-api-docs/websocket-api/session-authentication
    std::unique_ptr<auth::Ed25519Signer> ed25519_signer;

    bool has_api_key() const { return !api_key.empty(); }
    bool has_ed25519() const { return ed25519_signer && ed25519_signer->is_valid(); }
};

// Load Binance config from environment variables (prefix defaults to BINANCE).
// Env keys: <PREFIX>_API_KEY, _API_SECRET, _ED25519_PRIVATE_KEY, _SBE_SCHEMA_ID, _SBE_SCHEMA_VERSION.
BinanceConfig load_from_env(const char* prefix = "BINANCE");

// Load Binance config from a VenueConfig (config file), with env overrides.
BinanceConfig load_from_venue(const VenueConfig& venue, const char* prefix = "BINANCE");

// Build WebSocket URLs from config/constants.
std::string sbe_stream_url(const BinanceConfig& cfg, bool use_alt = false);
std::string ws_api_url(const BinanceConfig& cfg, bool use_sbe = true, bool use_alt = false);

// Build SBE market-data handshake headers (X-MBX-APIKEY).
std::vector<std::string> build_sbe_handshake_headers(const BinanceConfig& cfg);

} // namespace binance
} // namespace adapter
