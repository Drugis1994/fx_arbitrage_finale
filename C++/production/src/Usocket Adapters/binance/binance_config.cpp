#include "binance_config.h"

#include "binance_constants.h"
#include "config/config.h"

#include <algorithm>
#include <charconv>
#include <cstdlib>
#include <cstring>

namespace adapter {
namespace binance {

namespace {

std::string make_env_key(const char* prefix, const char* suffix) {
    std::string key = prefix ? prefix : "BINANCE";
    key.push_back('_');
    key.append(suffix);
    return key;
}

bool read_env_string(const char* prefix, const char* suffix, std::string& out) {
    std::string key = make_env_key(prefix, suffix);
    const char* val = std::getenv(key.c_str());
    if (!val || !*val) return false;
    out.assign(val);
    return true;
}

bool read_env_u32(const char* prefix, const char* suffix, uint32_t& out) {
    std::string key = make_env_key(prefix, suffix);
    const char* val = std::getenv(key.c_str());
    if (!val || !*val) return false;
    uint32_t tmp = 0;
    auto res = std::from_chars(val, val + std::strlen(val), tmp);
    if (res.ec != std::errc{}) return false;
    out = tmp;
    return true;
}

std::unique_ptr<auth::Ed25519Signer> make_ed25519_signer(const std::string& key) {
    if (key.empty()) return nullptr;
    auto signer = std::make_unique<auth::Ed25519Signer>(key);
    if (!signer->is_valid()) return nullptr;
    return signer;
}

void apply_env_overrides(BinanceConfig& cfg, const char* prefix) {
    read_env_string(prefix, "API_KEY", cfg.api_key);
    read_env_string(prefix, "API_SECRET", cfg.api_secret);
    read_env_u32(prefix, "SBE_SCHEMA_ID", cfg.sbe_schema_id);
    read_env_u32(prefix, "SBE_SCHEMA_VERSION", cfg.sbe_schema_version);

    std::string ed25519;
    if (read_env_string(prefix, "ED25519_PRIVATE_KEY", ed25519)) {
        cfg.ed25519_signer = make_ed25519_signer(ed25519);
    }
}

} // namespace

BinanceConfig load_from_env(const char* prefix) {
    BinanceConfig cfg;
    cfg.rest_base_url = kRestBaseUrl;
    cfg.ws_sbe_base_url = kWsSbeBaseUrl;
    apply_env_overrides(cfg, prefix);
    return cfg;
}

BinanceConfig load_from_venue(const VenueConfig& venue, const char* prefix) {
    BinanceConfig cfg;
    cfg.api_key = venue.api_key;
    cfg.api_secret = venue.api_secret;
    cfg.rest_base_url = venue.rest_url.empty() ? kRestBaseUrl : venue.rest_url;
    cfg.ws_sbe_base_url = venue.ws_url.empty() ? kWsSbeBaseUrl : venue.ws_url;
    cfg.ed25519_signer = make_ed25519_signer(venue.ed25519_private_key);

    apply_env_overrides(cfg, prefix);
    return cfg;
}

std::string sbe_stream_url(const BinanceConfig& cfg, bool use_alt) {
    std::string base = cfg.ws_sbe_base_url.empty() ? kWsSbeBaseUrl : cfg.ws_sbe_base_url;
    if (use_alt) {
        base = kWsSbeBaseUrlAlt;
    }
    return build_ws_stream_url(base);
}

std::string ws_api_url(const BinanceConfig& cfg, bool use_sbe, bool use_alt) {
    return build_ws_api_url(use_sbe, cfg.sbe_schema_id, cfg.sbe_schema_version, use_alt);
}

std::vector<std::string> build_sbe_handshake_headers(const BinanceConfig& cfg) {
    std::vector<std::string> headers;
    if (cfg.api_key.empty()) return headers;
    headers.emplace_back(std::string(kHeaderApiKey) + ": " + cfg.api_key);
    return headers;
}

} // namespace binance
} // namespace adapter
