#pragma once
// =============================================================================
// AuthHeaders - Consolidated authentication header building
// =============================================================================
//
// DRY CONSOLIDATION: Provides a unified interface for building auth headers
// across all adapters. Eliminates ~80 lines of duplicate header building code.
//
// All adapters use the same pattern:
//   1. Get thread-local HeaderBuilder
//   2. Reset it
//   3. Add venue-specific headers
//   4. Return as vector<string>
//
// This utility provides type-safe header builders for each venue.
//

#include "parsing/fast_format.h"
#include "auth/hmac_ultra.h"
#include "utils/timer.h"
#include "core/config/params.h"
#include <string>
#include <vector>
#include <cstdint>

namespace adapter {
namespace auth_headers {

// =============================================================================
// Base helper using thread-local HeaderBuilder
// =============================================================================

inline fast_fmt::HeaderBuilder& get_builder() {
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    return hb;
}

// =============================================================================
// Bybit Headers
// =============================================================================
// Headers: X-BAPI-API-KEY, X-BAPI-SIGN, X-BAPI-SIGN-TYPE, X-BAPI-TIMESTAMP, X-BAPI-RECV-WINDOW

inline std::vector<std::string> bybit(
    const std::string& api_key,
    const std::string& api_secret,
    uint64_t timestamp,
    uint64_t recv_window,
    const std::string& params = ""
) {
    auto& hb = get_builder();
    hb.add("X-BAPI-API-KEY", api_key.c_str());
    hb.add("X-BAPI-SIGN", auth::sign_bybit(api_secret, api_key, recv_window, timestamp, params));
    hb.add_literal("X-BAPI-SIGN-TYPE: 2");
    hb.add("X-BAPI-TIMESTAMP", fast_fmt::u64(timestamp));
    hb.add("X-BAPI-RECV-WINDOW", fast_fmt::u64(recv_window));
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

// =============================================================================
// OKX Headers
// =============================================================================
// Headers: OK-ACCESS-KEY, OK-ACCESS-SIGN, OK-ACCESS-TIMESTAMP, OK-ACCESS-PASSPHRASE

inline std::vector<std::string> okx(
    const std::string& api_key,
    const std::string& api_secret,
    const std::string& passphrase,
    const std::string& timestamp,
    const std::string& method,
    const std::string& path,
    const std::string& body = ""
) {
    auto sign = auth::sign_okx(api_secret, timestamp, method, path, body);

    auto& hb = get_builder();
    hb.add("OK-ACCESS-KEY", api_key.c_str());
    hb.add("OK-ACCESS-SIGN", sign);
    hb.add("OK-ACCESS-TIMESTAMP", timestamp.c_str());
    hb.add("OK-ACCESS-PASSPHRASE", passphrase.c_str());
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

// =============================================================================
// GateIO Headers
// =============================================================================
// Headers: KEY, SIGN, Timestamp

inline std::vector<std::string> gateio(
    const std::string& api_key,
    const std::string& api_secret,
    const std::string& method,
    const std::string& path,
    const std::string& query = "",
    const std::string& body = ""
) {
    auto ts = fast_fmt::u64(timer::wall_ms() / params::timing::MS_PER_SEC);
    auto sign = auth::sign_gateio(api_secret, method, path, query, body, ts);

    auto& hb = get_builder();
    hb.add("KEY", api_key.c_str());
    hb.add("SIGN", sign);
    hb.add("Timestamp", ts);
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

// =============================================================================
// KuCoin Headers
// =============================================================================
// Headers: KC-API-KEY, KC-API-SIGN, KC-API-TIMESTAMP, KC-API-PASSPHRASE, KC-API-KEY-VERSION

inline std::vector<std::string> kucoin(
    const std::string& api_key,
    const std::string& api_secret,
    const std::string& passphrase_enc,  // Pre-encoded passphrase
    uint64_t timestamp,
    const std::string& method,
    const std::string& path,
    const std::string& body = ""
) {
    auto sign = auth::sign_kucoin(api_secret, timestamp, method, path, body);

    auto& hb = get_builder();
    hb.add("KC-API-KEY", api_key.c_str());
    hb.add("KC-API-SIGN", sign);
    hb.add("KC-API-TIMESTAMP", fast_fmt::u64(timestamp));
    hb.add("KC-API-PASSPHRASE", passphrase_enc.c_str());
    hb.add_literal("KC-API-KEY-VERSION: 2");
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

// =============================================================================
// Kraken Headers
// =============================================================================
// Headers: API-Key, API-Sign

inline std::vector<std::string> kraken(
    const std::string& api_key,
    std::string_view signature
) {
    auto& hb = get_builder();
    hb.add("API-Key", api_key.c_str());
    hb.add("API-Sign", signature);
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    return hb.to_vector();
}

// =============================================================================
// Binance Headers (simple API key header)
// =============================================================================

inline std::vector<std::string> binance(const std::string& api_key) {
    auto& hb = get_builder();
    hb.add("X-MBX-APIKEY", api_key.c_str());
    hb.add_literal("Content-Type: application/json");
    return hb.to_vector();
}

}  // namespace auth_headers
}  // namespace adapter
