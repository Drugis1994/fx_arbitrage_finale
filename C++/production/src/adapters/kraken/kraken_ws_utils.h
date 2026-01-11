#pragma once
// =============================================================================
// Kraken WS Utilities (v1/v2 detection + ping payload)
// =============================================================================

#include <cstdint>
#include <string_view>

#include "kraken_constants.h"

namespace adapter {

enum class KrakenWsVersion : uint8_t {
    V1 = 1,
    V2 = 2
};

[[nodiscard]] inline KrakenWsVersion kraken_ws_version(std::string_view url) noexcept {
    return (url.find("/v2") != std::string_view::npos) ? KrakenWsVersion::V2 : KrakenWsVersion::V1;
}

[[nodiscard]] inline std::string_view kraken_ws_ping_payload(KrakenWsVersion version) noexcept {
    return (version == KrakenWsVersion::V2)
        ? kraken::kWsPingPayloadV2
        : kraken::kWsPingPayloadV1;
}

} // namespace adapter
