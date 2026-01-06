#pragma once
// =============================================================================
// nlohmann_json Include Wrapper
// =============================================================================
// Suppresses -ffast-math warnings from nlohmann_json's binary reader
// which uses infinity for CBOR/MessagePack parsing (not used in our code)

#if defined(__clang__)
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wnan-infinity-disabled"
#endif

#include <nlohmann/json.hpp>

#if defined(__clang__)
#pragma clang diagnostic pop
#endif

using json = nlohmann::json;
