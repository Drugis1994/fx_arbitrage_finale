#pragma once
// =============================================================================
// Compile-time String Hashing for HFT Adapters
// =============================================================================
// FNV-1a hash - constexpr for compile-time evaluation
// Enables switch-on-string patterns without runtime string comparison

#include <cstdint>
#include <string_view>
#include "config/params.h"

namespace compile_hash {

// Use centralized FNV constants from params.h
constexpr uint64_t FNV_OFFSET = params::tuning::FNV_OFFSET;
constexpr uint64_t FNV_PRIME = params::tuning::FNV_PRIME;

// Runtime FNV-1a hash
[[gnu::always_inline]]
constexpr uint64_t fnv1a(const char* str, size_t len) noexcept {
    uint64_t hash = FNV_OFFSET;
    for (size_t i = 0; i < len; ++i) {
        hash ^= static_cast<uint64_t>(static_cast<unsigned char>(str[i]));
        hash *= FNV_PRIME;
    }
    return hash;
}

[[gnu::always_inline]]
constexpr uint64_t fnv1a(std::string_view sv) noexcept {
    return fnv1a(sv.data(), sv.size());
}

// Compile-time string literal hashing
template<size_t N>
[[gnu::always_inline]]
constexpr uint64_t hash_literal(const char (&str)[N]) noexcept {
    return fnv1a(str, N - 1);  // Exclude null terminator
}

}  // namespace compile_hash

// User-defined literal for convenience
// Usage: "trade"_hash produces a compile-time constant
constexpr uint64_t operator""_hash(const char* str, size_t len) noexcept {
    return compile_hash::fnv1a(str, len);
}
