#pragma once
// =============================================================================
// Transparent String Hash - Zero-Copy Map Lookup
// =============================================================================
// Enables std::unordered_map lookup with string_view without allocating a
// temporary std::string. Critical for hot-path performance in HFT systems.
//
// Usage:
//   std::unordered_map<std::string, Value, string_hash, string_equal> map;
//   map.find(string_view_key);  // No allocation!

#include <string>
#include <string_view>
#include <functional>

namespace hft {

// Transparent hash - works with string, string_view, and const char*
struct string_hash {
    using is_transparent = void;  // Enable heterogeneous lookup (C++20)

    [[nodiscard]] size_t operator()(std::string_view sv) const noexcept {
        return std::hash<std::string_view>{}(sv);
    }
    [[nodiscard]] size_t operator()(const std::string& s) const noexcept {
        return std::hash<std::string_view>{}(s);
    }
    [[nodiscard]] size_t operator()(const char* s) const noexcept {
        return std::hash<std::string_view>{}(s);
    }
};

// Transparent equality - compares any string-like types
struct string_equal {
    using is_transparent = void;

    [[nodiscard]] bool operator()(std::string_view lhs, std::string_view rhs) const noexcept {
        return lhs == rhs;
    }
};

// Convenience alias for transparent string map
template<typename V>
using string_map = std::unordered_map<std::string, V, string_hash, string_equal>;

} // namespace hft