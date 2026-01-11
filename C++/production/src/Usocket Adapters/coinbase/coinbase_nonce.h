#pragma once

#include <atomic>
#include <cstdint>
#include <cstring>
#include <string>
#include "parsing/fast_format.h"
#include "utils/timer.h"
#include "core/config/params.h"

namespace adapter {
namespace coinbase {

[[nodiscard]] inline std::string generate_nonce() {
    static std::atomic<uint64_t> counter{0};
    const uint64_t now = mono_ns_fast();
    const uint64_t seq = counter.fetch_add(1, std::memory_order_relaxed);

    unsigned char bytes[16];
    std::memcpy(bytes, &now, sizeof(now));
    std::memcpy(bytes + sizeof(now), &seq, sizeof(seq));

    char buf[params::buffers::UUID_BUFFER_SIZE];
    fast_fmt::bytes_to_hex(bytes, sizeof(bytes), buf);
    return std::string(buf, params::buffers::UUID_HEX_LENGTH);
}

} // namespace coinbase
} // namespace adapter
