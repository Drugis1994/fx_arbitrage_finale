#pragma once

#include <cstring>
#include <string_view>
#include <vector>
#include <simdjson.h>
#include "core/config/params.h"

/**
 * PaddedJsonBuffer - Safe wrapper for simdjson padding requirements.
 *
 * Problem: simdjson::ondemand::parser::iterate() expects SIMDJSON_PADDING bytes
 * (64) available after input for internal lookahead. Boost.Beast flat_buffer
 * does NOT guarantee this.
 *
 * Solution: Copy message data with guaranteed padding.
 *
 * Performance: memcpy + memset is ~10-20ns for typical 200-500 byte messages.
 * This is acceptable overhead for guaranteed safety.
 *
 * Thread safety: NOT thread-safe. Each adapter should have its own instance.
 */
class PaddedJsonBuffer {
    static constexpr size_t INITIAL_SIZE = params::buffers::PADDED_JSON_INITIAL;
    std::vector<char> buffer_;

public:
    PaddedJsonBuffer() {
        // Pre-allocate with padding
        buffer_.resize(INITIAL_SIZE + simdjson::SIMDJSON_PADDING);
    }

    /**
     * Prepare message for simdjson parsing.
     *
     * Copies message data and adds required padding.
     * Returns a padded_string_view that is valid until next prepare() call.
     *
     * @param msg Raw message from WebSocket (e.g., Beast buffer)
     * @return padded_string_view safe for simdjson parsing
     */
    simdjson::padded_string_view prepare(std::string_view msg) {
        size_t required = msg.size() + simdjson::SIMDJSON_PADDING;

        // Grow buffer if needed (preserves nothing - we're overwriting anyway)
        if (buffer_.size() < required) {
            buffer_.resize(required);
        }

        // Direct memcpy - no iterator overhead
        std::memcpy(buffer_.data(), msg.data(), msg.size());

        // Zero-pad only the padding area (not the entire buffer)
        std::memset(buffer_.data() + msg.size(), 0, simdjson::SIMDJSON_PADDING);

        // CRITICAL: Third argument is buffer_.size() (initialized data),
        // NOT capacity() (potentially uninitialized)
        return simdjson::padded_string_view(
            buffer_.data(), msg.size(), buffer_.size()
        );
    }

    /**
     * Get current buffer capacity (for debugging/monitoring).
     */
    size_t capacity() const {
        return buffer_.size();
    }
};
