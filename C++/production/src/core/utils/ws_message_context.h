#pragma once

#include <cstdint>

namespace ws_context {

struct MessageContext {
    uint64_t rx_tsc{0};
    uint8_t opcode{0};
};

inline thread_local MessageContext g_ctx{};

// Set per-message context for the current thread.
// rx_tsc is captured at the earliest user-space receive point in the WS client.
inline void set_message_context(uint64_t rx_tsc, uint8_t opcode) {
    g_ctx.rx_tsc = rx_tsc;
    g_ctx.opcode = opcode;
}

inline void clear_message_context() {
    g_ctx.rx_tsc = 0;
    g_ctx.opcode = 0;
}

inline uint64_t rx_tsc() {
    return g_ctx.rx_tsc;
}

inline uint8_t opcode() {
    return g_ctx.opcode;
}

}  // namespace ws_context
