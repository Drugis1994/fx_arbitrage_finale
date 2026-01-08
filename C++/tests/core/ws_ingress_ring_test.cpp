// =============================================================================
// WS Ingress Ring Buffer Test
// Validates SPSC push/peek/pop behavior and size limits
// =============================================================================

#include <cassert>
#include <cstdio>
#include <cstring>

#include "adapters/common/Websocket/ws_ingress_ring.h"

int main() {
    using Ring = adapter::WsIngressRing<64, 8>;
    Ring ring;

    const char* msg = "hello";
    uint64_t depth = 0;
    const uint64_t epoch = 42;
    bool ok = ring.try_push(msg, std::strlen(msg), 123, epoch, &depth);
    assert(ok);
    assert(depth == 1);

    const Ring::Slot* slot = nullptr;
    ok = ring.peek(slot);
    assert(ok);
    assert(slot->len == std::strlen(msg));
    assert(slot->epoch == epoch);
    assert(std::memcmp(slot->data, msg, slot->len) == 0);

    ring.pop();
    ok = ring.peek(slot);
    assert(!ok);

    for (int i = 0; i < 8; ++i) {
        ok = ring.try_push("a", 1, static_cast<uint64_t>(i), 0, nullptr);
        assert(ok);
    }
    ok = ring.try_push("b", 1, 0, 0, nullptr);
    assert(!ok);

    ring.reset();
    ok = ring.try_push("too_big", 1000, 0, 0, nullptr);
    assert(!ok);

    std::printf("WS ingress ring test passed\n");
    return 0;
}
