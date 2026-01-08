#pragma once

#include <atomic>
#include <cstdint>

#include "core/config/params.h"
#include "core/utils/ringbuffer.h"

namespace adapter {
namespace orderbook {

struct DepthLevel {
    double price;
    double qty;
};

struct DepthDelta {
    uint64_t seq_start{0};
    uint64_t seq_end{0};
    uint16_t n_bids{0};
    uint16_t n_asks{0};
    DepthLevel bids[params::buffers::DEPTH_DELTA_MAX_LEVELS];
    DepthLevel asks[params::buffers::DEPTH_DELTA_MAX_LEVELS];
};

class DepthDeltaBuffer {
public:
    bool push(const DepthDelta& delta) {
        if (overflowed_.load(std::memory_order_relaxed)) {
            return false;
        }
        if (!ring_.push(delta)) {
            overflowed_.store(true, std::memory_order_relaxed);
            return false;
        }
        return true;
    }

    bool pop(DepthDelta& out) {
        return ring_.pop(out);
    }

    void reset() {
        ring_.reset();
        overflowed_.store(false, std::memory_order_relaxed);
    }

    void mark_overflow() {
        overflowed_.store(true, std::memory_order_relaxed);
    }

    bool overflowed() const {
        return overflowed_.load(std::memory_order_relaxed);
    }

private:
    spsc_ring<DepthDelta, params::buffers::DEPTH_DELTA_RING_SIZE> ring_{};
    std::atomic<bool> overflowed_{false};
};

} // namespace orderbook
} // namespace adapter
