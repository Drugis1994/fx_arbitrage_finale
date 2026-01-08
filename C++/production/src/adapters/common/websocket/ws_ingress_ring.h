#pragma once

#include <array>
#include <atomic>
#include <cstddef>
#include <cstdint>
#include <cstring>

#include "utils/cache_line_atomic.h"

namespace adapter {

template <size_t SlotBytes, size_t Capacity>
class WsIngressRing {
    static_assert((Capacity & (Capacity - 1)) == 0,
                  "WsIngressRing capacity must be power of 2");

public:
    struct Slot {
        uint64_t ts_cycles{0};
        uint64_t epoch{0};
        uint32_t len{0};
        char data[SlotBytes];
    };

    static constexpr size_t slot_capacity() { return SlotBytes; }
    static constexpr size_t capacity() { return Capacity; }

    void reset() {
        head_.store(0, std::memory_order_relaxed);
        tail_.store(0, std::memory_order_relaxed);
    }

    bool try_push(const char* data,
                  size_t len,
                  uint64_t ts_cycles,
                  uint64_t epoch,
                  uint64_t* out_depth = nullptr) {
        if (len > SlotBytes) {
            return false;
        }
        uint64_t head = head_.load(std::memory_order_relaxed);
        uint64_t tail = tail_.load(std::memory_order_acquire);
        if (head - tail >= Capacity) {
            return false;
        }
        Slot& slot = slots_[head & (Capacity - 1)];
        slot.ts_cycles = ts_cycles;
        slot.epoch = epoch;
        slot.len = static_cast<uint32_t>(len);
        if (len > 0) {
            std::memcpy(slot.data, data, len);
        }
        head_.store(head + 1, std::memory_order_release);
        if (out_depth) {
            *out_depth = (head - tail) + 1;
        }
        return true;
    }

    bool peek(const Slot*& out) const {
        uint64_t tail = tail_.load(std::memory_order_relaxed);
        uint64_t head = head_.load(std::memory_order_acquire);
        if (head == tail) {
            return false;
        }
        out = &slots_[tail & (Capacity - 1)];
        return true;
    }

    void pop() {
        uint64_t tail = tail_.load(std::memory_order_relaxed);
        tail_.store(tail + 1, std::memory_order_release);
    }

    uint64_t depth() const {
        uint64_t head = head_.load(std::memory_order_acquire);
        uint64_t tail = tail_.load(std::memory_order_acquire);
        return head - tail;
    }

private:
    std::array<Slot, Capacity> slots_{};
    CacheLineAtomic<uint64_t> head_{0};
    CacheLineAtomic<uint64_t> tail_{0};
};

}  // namespace adapter
