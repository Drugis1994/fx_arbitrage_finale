#pragma once

#include <atomic>
#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <memory>
#include <mutex>
#include <string>
#include <string_view>
#include <thread>
#include <vector>

#include "Websocket/ws_client_async.h"
#include "Websocket/ws_ingress_ring.h"
#include "core/config/params.h"
#include "core/utils/ticks.h"
#include "core/utils/timer.h"

namespace adapter {

namespace shard_core {

inline void update_max(std::atomic<uint64_t>& target, uint64_t value) {
    uint64_t prev = target.load(std::memory_order_relaxed);
    while (value > prev &&
           !target.compare_exchange_weak(prev, value,
                                         std::memory_order_relaxed,
                                         std::memory_order_relaxed)) {
    }
}

class IdleBackoff {
public:
    void reset() { idle_count_ = 0; }

    void idle() {
        ++idle_count_;
        if (idle_count_ <= kSpinIters) {
            cpu_relax();
            return;
        }
        if (idle_count_ <= kYieldIters) {
            std::this_thread::yield();
            return;
        }
        // Sleep only when idle to keep CPU bounded without hurting hot-path latency.
        std::this_thread::sleep_for(std::chrono::microseconds(kSleepUs));
    }

private:
    static void cpu_relax() {
#if defined(__x86_64__) || defined(__i386__)
        __builtin_ia32_pause();
#else
        std::this_thread::yield();
#endif
    }

    static constexpr uint32_t kSpinIters = 64;
    static constexpr uint32_t kYieldIters = 256;
    static constexpr uint32_t kSleepUs = 50;

    uint32_t idle_count_{0};
};

class TokenBucket {
public:
    void reset(double rate_per_sec, double burst) {
        rate_per_sec_ = rate_per_sec;
        burst_ = burst;
        tokens_ = burst_;
        last_cycles_ = ticks_now_cycles();
    }

    void acquire(uint32_t tokens) {
        if (tokens == 0) return;
        for (;;) {
            const uint64_t now_cycles = ticks_now_cycles();
            refill(now_cycles);
            if (tokens_ >= static_cast<double>(tokens)) {
                tokens_ -= static_cast<double>(tokens);
                return;
            }
            const double deficit = static_cast<double>(tokens) - tokens_;
            double wait_sec = deficit / std::max(0.1, rate_per_sec_);
            uint64_t wait_ns = static_cast<uint64_t>(wait_sec * 1e9);
            if (wait_ns < params::timing::NS_PER_MS) {
                wait_ns = params::timing::NS_PER_MS;
            }
            std::this_thread::sleep_for(std::chrono::nanoseconds(wait_ns));
        }
    }

private:
    void refill(uint64_t now_cycles) {
        if (rate_per_sec_ <= 0.0 || burst_ <= 0.0) {
            tokens_ = burst_;
            last_cycles_ = now_cycles;
            return;
        }
        const uint64_t elapsed_cycles = now_cycles - last_cycles_;
        if (elapsed_cycles == 0) {
            return;
        }
        const double elapsed_sec = static_cast<double>(tsc_to_ns(elapsed_cycles)) / 1e9;
        tokens_ = std::min(burst_, tokens_ + elapsed_sec * rate_per_sec_);
        last_cycles_ = now_cycles;
    }

    double tokens_{0.0};
    double rate_per_sec_{0.0};
    double burst_{0.0};
    uint64_t last_cycles_{0};
};

}  // namespace shard_core

template <typename Derived, size_t SlotBytes, size_t RingSize>
class ShardManagerCore {
public:
    struct ShardStats {
        std::atomic<uint64_t> enqueued{0};
        std::atomic<uint64_t> dequeued{0};
        std::atomic<uint64_t> dropped{0};
        std::atomic<uint64_t> max_depth{0};
        std::atomic<uint64_t> max_delay_cycles{0};
        std::atomic<uint64_t> depth_msgs{0};
        std::atomic<uint64_t> error_frames{0};
        std::atomic<uint64_t> max_msg_len_seen{0};
    };

    struct SubscriptionCache {
        bool valid{false};
        uint64_t key{0};
        std::vector<std::string> msgs;
    };

    struct Shard {
        int id{0};
        std::vector<std::string> product_ids;
        std::shared_ptr<WsClientAsync> ws;
        WsIngressRing<SlotBytes, RingSize> ring;
        std::atomic<bool> active{true};
        std::atomic<bool> connected{false};
        std::atomic<bool> subscribed{false};
        std::atomic<bool> subscribe_warned{false};
        std::atomic<uint64_t> epoch{0};
        std::atomic<int64_t> last_seq{-1};
        std::atomic<uint64_t> connect_open_cycles{0};
        uint64_t product_key{0};
        bool split_attempted{false};
        SubscriptionCache sub_cache{};
        ShardStats stats{};
    };

    ~ShardManagerCore() { stop_core(); }

protected:
    void start_core() {
        running_.store(true, std::memory_order_relaxed);
        worker_ = std::thread([this]() { worker_loop(); });
    }

    void stop_core() {
        running_.store(false, std::memory_order_relaxed);
        if (worker_.joinable()) {
            worker_.join();
        }
        base_ws_.reset();
        base_pending_subscribe_.store(false, std::memory_order_relaxed);
        base_subscribed_.store(false, std::memory_order_relaxed);
        base_connected_.store(false, std::memory_order_relaxed);
    }

    void set_base_ws(const std::shared_ptr<WsClientAsync>& ws) {
        base_ws_ = ws;
    }

    void set_base_connected(bool connected) {
        base_connected_.store(connected, std::memory_order_relaxed);
    }

    void request_base_subscribe() {
        base_pending_subscribe_.store(true, std::memory_order_relaxed);
        base_subscribed_.store(false, std::memory_order_relaxed);
    }

    void enqueue_message(Shard& shard, std::string_view msg) {
        if (msg.empty()) return;
        const uint64_t ts_cycles = tsc_cycles();
        derived().core_on_message_enqueued(ts_cycles, msg.size());
        shard_core::update_max(shard.stats.max_msg_len_seen, static_cast<uint64_t>(msg.size()));
        uint64_t depth = 0;
        const uint64_t epoch = shard.epoch.load(std::memory_order_relaxed);
        if (!shard.ring.try_push(msg.data(), msg.size(), ts_cycles, epoch, &depth)) {
            shard.stats.dropped.fetch_add(1, std::memory_order_relaxed);
            derived().core_on_ring_drop(shard, msg.size());
            return;
        }
        shard.stats.enqueued.fetch_add(1, std::memory_order_relaxed);
        shard_core::update_max(shard.stats.max_depth, depth);
    }

    void notify_shard_connected(const std::shared_ptr<Shard>& shard) {
        if (!shard) return;
        shard->connected.store(true, std::memory_order_relaxed);
        shard->subscribed.store(false, std::memory_order_relaxed);
        shard->subscribe_warned.store(false, std::memory_order_relaxed);
        shard->connect_open_cycles.store(ticks_now_cycles(), std::memory_order_relaxed);
        {
            std::lock_guard<std::mutex> lock(pending_mtx_);
            pending_subscribe_.push_back(shard);
        }
    }

    void reset_core_state() {
        shards_.clear();
        connect_queue_.clear();
        pending_subscribe_.clear();
        active_connecting_.reset();
        base_sub_cache_.valid = false;
        base_sub_cache_.key = 0;
        base_sub_cache_.msgs.clear();
    }

    Derived& derived() { return static_cast<Derived&>(*this); }
    const Derived& derived() const { return static_cast<const Derived&>(*this); }

    bool send_base_subscriptions() {
        if (!base_ws_ || !base_connected_.load(std::memory_order_relaxed)) {
            return false;
        }
        const bool include_jwt = derived().core_include_jwt();
        const std::string_view jwt = derived().core_jwt();
        const uint64_t key = derived().core_base_subscribe_key(include_jwt);
        if (!base_sub_cache_.valid || base_sub_cache_.key != key) {
            base_sub_cache_.msgs.clear();
            derived().core_build_base_subscriptions(base_sub_cache_.msgs, include_jwt, jwt);
            base_sub_cache_.key = key;
            base_sub_cache_.valid = true;
        }
        if (base_sub_cache_.msgs.empty()) {
            return true;
        }
        for (const auto& msg : base_sub_cache_.msgs) {
            limiter_.acquire(1);
            base_ws_->send(std::string(msg));
        }
        derived().core_on_base_subscribe_sent();
        return true;
    }

    bool send_shard_subscriptions(Shard& shard) {
        if (!shard.ws || !shard.connected.load(std::memory_order_relaxed)) {
            if (!shard.subscribe_warned.exchange(true, std::memory_order_relaxed)) {
                derived().core_on_shard_subscribe_wait(shard);
            }
            return false;
        }
        if (shard.product_ids.empty()) {
            return true;
        }

        const uint64_t deadline_cycles = derived().core_subscribe_deadline_cycles();
        const uint64_t now_cycles = ticks_now_cycles();
        const uint64_t open_cycles = shard.connect_open_cycles.load(std::memory_order_relaxed);
        if (deadline_cycles != 0 && now_cycles > open_cycles &&
            (now_cycles - open_cycles) > deadline_cycles) {
            derived().core_on_subscribe_timeout(shard);
            if (shard.ws) {
                shard.ws->restart();
            }
            return false;
        }

        const bool include_jwt = derived().core_include_jwt();
        const std::string_view jwt = derived().core_jwt();
        const uint64_t key = derived().core_shard_subscribe_key(shard, include_jwt);
        if (!shard.sub_cache.valid || shard.sub_cache.key != key) {
            shard.sub_cache.msgs.clear();
            derived().core_build_shard_subscriptions(shard, shard.sub_cache.msgs, include_jwt, jwt);
            shard.sub_cache.key = key;
            shard.sub_cache.valid = true;
        }

        if (shard.sub_cache.msgs.empty()) {
            return true;
        }
        for (const auto& msg : shard.sub_cache.msgs) {
            limiter_.acquire(1);
            shard.ws->send(std::string(msg));
        }
        derived().core_on_shard_subscribe_sent(shard, now_cycles);
        return true;
    }

    bool process_pending_subscriptions() {
        bool did_work = false;
        if (base_pending_subscribe_.load(std::memory_order_relaxed)) {
            if (base_subscribed_.load(std::memory_order_relaxed)) {
                base_pending_subscribe_.store(false, std::memory_order_relaxed);
            } else if (send_base_subscriptions()) {
                base_pending_subscribe_.store(false, std::memory_order_relaxed);
                base_subscribed_.store(true, std::memory_order_relaxed);
                did_work = true;
            }
        }

        std::shared_ptr<Shard> shard;
        {
            std::lock_guard<std::mutex> lock(pending_mtx_);
            if (!pending_subscribe_.empty()) {
                shard = pending_subscribe_.front();
                pending_subscribe_.pop_front();
            }
        }
        if (!shard || !shard->active.load(std::memory_order_relaxed)) {
            return did_work;
        }
        if (send_shard_subscriptions(*shard)) {
            shard->subscribed.store(true, std::memory_order_relaxed);
            if (active_connecting_ == shard) {
                active_connecting_.reset();
            }
            did_work = true;
        } else {
            std::lock_guard<std::mutex> lock(pending_mtx_);
            pending_subscribe_.push_back(shard);
        }
        return did_work;
    }

    bool process_connect_queue() {
        if (!derived().core_use_shards()) return false;
        if (active_connecting_) return false;
        {
            std::lock_guard<std::mutex> lock(pending_mtx_);
            if (!pending_subscribe_.empty()) {
                return false;
            }
        }
        while (!connect_queue_.empty()) {
            auto shard = connect_queue_.front();
            connect_queue_.pop_front();
            if (!shard || !shard->active.load(std::memory_order_relaxed)) continue;
            shard->connected.store(false, std::memory_order_relaxed);
            shard->subscribed.store(false, std::memory_order_relaxed);
            if (shard->ws) {
                shard->ws->start();
                active_connecting_ = shard;
                derived().core_on_shard_connect_start(*shard);
                return true;
            }
            break;
        }
        return false;
    }

    bool drain_shards() {
        std::vector<std::shared_ptr<Shard>> shards_snapshot;
        {
            std::lock_guard<std::mutex> lock(shards_mtx_);
            shards_snapshot = shards_;
        }

        bool did_work = false;
        for (auto& shard : shards_snapshot) {
            if (!shard || !shard->active.load(std::memory_order_relaxed)) continue;
            const typename WsIngressRing<SlotBytes, RingSize>::Slot* slot = nullptr;
            while (shard->ring.peek(slot)) {
                const uint64_t epoch = shard->epoch.load(std::memory_order_relaxed);
                if (slot->epoch != epoch) {
                    shard->ring.pop();
                    continue;
                }

                const uint64_t now_cycles = tsc_cycles();
                const uint64_t delay = now_cycles >= slot->ts_cycles ?
                                           (now_cycles - slot->ts_cycles) : 0;
                shard_core::update_max(shard->stats.max_delay_cycles, delay);

                derived().core_on_message(shard, std::string_view(slot->data, slot->len));
                shard->ring.pop();
                shard->stats.dequeued.fetch_add(1, std::memory_order_relaxed);
                did_work = true;
            }
        }
        return did_work;
    }

    void worker_loop() {
        derived().core_on_worker_start();
        shard_core::IdleBackoff backoff;
        while (running_.load(std::memory_order_relaxed)) {
            const uint64_t now_cycles = ticks_now_cycles();
            bool did_work = false;
            did_work |= process_pending_subscriptions();
            did_work |= process_connect_queue();
            did_work |= drain_shards();
            derived().core_periodic(now_cycles);
            // Adaptive backoff keeps latency low under load while bounding idle CPU.
            if (did_work) {
                backoff.reset();
            } else {
                backoff.idle();
            }
        }
    }

    std::vector<std::shared_ptr<Shard>> shards_;
    std::mutex shards_mtx_;
    std::deque<std::shared_ptr<Shard>> connect_queue_;
    std::shared_ptr<Shard> active_connecting_;

    std::mutex pending_mtx_;
    std::deque<std::shared_ptr<Shard>> pending_subscribe_;

    shard_core::TokenBucket limiter_;

    std::shared_ptr<WsClientAsync> base_ws_;
    std::atomic<bool> base_connected_{false};
    std::atomic<bool> base_pending_subscribe_{false};
    std::atomic<bool> base_subscribed_{false};
    SubscriptionCache base_sub_cache_{};

    std::atomic<bool> running_{false};
    std::thread worker_;
};

}  // namespace adapter
