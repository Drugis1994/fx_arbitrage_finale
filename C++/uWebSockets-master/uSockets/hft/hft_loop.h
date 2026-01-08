#pragma once

#include <atomic>
#include <deque>
#include <functional>
#include <future>
#include <mutex>
#include <thread>
#include <utility>

extern "C" {
#include "libusockets.h"
}

namespace usockets_hft {

class Loop;

class LoopTimer {
public:
    explicit LoopTimer(Loop& loop);
    ~LoopTimer();

    LoopTimer(const LoopTimer&) = delete;
    LoopTimer& operator=(const LoopTimer&) = delete;

    void start_once_ms(int ms, std::function<void()> cb);
    void start_repeat_ms(int ms, std::function<void()> cb);
    void cancel();
    void close();

private:
    struct TimerExt {
        LoopTimer* self{nullptr};
        uint64_t token{0};
    };

    static void on_timer(us_timer_t* t);
    void handle_timer(uint64_t token);
    void arm_ms(int ms, uint64_t token);

    Loop& loop_;
    us_timer_t* timer_{nullptr};
    std::function<void()> cb_;
    std::atomic<uint64_t> token_{0};
    int repeat_ms_{0};
    std::atomic<bool> closed_{false};
};

class Loop {
public:
    using Task = std::function<void()>;

    Loop();
    ~Loop();

    Loop(const Loop&) = delete;
    Loop& operator=(const Loop&) = delete;

    us_loop_t* native_loop() const { return loop_; }

    void post(Task task);
    void run();
    void sync();
    void stop();
    bool is_loop_thread() const { return std::this_thread::get_id() == loop_thread_id_; }
    bool is_running() const { return running_.load(std::memory_order_relaxed); }

private:
    static void on_wakeup(us_loop_t* loop);
    static void noop_pre(us_loop_t*) {}
    static void noop_post(us_loop_t*) {}
    void drain_tasks();

    us_loop_t* loop_{nullptr};
    us_timer_t* keepalive_{nullptr};
    std::mutex queue_mtx_;
    std::deque<Task> queue_;
    std::atomic<bool> running_{false};
    std::atomic<bool> stop_requested_{false};
    std::thread::id loop_thread_id_{};
};

inline LoopTimer::LoopTimer(Loop& loop)
    : loop_(loop) {
    if (loop_.native_loop()) {
        timer_ = us_create_timer(loop_.native_loop(), 0, sizeof(TimerExt));
        if (timer_) {
            auto* ext = static_cast<TimerExt*>(us_timer_ext(timer_));
            ext->self = this;
            ext->token = 0;
        }
    }
}

inline LoopTimer::~LoopTimer() {
    close();
}

inline void LoopTimer::start_once_ms(int ms, std::function<void()> cb) {
    if (!timer_) return;
    cb_ = std::move(cb);
    repeat_ms_ = 0;
    const uint64_t token = token_.fetch_add(1, std::memory_order_relaxed) + 1;
    arm_ms(ms, token);
}

inline void LoopTimer::start_repeat_ms(int ms, std::function<void()> cb) {
    if (!timer_) return;
    cb_ = std::move(cb);
    repeat_ms_ = ms;
    const uint64_t token = token_.fetch_add(1, std::memory_order_relaxed) + 1;
    arm_ms(ms, token);
}

inline void LoopTimer::cancel() {
    cb_ = nullptr;
    repeat_ms_ = 0;
    token_.fetch_add(1, std::memory_order_relaxed);
}

inline void LoopTimer::close() {
    if (closed_.exchange(true, std::memory_order_relaxed)) return;
    if (!timer_) return;
    cancel();
    if (!loop_.is_loop_thread() && loop_.is_running()) {
        us_timer_t* timer = timer_;
        loop_.post([timer]() {
            us_timer_close(timer);
        });
        loop_.sync();
    } else {
        us_timer_close(timer_);
    }
    timer_ = nullptr;
}

inline void LoopTimer::arm_ms(int ms, uint64_t token) {
    if (!timer_) return;
    auto* ext = static_cast<TimerExt*>(us_timer_ext(timer_));
    ext->token = token;
    us_timer_set(timer_, &LoopTimer::on_timer, ms, 0);
}

inline void LoopTimer::on_timer(us_timer_t* t) {
    if (!t) return;
    auto* ext = static_cast<TimerExt*>(us_timer_ext(t));
    if (!ext || !ext->self) return;
    ext->self->handle_timer(ext->token);
}

inline void LoopTimer::handle_timer(uint64_t token) {
    if (token != token_.load(std::memory_order_relaxed)) return;
    if (!cb_) return;
    cb_();
    if (repeat_ms_ > 0 && token == token_.load(std::memory_order_relaxed)) {
        arm_ms(repeat_ms_, token);
    }
}

inline Loop::Loop() {
    loop_ = us_create_loop(nullptr, &Loop::on_wakeup, &Loop::noop_pre, &Loop::noop_post, sizeof(Loop*));
    if (loop_) {
        auto* ext = static_cast<Loop**>(us_loop_ext(loop_));
        if (ext) {
            *ext = this;
        }
        keepalive_ = us_create_timer(loop_, 0, 0);
    }
}

inline Loop::~Loop() {
    stop();
    if (running_.load(std::memory_order_relaxed)) return;
    if (loop_) {
        us_loop_free(loop_);
        loop_ = nullptr;
    }
}

inline void Loop::post(Task task) {
    if (!loop_ || !task) return;
    {
        std::lock_guard<std::mutex> lock(queue_mtx_);
        queue_.push_back(std::move(task));
    }
    us_wakeup_loop(loop_);
}

inline void Loop::run() {
    if (!loop_) return;
    loop_thread_id_ = std::this_thread::get_id();
    running_.store(true, std::memory_order_relaxed);
    us_loop_run(loop_);
    running_.store(false, std::memory_order_relaxed);
    loop_thread_id_ = std::thread::id{};
}

inline void Loop::sync() {
    if (!loop_) return;
    if (!running_.load(std::memory_order_relaxed) || is_loop_thread()) {
        drain_tasks();
        return;
    }
    std::promise<void> done;
    auto fut = done.get_future();
    post([&done]() { done.set_value(); });
    fut.wait();
}

inline void Loop::stop() {
    if (!loop_) return;
    if (stop_requested_.exchange(true, std::memory_order_relaxed)) return;
    post([this]() {
        if (keepalive_) {
            us_timer_close(keepalive_);
            keepalive_ = nullptr;
        }
    });
    sync();
}

inline void Loop::on_wakeup(us_loop_t* loop) {
    if (!loop) return;
    auto* ext = static_cast<Loop**>(us_loop_ext(loop));
    if (!ext || !*ext) return;
    (*ext)->drain_tasks();
}

inline void Loop::drain_tasks() {
    std::deque<Task> local;
    {
        std::lock_guard<std::mutex> lock(queue_mtx_);
        if (queue_.empty()) return;
        local.swap(queue_);
    }
    for (auto& task : local) {
        if (!task) continue;
        try {
            task();
        } catch (...) {
        }
    }
}

} // namespace usockets_hft
