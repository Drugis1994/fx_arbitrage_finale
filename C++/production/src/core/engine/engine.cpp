// Engine Hot Path - Tick processing and thread main loop
// Cold path (allocation, creation, destruction) is in core/infra/engine_lifecycle.cpp
// Evaluation logic is in engine_eval.cpp

#include "engine/engine_internal.h"
#include "config/params.h"
#include "cpu_affinity.h"
#include "utils/logger.h"
#include "core/utils/thread_utils.h"

#include <chrono>
#include <exception>
#include <functional>

#if defined(__x86_64__) || defined(_M_X64)
#include <immintrin.h>
#endif

using namespace std::chrono_literals;

// Backlog coalescing thresholds (simple burst protection).
constexpr size_t TICK_COALESCE_THRESHOLD = TICK_RB_CAP / params::tuning::TICK_COALESCE_DIVISOR;
constexpr size_t RESULT_COALESCE_THRESHOLD = RESULT_RB_CAP / params::tuning::RESULT_COALESCE_DIVISOR;

namespace {
thread_local size_t tl_thread_hash = 0;
thread_local bool tl_hash_computed = false;

inline size_t get_thread_hash() {
    if (!tl_hash_computed) {
        tl_thread_hash = std::hash<std::thread::id>{}(std::this_thread::get_id());
        if (tl_thread_hash == 0) {
            tl_thread_hash = 1;
        }
        tl_hash_computed = true;
    }
    return tl_thread_hash;
}

template <typename Ring>
inline bool claim_thread(std::atomic<size_t>& slot, size_t current, const Ring& ring) {
    size_t expected = slot.load(std::memory_order_acquire);
    if (expected == 0) {
        slot.compare_exchange_strong(expected, current,
                                     std::memory_order_release,
                                     std::memory_order_relaxed);
        expected = slot.load(std::memory_order_acquire);
    }
    if (expected == current) {
        return true;
    }
    if (ring.head() == ring.tail()) {
        if (slot.compare_exchange_strong(expected, current,
                                         std::memory_order_release,
                                         std::memory_order_relaxed)) {
            return true;
        }
    }
    return false;
}
}  // namespace

// =============================================================================
// Engine Thread Main Loop (HOT PATH)
// =============================================================================

static void engine_thread_main(engine_t *e) {
    thread_utils::set_thread_name("engine");
    // Pin to P-core for consistent latency
    cpu_topology_t *topo = cpu_topology_get_global();
    if (topo && cpu_pinning_supported()) {
        int cpu = cpu_recommend_for_role(topo, params::tuning::ENGINE_THREAD_ROLE);
        if (cpu >= 0) {
            cpu_pin_thread(cpu);
            cpu_set_qos_hint(true);
        }
    }

    std::vector<int> affected_pairs;
    affected_pairs.reserve(params::buffers::RESERVE_AFFECTED_PAIRS);
    const size_t pair_count = static_cast<size_t>(e->n_ccy) * static_cast<size_t>(e->n_ccy);
    std::vector<tick_t> latest_ticks;
    std::vector<uint8_t> seen;
    std::vector<int> touched;
    if (pair_count > 0) {
        size_t reserve_count = pair_count < params::buffers::RESERVE_AFFECTED_PAIRS
            ? pair_count
            : params::buffers::RESERVE_AFFECTED_PAIRS;
        touched.reserve(reserve_count);
    }

    while (e->running.load(std::memory_order_acquire)) {
        tick_t t;
        if (!e->tick_rb.pop(t)) {
#if defined(__x86_64__) || defined(_M_X64)
            _mm_pause();
#elif defined(__aarch64__) || defined(__ARM_NEON)
            __asm__ __volatile__("yield" ::: "memory");
#endif
            continue;
        }

        affected_pairs.resize(0);
        bool any_price_changed = false;
        size_t drained = 0;
        size_t backlog = rb_occupancy(e->tick_rb);

        if (backlog >= TICK_COALESCE_THRESHOLD && pair_count > 0) [[unlikely]] {
            if (latest_ticks.empty() && pair_count > 0) {
                latest_ticks.resize(pair_count);
                seen.assign(pair_count, 0);
            }
            touched.clear();
            tick_time_t last_ts_cycles = t.ts_cycles;
            int last_venue_id = t.venue_id;

            auto record_tick = [&](const tick_t& tick) {
                if (e->single_venue_mode && tick.venue_id != e->single_venue_id) [[unlikely]] {
                    ++e->venue_rejections;
                    return;
                }
                int i0 = tick.i_1b - 1;
                int j0 = tick.j_1b - 1;
                if (i0 < 0 || j0 < 0 || i0 >= e->n_ccy || j0 >= e->n_ccy) [[unlikely]] {
                    return;
                }
                size_t idx = static_cast<size_t>(i0) * e->n_ccy + j0;
                if (!seen[idx]) {
                    seen[idx] = 1;
                    touched.push_back(static_cast<int>(idx));
                }
                latest_ticks[idx] = tick;
                last_ts_cycles = tick.ts_cycles;
                last_venue_id = tick.venue_id;
                ++drained;
            };

            record_tick(t);
            while (e->tick_rb.pop(t)) {
                record_tick(t);
            }

            e->last_tick_ts_cycles = last_ts_cycles;
            e->last_tick_venue_id = last_venue_id;

            __builtin_prefetch(&e->matrix_lock, 1, 3);
            seqlock_write_begin(&e->matrix_lock);
            for (int idx : touched) {
                int i0 = idx / e->n_ccy;
                int j0 = idx - (i0 * e->n_ccy);
                const tick_t& tick = latest_ticks[static_cast<size_t>(idx)];
                if (update_matrix_cell(e, i0, j0, tick.venue_id, tick.bid, tick.ask, tick.ts_cycles)) {
                    any_price_changed = true;
                    if (e->use_affected_routes) {
                        affected_pairs.push_back(idx);
                    }
                }
            }
            seqlock_write_end(&e->matrix_lock);

            for (int idx : touched) {
                seen[static_cast<size_t>(idx)] = 0;
            }
        } else {
            __builtin_prefetch(&e->matrix_lock, 1, 3);
            seqlock_write_begin(&e->matrix_lock);

            if (e->single_venue_mode && t.venue_id != e->single_venue_id) [[unlikely]] {
                ++e->venue_rejections;
            } else {
                ++drained;
                int i0 = t.i_1b - 1;
                int j0 = t.j_1b - 1;
                e->last_tick_ts_cycles = t.ts_cycles;
                e->last_tick_venue_id = t.venue_id;
                if (update_matrix_cell(e, i0, j0, t.venue_id, t.bid, t.ask, t.ts_cycles)) {
                    any_price_changed = true;
                    if (e->use_affected_routes) {
                        affected_pairs.push_back(i0 * e->n_ccy + j0);
                    }
                }
            }

            // Drain remaining ticks in batch
            while (e->tick_rb.pop(t)) {
                if (e->single_venue_mode && t.venue_id != e->single_venue_id) [[unlikely]] {
                    ++e->venue_rejections;
                    continue;
                }

                ++drained;
                int i0 = t.i_1b - 1;
                int j0 = t.j_1b - 1;
                e->last_tick_ts_cycles = t.ts_cycles;
                e->last_tick_venue_id = t.venue_id;
                if (update_matrix_cell(e, i0, j0, t.venue_id, t.bid, t.ask, t.ts_cycles)) {
                    any_price_changed = true;
                    if (e->use_affected_routes) {
                        affected_pairs.push_back(i0 * e->n_ccy + j0);
                    }
                }
            }

            seqlock_write_end(&e->matrix_lock);
        }

        // Coalesce during bursts: skip evaluation when backlog is high.
        if (drained >= TICK_COALESCE_THRESHOLD ||
            rb_occupancy(e->result_rb) >= RESULT_COALESCE_THRESHOLD) {
            e->eval_all_next = true;
            continue;
        }

        if (!any_price_changed && !e->eval_all_next) [[unlikely]] {
            continue;
        }

        e->snapshot_seq++;
        e->snapshot_tick_seq = e->tick_seq.load(std::memory_order_acquire);
        // Decision timestamp (cycles) captured at eval time.
        // Keep snapshot_tick_ts_cycles as ingest time for ingest->decision latency.
        const tick_time_t decision_cycles = ticks_now_cycles();
        e->snapshot_ts_cycles = decision_cycles;
        e->snapshot_tick_ts_cycles = e->last_tick_ts_cycles;
        e->snapshot_tick_venue_id = e->last_tick_venue_id;

        size_t pair_threshold = static_cast<size_t>(e->n_ccy) * static_cast<size_t>(e->n_ccy) / params::buffers::PAIR_THRESHOLD_DIVISOR;
        bool too_many_pairs = affected_pairs.size() > pair_threshold;

        if (e->use_affected_routes && !e->eval_all_next && !too_many_pairs && !affected_pairs.empty()) {
            eval_affected_routes(e, affected_pairs);
        } else {
            eval_all_routes(e);
            e->eval_all_next = false;
        }
    }
}

// =============================================================================
// Public API - Thread Control and Tick I/O (HOT PATH)
// =============================================================================

extern "C" {

// RUNTIME-DEAD under current config (sync-only, async/burst disabled)
int engine_start(engine_t *e) {
    if (!e) [[unlikely]] return 0;
    bool expected = false;
    if (!e->running.compare_exchange_strong(expected, true, std::memory_order_acq_rel))
        return 1;
    try {
        e->thread = std::thread(engine_thread_main, e);
    } catch (const std::exception& ex) {
        fprintf(stderr, "engine_start: thread creation failed: %s\n", ex.what());
        e->running.store(false, std::memory_order_release);
        return 0;
    } catch (...) {
        fprintf(stderr, "engine_start: thread creation failed: unknown exception\n");
        e->running.store(false, std::memory_order_release);
        return 0;
    }
    return 1;
}

void engine_stop(engine_t *e) {
    if (!e) [[unlikely]] return;
    if (e->running.exchange(false, std::memory_order_acq_rel)) {
        if (e->thread.joinable()) e->thread.join();
    }
}

int engine_push_tick(engine_t *e, int i_1b, int j_1b, int venue_id, double bid, double ask, tick_time_t ts_cycles) {
    if (!e) [[unlikely]] return 0;
    if (!claim_thread(e->producer_thread_hash, get_thread_hash(), e->tick_rb)) [[unlikely]] {
        return 0;
    }

    tick_t t;
    t.i_1b = i_1b;
    t.j_1b = j_1b;
    t.venue_id = venue_id;
    t.bid = bid;
    t.ask = ask;
    t.ts_cycles = ts_cycles;

    bool ok = e->tick_rb.push(t);
    if (!ok) {
        const int spin_limit = g_producer_spin_limit.load(std::memory_order_relaxed);
        int spins = 0;
        while (!ok && spins < spin_limit) {
#if defined(__x86_64__) || defined(_M_X64)
            _mm_pause();
#elif defined(__aarch64__) || defined(__ARM_NEON)
            __asm__ __volatile__("yield" ::: "memory");
#endif
            ok = e->tick_rb.push(t);
            ++spins;
        }
    }
    if (ok) {
        uint64_t old_seq = e->tick_seq.fetch_add(1, std::memory_order_release);
        ++e->ticks_received;
        uint64_t seq = old_seq + 1;
        if ((seq & params::tuning::STATS_SAMPLE_MASK) == 0) [[unlikely]] {
            size_t occ = rb_occupancy(e->tick_rb);
            if (occ > e->tick_rb_highwater) {
                e->tick_rb_highwater = occ;
            }
        }
    } else {
        ++e->ticks_dropped;
    }
    return ok ? 1 : 0;
}

int engine_pop_result(engine_t *e, result_t *out) {
    if (!e || !out) [[unlikely]] return 0;
    if (!claim_thread(e->consumer_thread_hash, get_thread_hash(), e->result_rb)) [[unlikely]] {
        return 0;
    }
    result_t r;
    if (!e->result_rb.pop(r)) return 0;
    *out = r;
    return 1;
}

size_t engine_push_results(engine_t *e, const result_t *results, size_t n) {
    if (!e || !results || n == 0) [[unlikely]] return 0;
    if (rb_occupancy(e->result_rb) >= RESULT_COALESCE_THRESHOLD) {
        e->results_dropped += n;
        return 0;
    }
    size_t pushed = 0;
    size_t dropped = 0;
    for (size_t i = 0; i < n; ++i) {
        if (e->result_rb.push(results[i])) {
            ++pushed;
        } else {
            ++dropped;
        }
    }
    e->results_emitted += pushed;
    e->results_dropped += dropped;
    return pushed;
}

} // extern "C"
