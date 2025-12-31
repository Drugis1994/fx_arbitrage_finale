// Engine Hot Path - Tick processing and thread main loop
// Cold path (allocation, creation, destruction) is in core/infra/engine_lifecycle.cpp
// Evaluation logic is in engine_eval.cpp

#include "engine/engine_internal.h"
#include "cpu_affinity.h"

#include <chrono>
#include <exception>

#if defined(__x86_64__) || defined(_M_X64)
#include <immintrin.h>
#endif

using namespace std::chrono_literals;

// =============================================================================
// Engine Thread Main Loop (HOT PATH)
// =============================================================================

static void engine_thread_main(engine_t *e) {
    // Pin to P-core for consistent latency
    cpu_topology_t *topo = cpu_topology_get_global();
    if (topo && cpu_pinning_supported()) {
        int cpu = cpu_recommend_for_role(topo, 1);
        if (cpu >= 0) {
            cpu_pin_thread(cpu);
            cpu_set_qos_hint(true);
        }
    }

    std::vector<int> affected_pairs;
    affected_pairs.reserve(128);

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

        __builtin_prefetch(&e->matrix_lock, 1, 3);
        seqlock_write_begin(&e->matrix_lock);

        if (e->single_venue_mode && t.venue_id != e->single_venue_id) [[unlikely]] {
            ++e->venue_rejections;
        } else {
            int i0 = t.i_1b - 1;
            int j0 = t.j_1b - 1;
            e->last_tick_ts_ns = t.ts_ns;
            if (update_matrix_cell(e, i0, j0, t.venue_id, t.bid, t.ask, t.ts_ns)) {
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

            int i0 = t.i_1b - 1;
            int j0 = t.j_1b - 1;
            e->last_tick_ts_ns = t.ts_ns;
            if (update_matrix_cell(e, i0, j0, t.venue_id, t.bid, t.ask, t.ts_ns)) {
                any_price_changed = true;
                if (e->use_affected_routes) {
                    affected_pairs.push_back(i0 * e->n_ccy + j0);
                }
            }
        }

        seqlock_write_end(&e->matrix_lock);

        if (!any_price_changed && !e->eval_all_next) [[unlikely]] {
            continue;
        }

        e->snapshot_seq++;
        e->snapshot_tick_seq = e->tick_seq.load(std::memory_order_acquire);
        e->snapshot_ts_ns = ticks_now_ns();
        e->snapshot_tick_ts_ns = e->last_tick_ts_ns;

        size_t pair_threshold = static_cast<size_t>(e->n_ccy) * static_cast<size_t>(e->n_ccy) / 2;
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

int engine_push_tick(engine_t *e, int i_1b, int j_1b, int venue_id, double bid, double ask, uint64_t ts_ns) {
    if (!e) [[unlikely]] return 0;

    tick_t t;
    t.i_1b = i_1b;
    t.j_1b = j_1b;
    t.venue_id = venue_id;
    t.bid = bid;
    t.ask = ask;
    t.ts_ns = ts_ns;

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
        if ((seq & 63) == 0) [[unlikely]] {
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
    result_t r;
    if (!e->result_rb.pop(r)) return 0;
    *out = r;
    return 1;
}

size_t engine_push_results(engine_t *e, const result_t *results, size_t n) {
    if (!e || !results || n == 0) [[unlikely]] return 0;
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
