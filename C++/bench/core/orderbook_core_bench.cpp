#include "orderbook/hft_orderbook.h"
#include "core/utils/timer.h"
#include "tsc_timer.h"
#include <cstdio>

namespace {

constexpr int kIters = 200000;

void seed_book(hft::HftOrderBook& book) {
    hft::ob::ScratchBook scratch;
    scratch.reset();
    for (size_t i = 0; i < hft::ob::MAX_LEVELS; ++i) {
        double bid_px = 100.0 - static_cast<double>(i);
        double ask_px = 101.0 + static_cast<double>(i);
        scratch.bids.push(bid_px, 1.0);
        scratch.asks.push(ask_px, 1.0);
    }
    book.apply_snapshot(scratch, 1, tsc_cycles());
}

void build_updates(hft::ob::ScratchBook& scratch, int updates, bool worst_case) {
    scratch.reset();
    for (int i = 0; i < updates; ++i) {
        double px = worst_case ? (200.0 + static_cast<double>(i))
                               : (99.0 - static_cast<double>(i));
        scratch.bids.push(px, 1.0 + static_cast<double>(i));
    }
}

uint64_t bench_apply_delta(int updates, bool worst_case) {
    hft::HftOrderBook book;
    seed_book(book);

    hft::ob::ScratchBook scratch;
    build_updates(scratch, updates, worst_case);

    uint64_t seq = 2;
    uint64_t start = tsc_cycles();
    for (int i = 0; i < kIters; ++i) {
        book.apply_delta(scratch, seq++, tsc_cycles());
    }
    uint64_t end = tsc_cycles();
    return (end - start) / static_cast<uint64_t>(kIters);
}

} // namespace

int main() {
    if (tsc_init() != 0) {
        std::fprintf(stderr, "Warning: TSC timer initialization failed\n");
    }

    std::printf("orderbook_core_bench (cycles per apply_delta)\n");
    std::printf("  updates=1  : %llu\n", static_cast<unsigned long long>(bench_apply_delta(1, false)));
    std::printf("  updates=5  : %llu\n", static_cast<unsigned long long>(bench_apply_delta(5, false)));
    std::printf("  updates=20 : %llu\n", static_cast<unsigned long long>(bench_apply_delta(20, false)));
    std::printf("  worst_memmove (1): %llu\n",
                static_cast<unsigned long long>(bench_apply_delta(1, true)));
    return 0;
}
