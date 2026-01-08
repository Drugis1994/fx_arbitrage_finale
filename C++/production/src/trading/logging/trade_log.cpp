#include "logging/trade_log.h"

#include <atomic>
#include <cerrno>
#include <chrono>
#include <cstdio>
#include <cstring>
#include <filesystem>
#include <thread>

#include "utils/ringbuffer.h"
#include "utils/ticks.h"
#include "core/config/params.h"
#include "core/utils/thread_utils.h"

namespace {
constexpr size_t TRADE_LOG_RING_CAP = params::buffers::TRADE_LOG_RING_CAPACITY;

using trade_ring_t = spsc_ring<trade_log_event_t, TRADE_LOG_RING_CAP>;

trade_ring_t g_trade_ring;
std::atomic<bool> g_trade_log_running{false};
std::atomic<bool> g_trade_log_enabled{false};
std::atomic<uint64_t> g_trade_log_dropped{0};
std::thread g_trade_log_thread;
FILE *g_trade_log_file = nullptr;

uint64_t now_epoch_ms()
{
    using namespace std::chrono;
    return (uint64_t)duration_cast<milliseconds>(system_clock::now().time_since_epoch()).count();
}

const char *type_str(trade_log_type_t t)
{
    switch (t) {
        case TRADE_LOG_TRI_START: return "tri_start";
        case TRADE_LOG_TRI_COMPLETE: return "tri_complete";
        case TRADE_LOG_TRI_ABORT: return "tri_abort";
        default: return "unknown";
    }
}

void sanitize_note(char *out, size_t out_sz, const char *in)
{
    if (!out || out_sz == 0) return;
    if (!in) {
        out[0] = '\0';
        return;
    }
    size_t w = 0;
    for (size_t r = 0; in[r] && w + 1 < out_sz; ++r) {
        char c = in[r];
        if (c == ',' || c == '\n' || c == '\r')
            c = ' ';
        out[w++] = c;
    }
    out[w] = '\0';
}

void write_header(FILE *f)
{
    fprintf(f,
            "ts_epoch_ms,ts_ns,type,venue_id,venue,route_id,mode,start_ccy,mid_ccy,end_ccy,"
            "start_amount,final_amount,pnl,edge_bps,realized_bps,note\n");
    fflush(f);
}

void write_event(FILE *f, const trade_log_event_t &ev)
{
    const char *mode = ev.is_async ? "async" : "sync";
    uint64_t ts_ns = tsc_to_ns(ev.ts_cycles);
    fprintf(f,
            "%llu,%llu,%s,%d,%s,%d,%s,%s,%s,%s,%.8f,%.8f,%.8f,%.4f,%.4f,%s\n",
            (unsigned long long)ev.ts_epoch_ms,
            (unsigned long long)ts_ns,
            type_str(ev.type),
            ev.venue_id,
            ev.venue,
            ev.route_id,
            mode,
            ev.start_ccy,
            ev.mid_ccy,
            ev.end_ccy,
            ev.start_amount,
            ev.final_amount,
            ev.pnl,
            ev.edge_bps,
            ev.realized_bps,
            ev.note);
}

void trade_log_loop()
{
    thread_utils::set_thread_name("trade_log");
    trade_log_event_t ev;
    while (g_trade_log_running.load(std::memory_order_acquire)) {
        bool wrote = false;
        while (g_trade_ring.pop(ev)) {
            write_event(g_trade_log_file, ev);
            wrote = true;
        }
        if (wrote)
            fflush(g_trade_log_file);
        std::this_thread::sleep_for(std::chrono::milliseconds(params::timing::TRADE_LOG_SLEEP_MS));
    }

    while (g_trade_ring.pop(ev)) {
        write_event(g_trade_log_file, ev);
    }
    fflush(g_trade_log_file);
}
}  // namespace

void trade_log_init(const char *path)
{
    if (!path || !*path)
        return;
    if (g_trade_log_enabled.load(std::memory_order_acquire))
        return;

    std::filesystem::path p(path);
    if (p.has_parent_path()) {
        std::error_code ec;
        std::filesystem::create_directories(p.parent_path(), ec);
    }

    g_trade_log_file = fopen(path, "a");
    if (!g_trade_log_file) {
        fprintf(stderr, "trade_log: ERROR failed to open '%s': %s\n", path, strerror(errno));
        return;
    }

    bool need_header = false;
    {
        std::error_code ec;
        if (!std::filesystem::exists(p, ec) || std::filesystem::file_size(p, ec) == 0)
            need_header = true;
    }
    if (need_header)
        write_header(g_trade_log_file);

    g_trade_log_running.store(true, std::memory_order_release);
    g_trade_log_enabled.store(true, std::memory_order_release);
    g_trade_log_thread = std::thread(trade_log_loop);
}

void trade_log_shutdown(void)
{
    if (!g_trade_log_enabled.exchange(false, std::memory_order_acq_rel))
        return;

    g_trade_log_running.store(false, std::memory_order_release);
    if (g_trade_log_thread.joinable())
        g_trade_log_thread.join();

    if (g_trade_log_file) {
        fflush(g_trade_log_file);
        fclose(g_trade_log_file);
        g_trade_log_file = nullptr;
    }
}

void trade_log_emit(const trade_log_event_t *ev)
{
    if (!ev || !g_trade_log_enabled.load(std::memory_order_relaxed))
        return;

    trade_log_event_t tmp = *ev;
    if (tmp.ts_cycles == 0)
        tmp.ts_cycles = ticks_now_cycles();
    if (tmp.ts_epoch_ms == 0)
        tmp.ts_epoch_ms = now_epoch_ms();
    sanitize_note(tmp.note, sizeof(tmp.note), tmp.note);

    if (!g_trade_ring.push(tmp)) {
        g_trade_log_dropped.fetch_add(1, std::memory_order_relaxed);
    }
}

uint64_t trade_log_dropped(void)
{
    return g_trade_log_dropped.load(std::memory_order_relaxed);
}
