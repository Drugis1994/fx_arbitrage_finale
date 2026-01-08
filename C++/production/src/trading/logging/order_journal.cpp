#include "logging/order_journal.h"

#include <atomic>
#include <cerrno>
#include <chrono>
#include <cstdio>
#include <cstring>
#include <filesystem>
#include <thread>

#include "execution/order_executor.h"
#include "utils/mpsc_ring.h"  // Lock-free MPSC queue (replaces mutex-protected SPSC)
#include "utils/ticks.h"
#include "infra/tsc_timer.h"
#include "core/config/params.h"
#include "core/utils/thread_utils.h"
#include "../adapters/order_event_bus/order_event_types.h"

namespace {
constexpr size_t ORDER_JOURNAL_RING_CAP = params::buffers::LOG_RING_CAPACITY;

// MPSC queue: multiple executor threads can push concurrently without mutex
using order_ring_t = mpsc_ring<order_journal_event_t, ORDER_JOURNAL_RING_CAP>;

order_ring_t g_order_ring;
// REMOVED: std::mutex g_order_ring_mtx (now using lock-free MPSC)
std::atomic<bool> g_order_journal_running{false};
std::atomic<bool> g_order_journal_enabled{false};
std::atomic<uint64_t> g_order_journal_dropped{0};
std::thread g_order_journal_thread;
FILE *g_order_journal_file = nullptr;

uint64_t now_epoch_ms()
{
    using namespace std::chrono;
    return (uint64_t)duration_cast<milliseconds>(system_clock::now().time_since_epoch()).count();
}

const char *type_str(order_journal_type_t t)
{
    switch (t) {
        case ORDER_JOURNAL_SUBMIT: return "submit";
        case ORDER_JOURNAL_RESULT: return "result";
        case ORDER_JOURNAL_EVENT:  return "event";
        default:                   return "unknown";
    }
}

const char *event_type_str(int t)
{
    if (t < 0) return "";
    return order_bus::str::event_type(static_cast<order_bus::EventType>(t));
}

const char *order_type_str(int t)
{
    if (t < 0) return "";
    switch (static_cast<order_type_t>(t)) {
        case ORDER_TYPE_MARKET: return "market";
        case ORDER_TYPE_LIMIT:  return "limit";
        case ORDER_TYPE_IOC:    return "ioc";
        case ORDER_TYPE_FOK:    return "fok";
        default:                return "unknown";
    }
}

const char *side_str_from_int(int8_t s)
{
    return (s > 0) ? "buy" : (s < 0 ? "sell" : "");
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

void copy_str(char *dst, size_t dst_sz, const char *src)
{
    if (!dst || dst_sz == 0) return;
    if (!src) {
        dst[0] = '\0';
        return;
    }
    size_t len = strlen(src);
    size_t copy_len = (len < dst_sz - 1) ? len : dst_sz - 1;
    memcpy(dst, src, copy_len);
    dst[copy_len] = '\0';
}

void write_header(FILE *f)
{
    fprintf(f,
            "ts_epoch_ms,ts_ns,ts_exchange_ns,kind,event_type,venue_id,venue,symbol,side,order_type,"
            "req_qty,valid_qty,price,plan_price,filled_qty,avg_price,last_fill_qty,last_fill_price,"
            "remaining_qty,commission,rc,error_code,rtt_ms,slip_bps,client_order_id,venue_order_id,note\n");
    fflush(f);
}

void write_event(FILE *f, const order_journal_event_t &ev)
{
    uint64_t ts_ns = tsc_to_ns(ev.ts_cycles);
    fprintf(f,
            "%llu,%llu,%lld,%s,%s,%d,%s,%s,%s,%s,"
            "%.8f,%.8f,%.8f,%.8f,%.8f,%.8f,%.8f,%.8f,%.8f,%.8f,%d,%d,%.3f,%.3f,%s,%s,%s\n",
            (unsigned long long)ev.ts_epoch_ms,
            (unsigned long long)ts_ns,
            (long long)ev.ts_exchange_ns,
            type_str(ev.type),
            event_type_str(ev.event_type),
            ev.venue_id,
            ev.venue,
            ev.symbol,
            ev.side,
            order_type_str(ev.order_type),
            ev.req_qty,
            ev.valid_qty,
            ev.price,
            ev.plan_price,
            ev.filled_qty,
            ev.avg_price,
            ev.last_fill_qty,
            ev.last_fill_price,
            ev.remaining_qty,
            ev.commission,
            ev.rc,
            ev.error_code,
            ev.rtt_ms,
            ev.slip_bps,
            ev.client_order_id,
            ev.venue_order_id,
            ev.note);
}

void order_journal_loop()
{
    thread_utils::set_thread_name("order_jnl");
    order_journal_event_t ev;
    while (g_order_journal_running.load(std::memory_order_acquire)) {
        bool wrote = false;
        while (g_order_ring.pop(ev)) {
            write_event(g_order_journal_file, ev);
            wrote = true;
        }
        if (wrote)
            fflush(g_order_journal_file);
        std::this_thread::sleep_for(std::chrono::milliseconds(params::timing::ORDER_JOURNAL_SLEEP_MS));
    }

    while (g_order_ring.pop(ev)) {
        write_event(g_order_journal_file, ev);
    }
    fflush(g_order_journal_file);
}

bool journal_enabled()
{
    return g_order_journal_enabled.load(std::memory_order_relaxed);
}
}  // namespace

void order_journal_init(const char *path)
{
    if (!path || !*path)
        return;
    if (g_order_journal_enabled.load(std::memory_order_acquire))
        return;

    std::filesystem::path p(path);
    if (p.has_parent_path()) {
        std::error_code ec;
        std::filesystem::create_directories(p.parent_path(), ec);
    }

    g_order_journal_file = fopen(path, "a");
    if (!g_order_journal_file) {
        fprintf(stderr, "order_journal: ERROR failed to open '%s': %s\n", path, strerror(errno));
        return;
    }

    bool need_header = false;
    {
        std::error_code ec;
        if (!std::filesystem::exists(p, ec) || std::filesystem::file_size(p, ec) == 0)
            need_header = true;
    }
    if (need_header)
        write_header(g_order_journal_file);

    g_order_journal_running.store(true, std::memory_order_release);
    g_order_journal_enabled.store(true, std::memory_order_release);
    g_order_journal_thread = std::thread(order_journal_loop);
}

void order_journal_shutdown(void)
{
    if (!g_order_journal_enabled.exchange(false, std::memory_order_acq_rel))
        return;

    g_order_journal_running.store(false, std::memory_order_release);
    if (g_order_journal_thread.joinable())
        g_order_journal_thread.join();

    if (g_order_journal_file) {
        fflush(g_order_journal_file);
        fclose(g_order_journal_file);
        g_order_journal_file = nullptr;
    }
}

void order_journal_emit(const order_journal_event_t *ev)
{
    if (!ev || !journal_enabled())
        return;

    order_journal_event_t tmp = *ev;
    if (tmp.ts_cycles == 0)
        tmp.ts_cycles = ticks_now_cycles();
    if (tmp.ts_epoch_ms == 0)
        tmp.ts_epoch_ms = now_epoch_ms();
    sanitize_note(tmp.note, sizeof(tmp.note), tmp.note);

    // Lock-free push: MPSC queue handles concurrent producers safely
    if (!g_order_ring.push(tmp)) {
        g_order_journal_dropped.fetch_add(1, std::memory_order_relaxed);
    }
}

uint64_t order_journal_dropped(void)
{
    return g_order_journal_dropped.load(std::memory_order_relaxed);
}

void order_journal_log_submit(const order_request_t *req, double valid_qty, bool is_async)
{
    if (!journal_enabled() || !req || !req->venue)
        return;

    order_journal_event_t ev{};
    ev.type = ORDER_JOURNAL_SUBMIT;
    ev.event_type = -1;
    ev.order_type = static_cast<int>(req->type);
    ev.is_async = is_async ? 1 : 0;
    ev.venue_id = req->venue->venue_id;
    ev.req_qty = req->qty;
    ev.valid_qty = valid_qty;
    ev.price = req->price;
    ev.plan_price = req->plan_price;
    copy_str(ev.venue, sizeof(ev.venue), req->venue->name ? req->venue->name : "unknown");
    copy_str(ev.symbol, sizeof(ev.symbol), req->symbol);
    copy_str(ev.side, sizeof(ev.side), req->side);
    copy_str(ev.note, sizeof(ev.note), "submit");

    order_journal_emit(&ev);
}

void order_journal_log_result(const order_request_t *req, const order_result_t *result,
                              double valid_qty, bool is_async)
{
    if (!journal_enabled() || !req || !req->venue || !result)
        return;

    order_journal_event_t ev{};
    ev.type = ORDER_JOURNAL_RESULT;
    ev.event_type = -1;
    ev.order_type = static_cast<int>(req->type);
    ev.is_async = is_async ? 1 : 0;
    ev.venue_id = req->venue->venue_id;
    ev.req_qty = req->qty;
    ev.valid_qty = (valid_qty > 0.0) ? valid_qty : result->valid_qty;
    ev.price = req->price;
    ev.plan_price = req->plan_price;
    ev.filled_qty = result->fill.size;
    ev.avg_price = result->fill.price;
    ev.last_fill_qty = result->fill.size;
    ev.last_fill_price = result->fill.price;
    ev.commission = result->fill.commission;
    ev.rtt_ms = result->rtt_ms;
    ev.slip_bps = result->slip_bps;
    ev.rc = result->rc;
    ev.ts_cycles = result->fill.ts_local_cycles;
    copy_str(ev.venue, sizeof(ev.venue), req->venue->name ? req->venue->name : "unknown");
    copy_str(ev.symbol, sizeof(ev.symbol), req->symbol);
    copy_str(ev.side, sizeof(ev.side), req->side);
    if (result->fill.order_id[0]) {
        copy_str(ev.venue_order_id, sizeof(ev.venue_order_id), result->fill.order_id);
    }
    if (result->error_msg) {
        copy_str(ev.note, sizeof(ev.note), result->error_msg);
    }

    order_journal_emit(&ev);
}

void order_journal_log_bus_event(const order_bus::OrderEvent &ev)
{
    if (!journal_enabled())
        return;

    order_journal_event_t out{};
    out.type = ORDER_JOURNAL_EVENT;
    out.event_type = static_cast<int>(ev.type);
    out.order_type = -1;
    out.venue_id = ev.venue_id;
    out.error_code = ev.error_code;
    out.ts_cycles = ev.ts_local_cycles > 0 ? static_cast<uint64_t>(ev.ts_local_cycles) : ticks_now_cycles();
    out.ts_exchange_ns = ev.ts_exchange_ns;
    copy_str(out.venue, sizeof(out.venue), order_bus::str::venue(ev.venue_id));
    copy_str(out.symbol, sizeof(out.symbol), ev.symbol);
    copy_str(out.side, sizeof(out.side), side_str_from_int(ev.side));
    copy_str(out.client_order_id, sizeof(out.client_order_id), ev.client_order_id);
    copy_str(out.venue_order_id, sizeof(out.venue_order_id), ev.venue_order_id);
    out.filled_qty = ev.filled_qty;
    out.avg_price = ev.avg_price;
    out.last_fill_qty = ev.last_fill_qty;
    out.last_fill_price = ev.last_fill_price;
    out.remaining_qty = ev.remaining_qty;
    out.commission = ev.commission;

    order_journal_emit(&out);
}
