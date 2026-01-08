#include "risk/inventory_ledger.h"

#include <string.h>
#include <math.h>
#include <mutex>
#include <string>
#include <atomic>
#include <stdio.h>
#include <errno.h>
#include <unistd.h>

#include "core/config/params.h"
#include "risk/balance_cache.h"
#include "registry/instrument_registry.h"
#include "risk/risk_controller.h"
#include "utils/logger.h"
#include "utils/ticks.h"

typedef struct inventory_entry_t {
    char currency[params::buffers::CURRENCY_BUFFER_SIZE];
    double baseline_total;
    double delta;
    uint64_t last_balance_cycles;
    uint64_t last_event_cycles;
    int valid;
} inventory_entry_t;

typedef struct venue_inventory_t {
    int venue_id;
    size_t used;
    inventory_entry_t entries[BALANCE_CACHE_MAX_CURRENCIES];
} venue_inventory_t;

static venue_inventory_t g_venues[BALANCE_CACHE_MAX_VENUES];
static std::mutex g_lock;
static std::atomic_flag g_flush_in_progress = ATOMIC_FLAG_INIT;

static inventory_ledger_config_t g_cfg = {
    .max_abs_diff = params::risk::MAX_ABS_DIFF,
    .max_rel_diff = params::risk::MAX_REL_DIFF,
    .persist_path = nullptr,
    .persist_interval_cycles = 0
};
static std::string g_persist_path;
static uint64_t g_persist_interval_cycles = 0;
static std::atomic<uint64_t> g_last_persist_cycles{0};
static std::atomic<uint64_t> g_dirty_seq{0};
static std::atomic<uint64_t> g_last_persist_seq{0};

static venue_inventory_t* get_venue(int venue_id)
{
    if (venue_id < 0 || venue_id >= BALANCE_CACHE_MAX_VENUES)
        return nullptr;
    venue_inventory_t* v = &g_venues[venue_id];
    if (v->venue_id != venue_id) {
        v->venue_id = venue_id;
        v->used = 0;
        for (size_t i = 0; i < BALANCE_CACHE_MAX_CURRENCIES; ++i)
            v->entries[i] = inventory_entry_t{};
    }
    return v;
}

static inventory_entry_t* find_entry(venue_inventory_t* v, const char* currency)
{
    if (!v || !currency)
        return nullptr;
    for (size_t i = 0; i < v->used; ++i) {
        if (strcmp(v->entries[i].currency, currency) == 0)
            return &v->entries[i];
    }
    return nullptr;
}

static inventory_entry_t* get_or_create_entry(venue_inventory_t* v, const char* currency)
{
    if (!v || !currency)
        return nullptr;
    inventory_entry_t* e = find_entry(v, currency);
    if (e)
        return e;
    if (v->used >= BALANCE_CACHE_MAX_CURRENCIES)
        return nullptr;
    inventory_entry_t* slot = &v->entries[v->used++];
    memset(slot, 0, sizeof(*slot));
    strncpy(slot->currency, currency, sizeof(slot->currency) - 1);
    slot->currency[sizeof(slot->currency) - 1] = '\0';
    return slot;
}

static bool split_symbol(const char* symbol, char* base, size_t base_sz, char* quote, size_t quote_sz)
{
    if (!symbol || !base || !quote)
        return false;
    char canon[params::buffers::CANONICAL_BUFFER_SIZE];
    if (!instrument_canonicalize(symbol, canon, sizeof(canon)))
        return false;
    char* slash = strchr(canon, '/');
    if (!slash)
        return false;
    *slash = '\0';
    const char* base_src = canon;
    const char* quote_src = slash + 1;
    if (!base_src[0] || !quote_src[0])
        return false;
    strncpy(base, base_src, base_sz - 1);
    base[base_sz - 1] = '\0';
    strncpy(quote, quote_src, quote_sz - 1);
    quote[quote_sz - 1] = '\0';
    return true;
}

static void mark_dirty(void)
{
    g_dirty_seq.fetch_add(1, std::memory_order_relaxed);
}

void inventory_ledger_init(const inventory_ledger_config_t* cfg)
{
    if (cfg) {
        g_cfg = *cfg;
    } else {
        g_cfg.max_abs_diff = params::risk::MAX_ABS_DIFF;
        g_cfg.max_rel_diff = params::risk::MAX_REL_DIFF;
        g_cfg.persist_path = nullptr;
        g_cfg.persist_interval_cycles = 0;
    }

    g_persist_path = (g_cfg.persist_path && g_cfg.persist_path[0]) ? g_cfg.persist_path : "";
    g_persist_interval_cycles = g_cfg.persist_interval_cycles;
    g_last_persist_cycles.store(0, std::memory_order_relaxed);
    g_dirty_seq.store(0, std::memory_order_relaxed);
    g_last_persist_seq.store(0, std::memory_order_relaxed);

    {
        std::lock_guard<std::mutex> lock(g_lock);
        for (int v = 0; v < BALANCE_CACHE_MAX_VENUES; ++v) {
            g_venues[v] = venue_inventory_t{};
        }
    }

    if (!g_persist_path.empty()) {
        inventory_ledger_load(g_persist_path.c_str());
    }
}

void inventory_ledger_on_balance(int venue_id, const char* currency, double total, uint64_t ts_cycles)
{
    if (!currency || !(total >= 0.0))
        return;
    std::lock_guard<std::mutex> lock(g_lock);
    venue_inventory_t* v = get_venue(venue_id);
    if (!v)
        return;
    inventory_entry_t* e = get_or_create_entry(v, currency);
    if (!e)
        return;

    if (e->last_balance_cycles != 0) {
        double expected = e->baseline_total + e->delta;
        double diff = total - expected;
        double abs_diff = fabs(diff);
        double rel_limit = g_cfg.max_rel_diff * (fabs(total) > params::tuning::ZERO_TOLERANCE ? fabs(total) : 1.0);
        double limit = g_cfg.max_abs_diff > rel_limit ? g_cfg.max_abs_diff : rel_limit;
        if (abs_diff > limit) {
            log_warn("inventory", "reconcile_mismatch",
                     "v%d %s expected=%.8f actual=%.8f diff=%.8f",
                     venue_id, currency, expected, total, diff);
            risk_kill_switch_trigger("inventory_reconcile_mismatch");
        }
    }

    e->baseline_total = total;
    e->delta = 0.0;
    e->last_balance_cycles = ts_cycles;
    e->valid = 1;
    mark_dirty();
}

void inventory_ledger_on_fill(int venue_id, const char* symbol, int8_t side,
                              double fill_qty, double fill_price, double commission,
                              uint64_t ts_cycles)
{
    if (!symbol || !(fill_qty > 0.0) || !(fill_price > 0.0))
        return;
    if (side != 1 && side != -1)
        return;

    char base[params::buffers::CURRENCY_BUFFER_SIZE], quote[params::buffers::CURRENCY_BUFFER_SIZE];
    if (!split_symbol(symbol, base, sizeof(base), quote, sizeof(quote)))
        return;

    double quote_delta = fill_qty * fill_price;
    double base_delta = fill_qty;
    if (side > 0) {
        // buy: base increases, quote decreases
        quote_delta = -quote_delta;
    } else {
        // sell: base decreases, quote increases
        base_delta = -base_delta;
    }

    std::lock_guard<std::mutex> lock(g_lock);
    venue_inventory_t* v = get_venue(venue_id);
    if (!v)
        return;
    inventory_entry_t* base_entry = get_or_create_entry(v, base);
    inventory_entry_t* quote_entry = get_or_create_entry(v, quote);
    if (base_entry) {
        base_entry->delta += base_delta;
        base_entry->last_event_cycles = ts_cycles;
        base_entry->valid = 1;
    }
    if (quote_entry) {
        quote_entry->delta += quote_delta;
        if (commission > 0.0) {
            // Commission asset is unknown in events; assume quote currency for safety.
            quote_entry->delta -= commission;
        }
        quote_entry->last_event_cycles = ts_cycles;
        quote_entry->valid = 1;
    }
    mark_dirty();
}

int inventory_ledger_get_expected(int venue_id, const char* currency, double* out_expected)
{
    if (!out_expected)
        return 0;
    std::lock_guard<std::mutex> lock(g_lock);
    venue_inventory_t* v = get_venue(venue_id);
    if (!v)
        return 0;
    inventory_entry_t* e = find_entry(v, currency);
    if (!e || !e->valid)
        return 0;
    *out_expected = e->baseline_total + e->delta;
    return 1;
}

int inventory_ledger_load(const char* path)
{
    if (!path || !path[0])
        return 0;
    FILE* f = fopen(path, "r");
    if (!f)
        return 0;

    size_t count = 0;
    {
        std::lock_guard<std::mutex> lock(g_lock);
        for (int v = 0; v < BALANCE_CACHE_MAX_VENUES; ++v) {
            g_venues[v] = venue_inventory_t{};
        }

        char line[params::buffers::LOG_LINE_BUFFER_SIZE];
        while (fgets(line, sizeof(line), f)) {
            if (line[0] == '#' || line[0] == '\n')
                continue;
            int venue_id = 0;
            char currency[params::buffers::CURRENCY_BUFFER_SIZE] = {};
            double baseline = 0.0;
            double delta = 0.0;
            unsigned long long last_balance = 0;
            unsigned long long last_event = 0;
            int valid = 0;
            int parsed = sscanf(line, "%d,%15[^,],%lf,%lf,%llu,%llu,%d",
                                &venue_id, currency, &baseline, &delta,
                                &last_balance, &last_event, &valid);
            if (parsed != 7)
                continue;
            venue_inventory_t* v = get_venue(venue_id);
            if (!v)
                continue;
            inventory_entry_t* e = get_or_create_entry(v, currency);
            if (!e)
                continue;
            e->baseline_total = baseline;
            e->delta = delta;
            e->last_balance_cycles = (uint64_t)last_balance;
            e->last_event_cycles = (uint64_t)last_event;
            e->valid = valid ? 1 : 0;
            count++;
        }
    }

    fclose(f);
    g_dirty_seq.store(0, std::memory_order_release);
    g_last_persist_seq.store(g_dirty_seq.load(std::memory_order_relaxed), std::memory_order_relaxed);
    log_info("inventory", "ledger_loaded", "loaded %zu entries from %s", count, path);
    return 1;
}

int inventory_ledger_flush(const char* path)
{
    if (g_flush_in_progress.test_and_set(std::memory_order_acquire))
        return 0;

    const char* out_path = (path && path[0]) ? path :
                           (!g_persist_path.empty() ? g_persist_path.c_str() : nullptr);
    if (!out_path) {
        g_flush_in_progress.clear(std::memory_order_release);
        return 0;
    }

    char tmp_path[params::buffers::FILE_PATH_BUFFER_SIZE];
    snprintf(tmp_path, sizeof(tmp_path), "%s.tmp", out_path);
    FILE* f = fopen(tmp_path, "w");
    if (!f) {
        log_warn("inventory", "persist_open_failed", "%s (errno=%d)", tmp_path, errno);
        g_flush_in_progress.clear(std::memory_order_release);
        return 0;
    }

    fprintf(f, "#inventory_ledger_v1\n");
    fprintf(f, "venue_id,currency,baseline_total,delta,last_balance_cycles,last_event_cycles,valid\n");

    size_t count = 0;
    {
        std::lock_guard<std::mutex> lock(g_lock);
        for (int v = 0; v < BALANCE_CACHE_MAX_VENUES; ++v) {
            venue_inventory_t* venue = &g_venues[v];
            if (venue->used == 0)
                continue;
            for (size_t i = 0; i < venue->used; ++i) {
                const inventory_entry_t& e = venue->entries[i];
                if (!e.currency[0])
                    continue;
                fprintf(f, "%d,%s,%.10f,%.10f,%llu,%llu,%d\n",
                        venue->venue_id,
                        e.currency,
                        e.baseline_total,
                        e.delta,
                        (unsigned long long)e.last_balance_cycles,
                        (unsigned long long)e.last_event_cycles,
                        e.valid ? 1 : 0);
                count++;
            }
        }
    }

    fflush(f);
#if defined(__unix__) || defined(__APPLE__)
    fsync(fileno(f));
#endif
    fclose(f);

    if (rename(tmp_path, out_path) != 0) {
        log_warn("inventory", "persist_rename_failed", "%s -> %s (errno=%d)",
                 tmp_path, out_path, errno);
        g_flush_in_progress.clear(std::memory_order_release);
        return 0;
    }

    log_info("inventory", "ledger_persisted", "persisted %zu entries to %s", count, out_path);
    g_flush_in_progress.clear(std::memory_order_release);
    return 1;
}

void inventory_ledger_maybe_flush(uint64_t now_cycles)
{
    if (g_persist_interval_cycles == 0 || g_persist_path.empty())
        return;
    uint64_t seq = g_dirty_seq.load(std::memory_order_acquire);
    uint64_t last_seq = g_last_persist_seq.load(std::memory_order_relaxed);
    if (seq == last_seq)
        return;
    uint64_t last = g_last_persist_cycles.load(std::memory_order_relaxed);
    if (last != 0 && now_cycles - last < g_persist_interval_cycles)
        return;
    if (inventory_ledger_flush(nullptr)) {
        uint64_t seq_after = g_dirty_seq.load(std::memory_order_relaxed);
        if (seq_after == seq) {
            g_last_persist_seq.store(seq_after, std::memory_order_relaxed);
            g_last_persist_cycles.store(now_cycles, std::memory_order_relaxed);
        }
    }
}
