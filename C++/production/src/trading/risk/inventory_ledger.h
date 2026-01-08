#pragma once
#include <stdint.h>
#include <stddef.h>

// Inventory ledger writes are serialized internally (single-writer at a time).

#ifdef __cplusplus
extern "C" {
#endif

typedef struct inventory_ledger_config_t {
    double max_abs_diff;
    double max_rel_diff;
    const char* persist_path;
    uint64_t persist_interval_cycles;  // cycles
} inventory_ledger_config_t;

void inventory_ledger_init(const inventory_ledger_config_t* cfg);
void inventory_ledger_on_balance(int venue_id, const char* currency, double total, uint64_t ts_cycles);  // cycles
void inventory_ledger_on_fill(int venue_id, const char* symbol, int8_t side,
                              double fill_qty, double fill_price, double commission,
                              uint64_t ts_cycles);  // cycles
int inventory_ledger_get_expected(int venue_id, const char* currency, double* out_expected);
int inventory_ledger_load(const char* path);
int inventory_ledger_flush(const char* path);
void inventory_ledger_maybe_flush(uint64_t now_cycles);  // cycles

#ifdef __cplusplus
}
#endif
