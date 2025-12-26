#pragma once
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef enum trade_log_type_t {
    TRADE_LOG_TRI_START = 1,
    TRADE_LOG_TRI_COMPLETE = 2,
    TRADE_LOG_TRI_ABORT = 3
} trade_log_type_t;

typedef struct trade_log_event_t {
    uint64_t ts_epoch_ms;     // Wall clock (ms since epoch)
    uint64_t ts_ns;           // Monotonic time (ns)
    int venue_id;
    int route_id;
    int is_async;
    trade_log_type_t type;
    char venue[16];
    char start_ccy[8];
    char mid_ccy[8];
    char end_ccy[8];
    double start_amount;
    double final_amount;
    double pnl;
    double edge_bps;          // Signal edge (bps)
    double realized_bps;      // Realized edge (bps)
    char note[64];
} trade_log_event_t;

// Initialize CSV log writer. Pass NULL/empty to disable.
void trade_log_init(const char *path);
void trade_log_shutdown(void);
void trade_log_emit(const trade_log_event_t *ev);
uint64_t trade_log_dropped(void);

#ifdef __cplusplus
}
#endif
