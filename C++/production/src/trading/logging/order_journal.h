#pragma once
#include <stdint.h>
#include "core/config/params.h"

#ifdef __cplusplus
extern "C" {
#endif

typedef enum order_journal_type_t {
    ORDER_JOURNAL_SUBMIT = 1,
    ORDER_JOURNAL_RESULT = 2,
    ORDER_JOURNAL_EVENT = 3
} order_journal_type_t;

typedef struct order_journal_event_t {
    uint64_t ts_epoch_ms;     // Wall clock (ms since epoch)
    uint64_t ts_cycles;       // Monotonic time (cycles)
    int64_t ts_exchange_ns;   // Exchange timestamp (ns, if available)
    int venue_id;
    order_journal_type_t type;
    int event_type;           // order_bus::EventType (or -1)
    int order_type;           // order_type_t (or -1)
    int is_async;
    int rc;
    int error_code;
    char venue[params::buffers::VENUE_NAME_SIZE];
    char symbol[params::buffers::PAIR_STR_SIZE];
    char side[params::buffers::VENUE_SIDE_BUFFER_SIZE];
    char client_order_id[params::buffers::CLIENT_ID_MAX_LENGTH];
    char venue_order_id[params::buffers::VENUE_ORDER_ID_SIZE];
    double req_qty;
    double valid_qty;
    double price;
    double plan_price;
    double filled_qty;
    double avg_price;
    double last_fill_qty;
    double last_fill_price;
    double remaining_qty;
    double commission;
    double rtt_ms;
    double slip_bps;
    char note[params::buffers::NOTE_BUFFER_SIZE];
} order_journal_event_t;

// Initialize CSV log writer. Pass NULL/empty to disable.
void order_journal_init(const char *path);
void order_journal_shutdown(void);
void order_journal_emit(const order_journal_event_t *ev);
uint64_t order_journal_dropped(void);

#ifdef __cplusplus
}

namespace order_bus { struct OrderEvent; }
struct order_request_t;
struct order_result_t;

void order_journal_log_submit(const order_request_t *req, double valid_qty, bool is_async);
void order_journal_log_result(const order_request_t *req, const order_result_t *result,
                              double valid_qty, bool is_async);
void order_journal_log_bus_event(const order_bus::OrderEvent &ev);
#endif
