#include "utils/error_codes.h"

[[gnu::cold]] const char* arb_error_name(arb_error_t err) {
    switch (err) {
        // Success
        case ARB_OK:                      return "ARB_OK";

        // Risk errors (100-199)
        case ARB_ERR_CIRCUIT_BREAKER:     return "ARB_ERR_CIRCUIT_BREAKER";
        case ARB_ERR_NOTIONAL_EXCEEDED:   return "ARB_ERR_NOTIONAL_EXCEEDED";
        case ARB_ERR_EDGE_BELOW_MIN:      return "ARB_ERR_EDGE_BELOW_MIN";
        case ARB_ERR_SLIP_EXCEEDED:       return "ARB_ERR_SLIP_EXCEEDED";
        case ARB_ERR_DATA_STALE:          return "ARB_ERR_DATA_STALE";
        case ARB_ERR_CONSECUTIVE_FAILS:   return "ARB_ERR_CONSECUTIVE_FAILS";
        case ARB_ERR_CONSECUTIVE_SLOW:    return "ARB_ERR_CONSECUTIVE_SLOW";
        case ARB_ERR_THROTTLE:            return "ARB_ERR_THROTTLE";
        case ARB_ERR_QUOTE_INVALID:       return "ARB_ERR_QUOTE_INVALID";
        case ARB_ERR_MIN_NOTIONAL:        return "ARB_ERR_MIN_NOTIONAL";
        case ARB_ERR_DAILY_LOSS_LIMIT:    return "ARB_ERR_DAILY_LOSS_LIMIT";
        case ARB_ERR_MAX_CONCURRENT_ORDERS: return "ARB_ERR_MAX_CONCURRENT_ORDERS";
        case ARB_ERR_KILL_SWITCH:         return "ARB_ERR_KILL_SWITCH";

        // Execution errors (200-299)
        case ARB_ERR_PARTIAL_FILL:        return "ARB_ERR_PARTIAL_FILL";
        case ARB_ERR_ORDER_REJECTED:      return "ARB_ERR_ORDER_REJECTED";
        case ARB_ERR_ORDER_TIMEOUT:       return "ARB_ERR_ORDER_TIMEOUT";
        case ARB_ERR_VENUE_UNAVAILABLE:   return "ARB_ERR_VENUE_UNAVAILABLE";
        case ARB_ERR_EDGE_DISAPPEARED:    return "ARB_ERR_EDGE_DISAPPEARED";
        case ARB_ERR_BALANCE_INSUFFICIENT: return "ARB_ERR_BALANCE_INSUFFICIENT";
        case ARB_ERR_NO_EXIT_PATH:        return "ARB_ERR_NO_EXIT_PATH";

        // Engine errors (300-399)
        case ARB_ERR_RINGBUFFER_FULL:     return "ARB_ERR_RINGBUFFER_FULL";
        case ARB_ERR_INVALID_INDICES:     return "ARB_ERR_INVALID_INDICES";
        case ARB_ERR_INVALID_PRICE:       return "ARB_ERR_INVALID_PRICE";
        case ARB_ERR_NOT_INITIALIZED:     return "ARB_ERR_NOT_INITIALIZED";
        case ARB_ERR_SEALED:              return "ARB_ERR_SEALED";

        // Allocation / general errors (400-499)
        case ARB_ERR_OOM:                 return "ARB_ERR_OOM";
        case ARB_ERR_INVALID_ARG:         return "ARB_ERR_INVALID_ARG";
        case ARB_ERR_INTERNAL:            return "ARB_ERR_INTERNAL";

        default:                          return "ARB_ERR_UNKNOWN";
    }
}
