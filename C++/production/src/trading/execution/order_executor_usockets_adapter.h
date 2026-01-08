#pragma once

#include "execution/order_executor.h"

namespace execution {
struct OrderSocketExecutorConfig;
}

// Thin adapter: engine order_request_t/order_result_t <-> OrderSocketExecutor.
// Invariant: submit/poll must be called from the same engine/trading thread.
// The adapter enforces this and aborts on violation.

bool order_socket_executor_adapter_init(const execution::OrderSocketExecutorConfig& cfg);
bool order_socket_executor_adapter_start();
void order_socket_executor_adapter_stop();
void order_socket_executor_adapter_poll();

order_handle_t* order_execute_async_usockets(const order_request_t* req);
order_result_t order_execute_usockets(const order_request_t* req);
const char* order_execute_usockets_last_error();
