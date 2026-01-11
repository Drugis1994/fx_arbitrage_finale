#pragma once
// Shim: route legacy adapter websocket includes to the µSockets implementation.
// This keeps Coinbase uSockets builds off Boost.Asio/Beast while preserving include paths.
#include "../../common/websocket/ws_client_async.h"
