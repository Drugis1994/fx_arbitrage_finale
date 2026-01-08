#pragma once

#include "Websocket/ws_constants.h"
#include "hft/hft_ws_client.h"

// WsClientAsync is now backed by the uSockets-based HFT client implementation.
using WsClientAsync = usockets_hft::HftWsClient;
