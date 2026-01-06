#pragma once

#include "core/infra.h"
#include "core/timing.h"
#include "core/buffers.h"
#include "core/tuning.h"

#include "risk/common.h"
#include "risk/pair_arb.h"
#include "risk/triangle.h"
#include "risk/unwind.h"
#include "risk/reconciler.h"

#include "network/http.h"
#include "network/websocket.h"
#include "network/rate_limits.h"
#include "network/backoff.h"

#include "venues/binance.h"
#include "venues/bybit.h"
#include "venues/okx.h"
#include "venues/coinbase.h"
#include "venues/kraken.h"
#include "venues/gateio.h"
#include "venues/kucoin.h"

static_assert(
    params::network::RECV_WINDOW_MS ==
    params::venues::binance::RECV_WINDOW_MS,
    "Temporary invariant: global recvWindow must match Binance venue value"
);

#include "execution/sync.h"
#include "execution/async.h"
#include "execution/burst.h"
#include "execution/pinning.h"

#include "health/metrics.h"
#include "health/wal.h"
#include "health/recovery.h"
#include "health/memory.h"

#include "apps/modes.h"
#include "apps/logging.h"
#include "apps/ports.h"
