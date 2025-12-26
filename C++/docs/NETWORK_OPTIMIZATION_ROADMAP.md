# Network Optimization Roadmap

## Executive Summary

This document outlines network optimizations for the HFT crypto arbitrage engine, prioritized by impact and implementation effort.

---

## TIER 1: High Impact (Next Sprint)

### 1.1 24-Hour Connection Rotation

**Problem**: Binance, KuCoin, and Gate.io enforce 24-hour connection limits. Connections may be dropped unexpectedly if not proactively rotated.

**Solution**: Implement connection age tracking and proactive rotation.

```cpp
// In WsClientAsync or adapter base:
struct ConnectionState {
    uint64_t connect_time_ns{0};
    static constexpr uint64_t MAX_AGE_NS = 23ULL * 3600 * 1'000'000'000; // 23 hours

    bool should_rotate() const {
        return (timer::mono_ns() - connect_time_ns) > MAX_AGE_NS;
    }
};
```

**Implementation**:
1. Add `connect_time_ns` field to adapter state
2. Set timestamp on successful WebSocket connect
3. In tick loop, check `should_rotate()` and trigger graceful reconnect
4. Ensure subscription state is preserved across rotation

**Files to modify**:
- `webosockets/common/base_adapter.h` - Add connection age tracking
- `webosockets/binance/binance_adapter.cpp` - Enable rotation
- `webosockets/kucoin/kucoin_adapter.cpp` - Enable rotation
- `webosockets/gateio/gateio_adapter.cpp` - Enable rotation

**Effort**: 2-3 hours
**Risk**: Low (graceful degradation)

---

### 1.2 Coinbase Sequence Gap Detection

**Problem**: Coinbase uses sequence numbers for message ordering. Gaps indicate missed messages which can cause stale orderbook state.

**Solution**: Track sequence numbers per channel, detect gaps, request resync.

```cpp
// Per-channel sequence tracking
struct ChannelSequence {
    int64_t last_seq{-1};
    uint64_t gap_count{0};

    bool check_and_update(int64_t seq) {
        if (last_seq >= 0 && seq != last_seq + 1) {
            gap_count++;
            // Gap detected: seq jumped from last_seq to seq
            return false; // Indicates gap
        }
        last_seq = seq;
        return true;
    }
};
```

**Implementation**:
1. Parse `sequence_num` from Coinbase messages
2. Track per-product sequence state
3. On gap: log warning, optionally request snapshot resync
4. Expose gap statistics for monitoring

**Files to modify**:
- `webosockets/coinbase/coinbase_adapter.cpp`
- `webosockets/coinbase/coinbase_ws_input.cpp` (if using new adapter)

**Effort**: 3-4 hours
**Risk**: Low

---

### 1.3 Kraken Futures Ping Support (If Needed)

**Problem**: Kraken Futures requires 60-second pings (vs 30s for Spot). If trading Futures, connections may drop.

**Solution**: Detect endpoint type and adjust ping interval.

```cpp
// In KrakenAdapter:
int get_ping_interval_sec() const {
    // Futures endpoints contain "futures" in URL
    if (ws_url_.find("futures") != std::string::npos) {
        return 60; // Futures: ping every 60s
    }
    return 30; // Spot: ping every 30s
}
```

**Files to modify**:
- `webosockets/kraken/kraken_ws_input.h`
- `webosockets/kraken/kraken_ws_output.h`

**Effort**: 30 minutes
**Risk**: None

---

## TIER 2: Medium Impact (Future Sprint)

### 2.1 Connection Pooling

**Problem**: Currently using single connection per venue. Binance allows 300 connections/5min, Bybit allows 500/5min.

**Benefit**: Parallelize large subscription sets, reduce per-connection load.

```cpp
// Connection pool concept
class VenueConnectionPool {
    std::vector<std::shared_ptr<WsClientAsync>> connections_;
    size_t max_streams_per_conn_{200};

public:
    void subscribe(const std::vector<std::string>& symbols) {
        // Distribute symbols across connections
        // Create new connection if current ones are at capacity
    }
};
```

**Use cases**:
- Subscribe to 1000+ instruments (split across 5-10 connections)
- Dedicated connection for order execution (isolation)
- Failover connections (hot standby)

**Effort**: 1-2 days
**Risk**: Medium (connection management complexity)

---

### 2.2 Binary Protocol Migration

**Problem**: All venues currently use JSON. Binary protocols (Protobuf, MessagePack) are 2-5x smaller and faster to parse.

**Current status**: No exchanges support binary WebSocket natively for public feeds.

**Alternative**: Pre-parsed message caching
```cpp
// Cache parsed instrument info to avoid repeated JSON parsing
struct CachedInstrumentInfo {
    int32_t venue_id;
    int32_t instrument_idx;
    double tick_size;
    double lot_size;
    // Pre-computed values
};
```

**Effort**: 1 day for caching, N/A for binary (not supported)
**Risk**: Low

---

### 2.3 Adaptive Rate Limiting

**Problem**: Fixed rate limits may be too conservative or aggressive depending on venue load.

**Solution**: Track 429 responses and adjust dynamically.

```cpp
class AdaptiveRateLimiter {
    int current_delay_ms_{100};
    int consecutive_429s_{0};

public:
    void on_success() {
        consecutive_429s_ = 0;
        // Slowly reduce delay
        current_delay_ms_ = std::max(50, current_delay_ms_ - 10);
    }

    void on_429() {
        consecutive_429s_++;
        // Exponential backoff
        current_delay_ms_ = std::min(5000, current_delay_ms_ * 2);
    }

    int get_delay_ms() const { return current_delay_ms_; }
};
```

**Effort**: 2-3 hours
**Risk**: Low

---

## TIER 3: Advanced Optimizations

### 3.1 CPU Affinity for Network Threads

**Problem**: Network threads may be scheduled across different CPU cores, causing cache misses.

**Solution**: Pin IO threads to specific cores.

```cpp
#ifdef __linux__
#include <pthread.h>
#include <sched.h>

void pin_to_core(int core_id) {
    cpu_set_t cpuset;
    CPU_ZERO(&cpuset);
    CPU_SET(core_id, &cpuset);
    pthread_setaffinity_np(pthread_self(), sizeof(cpu_set_t), &cpuset);
}
#endif
```

**Best practice**:
- Core 0: Reserved for OS
- Core 1: Market data IO thread
- Core 2: Order execution IO thread
- Core 3+: Trading logic

**Effort**: 1 hour
**Risk**: Low (fallback to default scheduling)

---

### 3.2 io_uring for Linux (Kernel 5.1+)

**Problem**: epoll/kqueue have syscall overhead per operation.

**Solution**: io_uring batches syscalls, reducing kernel transitions.

**Assessment**: Boost.Asio has experimental io_uring backend. Would require:
1. Boost 1.78+ with `BOOST_ASIO_HAS_IO_URING`
2. Linux kernel 5.1+
3. Significant testing

**Effort**: 1-2 weeks
**Risk**: High (platform-specific, debugging complexity)
**Recommendation**: Defer unless sub-microsecond latency required

---

### 3.3 Connection Pre-warming

**Problem**: First message after connect has higher latency (TCP slow start, TLS session establishment).

**Solution**: Establish connections proactively, keep warm with periodic pings.

```cpp
class ConnectionWarmer {
    std::vector<std::shared_ptr<WsClientAsync>> warm_connections_;

public:
    void pre_connect(const std::string& url, size_t count = 2) {
        for (size_t i = 0; i < count; ++i) {
            auto conn = create_connection(url);
            conn->set_idle_mode(true); // Don't subscribe yet
            warm_connections_.push_back(conn);
        }
    }

    std::shared_ptr<WsClientAsync> get_warm_connection() {
        if (warm_connections_.empty()) return nullptr;
        auto conn = warm_connections_.back();
        warm_connections_.pop_back();
        conn->set_idle_mode(false);
        return conn;
    }
};
```

**Effort**: 4-6 hours
**Risk**: Low

---

### 3.4 Zero-Copy Message Handling

**Current**: Messages are copied from network buffer to callback.

**Optimization**: Use string_view throughout the parsing pipeline.

**Already partially implemented**: `WsClientAsync` uses `std::string_view` for callbacks.

**Further optimization**: Ensure parsers don't copy strings unnecessarily.

```cpp
// BAD: Copies string
std::string symbol = doc["symbol"].get<std::string>();

// GOOD: Zero-copy view
std::string_view symbol = doc["symbol"].get<std::string_view>();
```

**Effort**: 2-4 hours (audit existing parsers)
**Risk**: None

---

## TIER 4: Monitoring & Observability

### 4.1 Latency Histograms

Track end-to-end latency percentiles:

```cpp
struct LatencyHistogram {
    std::array<std::atomic<uint64_t>, 100> buckets_; // 0-99ms
    std::atomic<uint64_t> overflow_{0};

    void record(uint64_t latency_us) {
        size_t bucket = latency_us / 1000; // Convert to ms
        if (bucket < buckets_.size()) {
            buckets_[bucket].fetch_add(1, std::memory_order_relaxed);
        } else {
            overflow_.fetch_add(1, std::memory_order_relaxed);
        }
    }

    // Get p50, p95, p99
    uint64_t percentile(double p) const;
};
```

### 4.2 Connection Health Dashboard

Expose metrics:
- Messages/second per venue
- Pong RTT (already tracked)
- Reconnect count
- Sequence gaps (Coinbase)
- 429 rate
- Connection age

---

## Implementation Priority Matrix

| Optimization | Impact | Effort | Risk | Priority |
|-------------|--------|--------|------|----------|
| 24h Connection Rotation | High | Low | Low | **P0** |
| Coinbase Sequence Gaps | High | Medium | Low | **P0** |
| Kraken Futures Ping | Medium | Very Low | None | **P1** |
| CPU Affinity | Medium | Low | Low | **P1** |
| Connection Pre-warming | Medium | Medium | Low | **P2** |
| Adaptive Rate Limiting | Medium | Low | Low | **P2** |
| Connection Pooling | Medium | High | Medium | **P2** |
| Zero-Copy Audit | Low | Medium | None | **P3** |
| io_uring | High | Very High | High | **P4** |

---

## Quick Wins Checklist

- [x] Increase Binance batch size (30 → 50)
- [x] Increase Bybit batch size (10 → 50)
- [x] Enable compression for Coinbase/OKX
- [x] Socket buffer tuning (256KB RX, 64KB TX)
- [x] TCP_NODELAY on all connections
- [x] TCP_QUICKACK on Linux
- [x] DNS caching
- [x] 24-hour connection rotation
- [x] Coinbase sequence tracking
- [x] CPU affinity for IO threads
- [x] Adaptive rate limiting
- [x] Orderbook validation (crossed book detection)
- [x] Venue health scoring (graceful degradation)
- [x] Latency histogram tracking (p50/p95/p99)
- [x] Message deduplication (FNV-1a ring buffer)
- [x] Zero-copy emit_error (string_view overloads)
- [x] Connection pre-warming (via preload_metadata)

---

## Connection Pre-warming

**Status**: ✅ ALREADY IMPLEMENTED (via preload_metadata)

**How it works**:
```cpp
// apps/Run.cpp - preload_metadata() warms connections BEFORE io_context starts
for (auto &v : venues) {
    v.stream->preload_metadata(...);  // sync_time() → HTTP call → warms connection
}
// ... later ...
v.stream->connect(...);  // First REST order is now fast (~10-30ms, not 80-230ms)
```

**Why `http_warm_connection()` was removed**: It was redundant and caused OpenSSL
contention when called from within io_context. The `preload_metadata()` approach
is cleaner - it warms connections as a side effect of doing necessary work.

---

## Deferred Optimizations (Planned)

### io_uring (Linux 5.1+)

**Status**: Planned for future

**Problem**: `epoll`-based async IO has syscall overhead per operation.

**Solution**: Use io_uring for batched syscalls.

**Effort**: 1-2 weeks
**Risk**: High (major architectural change, Linux-only)

---

## TIER 5: Data Quality & Resilience

### 5.1 Message Deduplication

**Problem**: Some venues may send duplicate messages on reconnect or during high load.

**Solution**: Track message IDs or sequence numbers to detect duplicates.

```cpp
class MessageDeduplicator {
    // Ring buffer of recent message hashes
    std::array<uint64_t, 1024> recent_hashes_;
    size_t idx_{0};

public:
    bool is_duplicate(std::string_view msg) {
        uint64_t hash = XXH64(msg.data(), msg.size(), 0);
        for (auto h : recent_hashes_) {
            if (h == hash) return true;
        }
        recent_hashes_[idx_++ % recent_hashes_.size()] = hash;
        return false;
    }
};
```

### 5.2 Orderbook State Validation

**Problem**: Incremental updates may corrupt orderbook state (negative qty, crossed book).

**Solution**: Periodic validation and snapshot resync.

```cpp
bool validate_orderbook(const OrderBook& book) {
    // 1. Check no negative quantities
    for (const auto& [price, qty] : book.bids) {
        if (qty < 0) return false;
    }
    // 2. Check book not crossed (best bid < best ask)
    if (!book.bids.empty() && !book.asks.empty()) {
        if (book.bids.begin()->first >= book.asks.begin()->first) {
            return false; // Crossed!
        }
    }
    return true;
}
```

### 5.3 Cross-Venue Time Synchronization

**Problem**: Different venues have different server clocks. Comparing timestamps across venues can be misleading.

**Solution**: Track clock offset per venue.

```cpp
struct VenueClockSync {
    int64_t offset_ms{0};  // Local - Venue
    uint64_t last_sync_ns{0};

    void update_from_server_time(uint64_t server_time_ms) {
        int64_t local_ms = timer::wall_ms();
        offset_ms = local_ms - static_cast<int64_t>(server_time_ms);
        last_sync_ns = timer::mono_ns();
    }

    uint64_t to_local_time(uint64_t venue_time_ms) const {
        return venue_time_ms + offset_ms;
    }
};
```

### 5.4 Graceful Degradation Modes

**Problem**: When a venue is slow or disconnected, the system should continue with remaining venues.

**Solution**: Per-venue health scoring and automatic exclusion.

```cpp
struct VenueHealth {
    std::atomic<int> score{100};  // 0-100
    static constexpr int THRESHOLD = 50;

    void on_success() { score = std::min(100, score.load() + 1); }
    void on_timeout() { score = std::max(0, score.load() - 10); }
    void on_error() { score = std::max(0, score.load() - 5); }

    bool is_healthy() const { return score.load() >= THRESHOLD; }
};
```

---

## Appendix: Venue-Specific Limits

| Venue | Max Connections | Streams/Connection | Rate Limit | Connection Timeout |
|-------|----------------|-------------------|------------|-------------------|
| Binance | 300/5min | 1024 | 5 msg/sec | 24 hours |
| Bybit | 500/5min | unlimited | - | 10 min inactivity |
| OKX | - | 100+ | 3 req/sec | - |
| Coinbase | - | unlimited | - | - |
| Kraken | 150/10min | - | - | ~1 min inactivity |
| KuCoin | - | - | - | 24 hours |
| Gate.io | - | 50/channel | 50 req/sec/channel | 24 hours |
