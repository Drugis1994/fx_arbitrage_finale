# Exchange Adapters

This directory contains implementations for connecting to cryptocurrency exchanges and processing market data / order execution.

## Supported Exchanges

| Exchange | Market Data | Order Execution | Status |
|----------|-------------|-----------------|--------|
| **Binance** | WebSocket + REST | REST + WebSocket API + FIX | ✅ Production |
| **OKX** | WebSocket + REST | REST + WebSocket API | ✅ Production |
| **Bybit** | WebSocket + REST | REST + WebSocket API | ✅ Production |
| **Kraken** | WebSocket + REST | REST + WebSocket API | ✅ Production |
| **Coinbase** | WebSocket + REST | REST only | ✅ Production |
| **KuCoin** | WebSocket + REST | REST only | ✅ Production |
| **Gate.io** | WebSocket + REST | REST only | ✅ Production |
| **Binance FIX** | FIX Protocol | FIX Protocol | 🚧 Experimental |

---

## Architecture Overview

### CRTP Base Class Pattern

All adapters inherit from `BaseAdapter<Derived>` using the **Curiously Recurring Template Pattern (CRTP)**:

```cpp
class BinanceAdapter : public BaseAdapter<BinanceAdapter> {
public:
    // Implement required hooks...
    std::string build_ws_url(const std::vector<std::string>& symbols, int channels);
    void handle_ws_message(std::string_view msg);
    int64_t fetch_server_time_ms();
    // ...
};
```

**Benefits:**
- Zero-cost abstraction (no virtual function overhead in hot path)
- Compile-time polymorphism
- Shared code in `BaseAdapter` with venue-specific overrides via CRTP

**Key Components:**

```
common/
├── base_adapter.h              Main CRTP template (500 lines)
├── base_adapter_impl.h         Implementation details (263 lines)
├── base_adapter_depth.h        Orderbook management (112 lines)
├── base_adapter_async.h        Async order execution (116 lines)
├── auth/                       Authentication (HMAC, Ed25519)
├── http/                       HTTP client utilities
├── websocket/                  WebSocket client (ws_client_async)
└── orderbook/                  Orderbook data structures
```

---

## Adding a New Exchange

### Step 1: Create Directory Structure

```bash
mkdir -p adapters/newexchange
cd adapters/newexchange
```

### Step 2: Create Adapter Header

**`newexchange_adapter.h`:**
```cpp
#pragma once
#include "base_adapter.h"
#include "auth/hmac_sha256.h"  // Or appropriate auth method

namespace adapter {

class NewExchangeAdapter : public BaseAdapter<NewExchangeAdapter> {
public:
    // === Required Hooks (MUST implement) ===

    // WebSocket URL construction
    std::string build_ws_url(const std::vector<std::string>& symbols, int channels);

    // Subscribe payload (if exchange requires subscription message)
    std::string build_subscribe_payload(const std::vector<std::string>& symbols, int channels);

    // Server time fetch (for clock sync)
    int64_t fetch_server_time_ms();

    // WebSocket message handler (HOT PATH - optimize heavily)
    void handle_ws_message(std::string_view msg);

    // Load exchange metadata (symbols, tick sizes, lot sizes)
    void load_exchange_info(const std::vector<std::string>& symbols);

    // Load trading fees
    void load_trading_fees();

    // === REST Order Methods ===
    int place_market_impl(const char* sym, const char* side, double size, venue_fill_t* out);
    int place_limit_impl(const char* sym, const char* side, double size, double price, venue_order_t* out);
    int place_ioc_impl(const char* sym, const char* side, double size, double price, venue_fill_t* out);
    int cancel_order_impl(const char* order_id);
    int get_open_orders_impl(venue_order_t* out, size_t max, size_t* n);
    int get_balances_impl(venue_balance_t* out, size_t max, size_t* n);

private:
    // REST Safety Contract: mutex for all REST methods
    mutable std::mutex rest_mutex_;

    // HMAC signer (pre-keyed for performance)
    mutable auth::TrueIpadOpadHmac hmac_signer_;

    std::string sign_request(const std::string& timestamp, const std::string& method,
                             const std::string& path, const std::string& body = "");
};

// Adapter traits (configure URL, rate limits)
template<>
struct AdapterTraits<NewExchangeAdapter> {
    static constexpr const char* name = "newexchange";
    static constexpr const char* venue_key = VENUE_NEWEXCHANGE;
    static constexpr const char* default_rest_url = "https://api.newexchange.com";
    static constexpr const char* default_ws_url = "wss://ws.newexchange.com";
    static constexpr int default_rate_limit = 20;   // requests/sec
    static constexpr int default_rate_burst = 50;   // burst capacity
};

} // namespace adapter

// C-style factory function
extern "C" venue_stream_t* newexchange_stream_create(const venue_config_t* cfg);
```

### Step 3: Implement WebSocket Message Parsing

**Common Pattern (all exchanges):**
```cpp
void NewExchangeAdapter::handle_ws_message(std::string_view msg) {
    // 1. Record activity (keep-alive)
    record_activity();

    // 2. Optional: invoke message callback (debugging)
    if (state_.cb_message) [[unlikely]] {
        std::string msg_copy(msg);
        state_.cb_message(state_.venue_id, msg_copy.c_str(), state_.cb_message_user);
    }

    // 3. Parse JSON using simdjson (fastest parser)
    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);

    dom::element doc;
    if (parser.parse(buf, msg.size()).get(doc)) [[unlikely]] return;

    // 4. Extract channel/symbol (venue-specific)
    std::string_view channel = doc["channel"].get_string().value_unsafe();
    std::string_view symbol = doc["symbol"].get_string().value_unsafe();

    // 5. Dispatch to quote/trade/depth handlers
    if (channel == "ticker") {
        parse_quote(doc, symbol);
    } else if (channel == "trade") {
        parse_trade(doc, symbol);
    } else if (channel == "depth") {
        parse_depth(doc, symbol);
    }
}
```

### Step 4: Register in Venue Registry

**`adapters/common/venue_registry.h`:**
```cpp
#define VENUE_NEWEXCHANGE "NEWEXCHANGE"

enum VenueId : int32_t {
    VENUE_BINANCE = 0,
    VENUE_OKX = 1,
    // ... existing venues ...
    VENUE_YOUR_NEW_EXCHANGE = 8,  // Next available ID
};
```

### Step 5: Add to CMakeLists.txt

```cmake
# In adapters/newexchange/CMakeLists.txt
add_library(newexchange_adapter
    newexchange_adapter.cpp
    newexchange_ws_input.cpp
    newexchange_rest_orders.cpp
)
target_link_libraries(newexchange_adapter
    adapter_common
    simdjson
    OpenSSL::SSL
)
```

### Step 6: Add Configuration

**`configs/config.json`:**
```json
{
  "venues": [
    {
      "id": 9,
      "key": "NEWEXCHANGE",
      "enabled": true,
      "api_key": "your_api_key",
      "api_secret": "your_api_secret",
      "ws_url": "wss://ws.newexchange.com",
      "rest_url": "https://api.newexchange.com"
    }
  ]
}
```

---

## Performance Guidelines

### WebSocket Message Parsing (Hot Path)

**Critical:** `handle_ws_message()` is called for EVERY market data update. Optimize heavily.

**Best Practices:**
1. Use `simdjson` for JSON parsing (3-5x faster than nlohmann::json)
2. Use `[[unlikely]]` for error paths
3. Avoid allocations in hot path
4. Use string_view instead of string where possible
5. Pre-compute symbol hashes for O(1) lookup

**Example - Fast Symbol Lookup:**
```cpp
// Pre-build symbol cache in connect()
SymbolCache sym_cache_;

// O(1) lookup in handle_ws_message()
auto* entry = sym_cache_.find_by_venue_symbol(symbol);
if (!entry) [[unlikely]] return;  // Unknown symbol

venue_quote_t quote;
init_quote(quote, entry->instrument_id, *entry);
```

### HMAC Signing (Order Execution)

**Performance:** Use `TrueIpadOpadHmac` class (60-80ns per signature):

```cpp
// In adapter constructor
hmac_signer_.init(state_.api_secret);
hmac_signer_.warmup();  // Pre-heat caches

// In sign_request()
std::string_view signature = hmac_signer_.sign_hex(to_sign);
```

---

## Authentication Methods

| Exchange | Method | Implementation |
|----------|--------|----------------|
| Binance | HMAC-SHA256 (hex) + Ed25519 | `auth/hmac_ultra.h`, `auth/ed25519_sign.h` |
| OKX | HMAC-SHA256 (base64) | `auth/hmac_ultra.h` |
| Bybit | HMAC-SHA256 (hex) | `auth/hmac_ultra.h` |
| Kraken | HMAC-SHA512 + SHA256 | `auth/hmac_sha512.h` |
| Gate.io | HMAC-SHA512 (hex) | `auth/hmac_sha512.h` |
| KuCoin | HMAC-SHA256 (base64) | `auth/hmac_ultra.h` |
| Coinbase | HMAC-SHA256 (hex) | `auth/hmac_ultra.h` |

---

## Testing

```bash
# Build adapter
ninja -C build-dev newexchange_adapter

# Run WebSocket connection test
./build-dev/newexchange_ws_test

# Run simdjson parsing test
./build-dev/newexchange_simdjson_test

# Run full adapter test
./build-dev/newexchange_adapter_test
```

---

## Debugging

**Enable message logging:**
```cpp
adapter.set_message_callback([](int venue_id, const char* msg, void* user) {
    printf("[VENUE %d] %s\n", venue_id, msg);
}, nullptr);
```

**Monitor WebSocket activity:**
```bash
# Check adapter is receiving data
grep "record_activity" logs/adapter.log
```

---

## Common Issues

### 1. Symbol Normalization

Exchanges use different symbol formats:
- Binance: `BTCUSDT`
- Coinbase: `BTC-USD`
- Kraken: `XBT/USD`

**Solution:** Use `SymbolNormalizer` to convert to canonical format (`BTC/USDT`).

### 2. Timestamp Sync

Exchange servers may have clock skew. Always fetch and sync:
```cpp
int64_t server_time = fetch_server_time_ms();
int64_t local_time = mono_ms();
time_offset_ms_ = server_time - local_time;
```

### 3. Rate Limiting

Implement exponential backoff for 429 responses:
```cpp
if (resp.status_code == 429) {
    retry_after_ms *= 2;  // Exponential backoff
    std::this_thread::sleep_for(std::chrono::milliseconds(retry_after_ms));
}
```

---

## Resources

- [BaseAdapter API Documentation](common/base_adapter.h)
- [simdjson Parsing Guide](https://github.com/simdjson/simdjson)
- [HMAC Authentication](common/auth/README.md)
- [WebSocket Client](common/websocket/ws_client_async.h)

---

## Contact

For questions about adding a new exchange, consult the existing implementations:
- **Simple adapter:** Gate.io (minimal features)
- **Full-featured adapter:** Binance (all features including WebSocket orders)
- **FIX protocol:** binance_fix/ (advanced)
