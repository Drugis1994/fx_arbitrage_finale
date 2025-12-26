# WebSocket Implementation Refactoring

**Status**: Recommendation for future work

## Current State

Two parallel WebSocket implementation patterns exist in `webosockets/`:

### Pattern 1: Legacy (Currently Used)
Files: `*_in_ws.cpp`, `*_out_ws.cpp`
- Namespace: `adapter`
- Tightly coupled with `*_adapter.h`
- Used by: OKX, Coinbase, Kraken, Bybit, Gate.io, KuCoin

### Pattern 2: New Modular (Partially Used)
Files: `*_ws_input.cpp`, `*_ws_output.cpp`
- Namespace: `ws`
- Uses common base class `ws_base.h`
- More standalone and testable
- Used by: Binance

## File Comparison

| Exchange | Legacy (`_in_ws`) | New (`_ws_input`) | In CMake |
|----------|-------------------|-------------------|----------|
| Binance  | N/A               | 436 lines         | New      |
| Kraken   | 308 lines         | 408 lines         | Legacy   |
| Bybit    | 188 lines         | 328 lines         | Legacy   |
| OKX      | 272 lines         | 342 lines         | Legacy   |
| Coinbase | 245 lines         | 343 lines         | Legacy   |
| Gate.io  | 161 lines         | 275 lines         | Legacy   |
| KuCoin   | 202 lines         | 286 lines         | Legacy   |

## Recommendation

Migrate all exchanges to the new `*_ws_input.cpp` / `*_ws_output.cpp` pattern:

1. Update CMakeLists.txt to reference new files
2. Test each exchange individually
3. Remove legacy `*_in_ws.cpp` / `*_out_ws.cpp` files after verification

## Benefits of New Pattern

- Consistent with Binance implementation
- Uses shared `ws_base.h` for common functionality
- More lines = more complete error handling and edge cases
- Easier to maintain and test independently

## Risk

- Requires thorough testing of all exchanges
- May have subtle behavioral differences
- Production code currently depends on legacy pattern
