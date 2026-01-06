# Instrument Lists

## Active (in config.optimized.json)
- `binance.txt` - venue_id: 1, start_ccy: USDT
- `okx.txt` - venue_id: 2, start_ccy: USDT
- `kraken.txt` - venue_id: 3, start_ccy: USD
- `coinbase.txt` - venue_id: 4, start_ccy: USDC

## Planned (adapters exist, lists needed)
- `bybit.txt` - venue_id: 5
- `gateio.txt` - venue_id: 6
- `kucoin.txt` - venue_id: 7

## Format
```
#!venue_id: X
#!start_ccy: USDT
#!name: exchange_name

BTC/USDT
ETH/USDT
...
```

## Generate new lists
```bash
python3 scripts/generate_instrument_lists.py
```