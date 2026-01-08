#!/bin/bash
# Crypto Arbitrage Bot - PGO Optimized
# Usage: ./run_bot.sh [config_file]

set -e

CONFIG=${1:-production/config/config.json}

# Find the best available build
if [ -f "build-pgo-use/run_bot" ]; then
    BOT="build-pgo-use/run_bot"
elif [ -f "build-production/run_bot" ]; then
    BOT="build-production/run_bot"
elif [ -f "build-prod/run_bot" ]; then
    BOT="build-prod/run_bot"
elif [ -f "build-dev/run_bot" ]; then
    BOT="build-dev/run_bot"
else
    echo "No build found. Run: cmake --preset pgo-use && cmake --build build-pgo-use"
    exit 1
fi

# Load API credentials (mainnet)
if [ -f ".env" ]; then
    source .env
    echo "✓ Loaded .env (mainnet credentials)"
    python3 scripts/normalize_env.py --env .env
    python3 scripts/validate_env.py --env .env --config "$CONFIG"
else
    echo "⚠️  No .env file found - running without API keys"
fi

echo "🚀 Starting bot"
echo "   Config: $CONFIG"
echo "   Build: $BOT"
echo ""

CONFIG_PATH="$CONFIG" "$BOT"
