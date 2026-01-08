#!/bin/bash
# Quick start for STEP 1
echo "Building instrumented binary for PGO..."
rm -rf build-pgo-gen
cmake -B build-pgo-gen -G Ninja \
  -DCMAKE_BUILD_TYPE=Release \
  -DBUILD_PROFILE=PRODUCTION \
  -DBUILD_RUN_BOT=ON \
  -DENABLE_PGO_GENERATE=ON

ninja -C build-pgo-gen
echo ""
echo "✅ Instrumented binary ready: build-pgo-gen/run_bot"
