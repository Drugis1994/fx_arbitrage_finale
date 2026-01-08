#!/bin/bash
set -e

echo "🔥 Rebuilding with PRODUCTION optimizations for Apple Silicon..."

# Remove old build
rm -rf build-production

# Configure with PRODUCTION profile
cmake -B build-production -G Ninja \
  -DCMAKE_BUILD_TYPE=Release \
  -DBUILD_PROFILE=PRODUCTION \
  -DBUILD_RUN_BOT=ON \
  -DENABLE_LTO=ON

echo ""
echo "✅ Configured with PRODUCTION profile"
echo "   Building with ninja..."
echo ""

# Build
ninja -C build-production

echo ""
echo "✅ Production build complete!"
echo ""
echo "Optimizations enabled:"
echo "  ✓ -O3 (maximum optimization)"
echo "  ✓ -mcpu=native (Apple Silicon tuning)"
echo "  ✓ -flto=thin (Link-Time Optimization)"
echo "  ✓ -ffast-math (fast floating-point)"
echo "  ✓ -funroll-loops (loop unrolling)"
echo "  ✓ Aggressive inlining (threshold=1000)"
echo "  ✓ Dead code elimination"
echo ""
echo "Binary: build-production/run_bot"
