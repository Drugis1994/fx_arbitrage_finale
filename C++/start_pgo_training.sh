#!/bin/bash
# PGO Training Data Collection

echo "================================================================"
echo "  PGO STEP 2: Samle treningsdata med markedsdata"
echo "================================================================"
echo ""

# Sjekk om instrumentert binary finnes
if [ ! -f build-pgo-gen/run_bot ]; then
    echo "❌ ERROR: Instrumentert binary ikke funnet!"
    echo ""
    echo "Kjør først:"
    echo "  ninja -C build-pgo-gen"
    exit 1
fi

mkdir -p pgo_data

echo "Starter trading bot med PGO instrumentation..."
echo ""
echo "Dette vil:"
echo "  ✓ Samle profile data til pgo_data/ mappen"
echo "  ✓ Kjøre litt tregere (10-15% overhead fra instrumentering)"
echo "  ✓ Lagre profil automatisk når du stopper (Ctrl+C)"
echo ""
echo "VIKTIG: La den kjøre i 30-60 minutter med EKTE markedsdata!"
echo ""
echo "Starter bot om 3 sekunder..."
sleep 3

# Kjør med profile collection
LLVM_PROFILE_FILE="pgo_data/live-%p-%m.profraw" \
  ./build-pgo-gen/run_bot production/config/config.json

echo ""
echo "Bot stoppet. Sjekker profile data..."
echo ""
ls -lh pgo_data/*.profraw
echo ""
echo "Neste steg: Merge profiles"
echo "  llvm-profdata merge -output=pgo_data/merged.profdata pgo_data/*.profraw"
