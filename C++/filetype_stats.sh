#!/bin/bash
echo ""
echo "📊 FILTYPE-FORDELING"
echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
echo ""
printf "%-20s %12s %15s\n" "Type" "Antall" "Linjer"
echo "────────────────────────────────────────────────────────"

cpp_count=$(find . -name "*.cpp" | grep -v build- | wc -l | tr -d ' ')
cpp_lines=$(find . -name "*.cpp" | grep -v build- | xargs wc -l 2>/dev/null | tail -1 | awk '{print $1}')
printf "%-20s %12s %15s\n" "C++ source (.cpp)" "$cpp_count" "$cpp_lines"

h_count=$(find . -name "*.h" -o -name "*.hpp" | grep -v build- | wc -l | tr -d ' ')
h_lines=$(find . -name "*.h" -o -name "*.hpp" | grep -v build- | xargs wc -l 2>/dev/null | tail -1 | awk '{print $1}')
printf "%-20s %12s %15s\n" "Headers (.h/.hpp)" "$h_count" "$h_lines"

echo "────────────────────────────────────────────────────────"
total_files=$((cpp_count + h_count))
total_lines=$(find . -name "*.cpp" -o -name "*.h" -o -name "*.hpp" | grep -v build- | xargs wc -l 2>/dev/null | tail -1 | awk '{print $1}')
printf "%-20s %12s %15s\n" "TOTALT" "$total_files" "$total_lines"
