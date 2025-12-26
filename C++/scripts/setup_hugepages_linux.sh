#!/bin/bash
#
# HFT System Configuration Script - Huge Pages Setup (Linux Only)
#
# Purpose: Configure 2MB huge pages for zero-fragmentation memory allocation
#
# Performance Impact:
# - Regular pages: 4KB, TLB misses every 4KB
# - Huge pages: 2MB, TLB misses every 2MB (512x fewer TLB misses)
# - Latency reduction: 10-30% for memory-intensive workloads
#
# Requirements:
# - Linux kernel 2.6.32+ (hugepages support)
# - Root/sudo access
# - Sufficient RAM (recommend 4GB+ available)
#

set -e  # Exit on error

# ANSI colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
CYAN='\033[0;36m'
NC='\033[0m'  # No color

info() { echo -e "${CYAN}[INFO]${NC} $1"; }
success() { echo -e "${GREEN}[OK]${NC} $1"; }
warn() { echo -e "${YELLOW}[WARN]${NC} $1"; }
error() { echo -e "${RED}[ERROR]${NC} $1"; }

# Check if running on Linux
if [[ "$(uname)" != "Linux" ]]; then
    error "This script is for Linux only. Detected OS: $(uname)"
    exit 1
fi

# Check if running as root
if [[ $EUID -ne 0 ]]; then
    error "This script must be run as root (use sudo)"
    echo "Usage: sudo $0"
    exit 1
fi

info "Starting huge pages configuration..."

# ==============================================================================
# STEP 1: Check Current Configuration
# ==============================================================================

info "Checking current huge pages configuration..."

CURRENT_NR=$(cat /proc/sys/vm/nr_hugepages)
HUGEPAGESIZE=$(grep Hugepagesize /proc/meminfo | awk '{print $2}')
MEMTOTAL=$(grep MemTotal /proc/meminfo | awk '{print $2}')

info "Current huge pages: $CURRENT_NR"
info "Huge page size: ${HUGEPAGESIZE}KB"
info "Total memory: $((MEMTOTAL / 1024))MB"

# ==============================================================================
# STEP 2: Calculate Recommended Huge Pages
# ==============================================================================

# Recommendation: 256 pages (256 * 2MB = 512MB)
# Breakdown:
# - Snapshot pool: ~200MB (128 snapshots * 50 levels * 32 bytes)
# - Matrix storage: ~100MB (1000 currencies * 1000 * 8 bytes)
# - Overhead: ~200MB (safety margin)

RECOMMENDED_PAGES=256
REQUIRED_MB=$((RECOMMENDED_PAGES * 2))  # 2MB per page

info "Recommended huge pages: $RECOMMENDED_PAGES (${REQUIRED_MB}MB)"

# Check if we have enough memory
AVAILABLE_MB=$((MEMTOTAL / 1024))
if [[ $AVAILABLE_MB -lt $((REQUIRED_MB + 1024)) ]]; then
    warn "Low memory: ${AVAILABLE_MB}MB total, need ${REQUIRED_MB}MB + 1GB OS overhead"
    warn "Reducing allocation to 128 pages (256MB)"
    RECOMMENDED_PAGES=128
fi

# ==============================================================================
# STEP 3: Configure Huge Pages
# ==============================================================================

info "Configuring $RECOMMENDED_PAGES huge pages..."

# Set via sysctl (runtime, doesn't persist across reboots)
sysctl -w vm.nr_hugepages=$RECOMMENDED_PAGES

# Verify allocation succeeded
ACTUAL_NR=$(cat /proc/sys/vm/nr_hugepages)
if [[ $ACTUAL_NR -lt $RECOMMENDED_PAGES ]]; then
    warn "Only allocated $ACTUAL_NR pages (requested $RECOMMENDED_PAGES)"
    warn "Possible causes:"
    warn "  1. Memory fragmentation (reboot may help)"
    warn "  2. Insufficient memory"
    warn "  3. Already in use by other processes"
else
    success "Allocated $ACTUAL_NR huge pages (${ACTUAL_NR} * 2MB = $((ACTUAL_NR * 2))MB)"
fi

# ==============================================================================
# STEP 4: Make Configuration Persistent (Across Reboots)
# ==============================================================================

info "Making configuration persistent..."

SYSCTL_CONF="/etc/sysctl.d/99-hugepages.conf"

if grep -q "vm.nr_hugepages" "$SYSCTL_CONF" 2>/dev/null; then
    warn "Configuration already exists in $SYSCTL_CONF"
    warn "Current line:"
    grep "vm.nr_hugepages" "$SYSCTL_CONF"
    read -p "Overwrite? (y/N): " -n 1 -r
    echo
    if [[ ! $REPLY =~ ^[Yy]$ ]]; then
        info "Skipping persistent configuration"
    else
        sed -i.bak "s/vm.nr_hugepages.*/vm.nr_hugepages = $RECOMMENDED_PAGES/" "$SYSCTL_CONF"
        success "Updated $SYSCTL_CONF"
    fi
else
    echo "vm.nr_hugepages = $RECOMMENDED_PAGES" > "$SYSCTL_CONF"
    success "Created $SYSCTL_CONF"
fi

# ==============================================================================
# STEP 5: Verify Configuration
# ==============================================================================

info "Verifying configuration..."

echo ""
echo "========================================="
echo "  Huge Pages Status"
echo "========================================="

grep -E "HugePages|Hugepagesize" /proc/meminfo

echo ""
echo "========================================="
echo "  Summary"
echo "========================================="

HUGEPAGES_TOTAL=$(grep HugePages_Total /proc/meminfo | awk '{print $2}')
HUGEPAGES_FREE=$(grep HugePages_Free /proc/meminfo | awk '{print $2}')
HUGEPAGES_USED=$((HUGEPAGES_TOTAL - HUGEPAGES_FREE))

echo "Total huge pages: $HUGEPAGES_TOTAL ($(($HUGEPAGES_TOTAL * 2))MB)"
echo "Free huge pages:  $HUGEPAGES_FREE ($(($HUGEPAGES_FREE * 2))MB)"
echo "Used huge pages:  $HUGEPAGES_USED ($(($HUGEPAGES_USED * 2))MB)"

echo ""
success "Huge pages configuration complete!"

echo ""
echo "========================================="
echo "  Application Changes Required"
echo "========================================="
echo ""
echo "In your C++ code, verify snapshot pool is configured to use huge pages:"
echo ""
echo "  snapshot_pool_config_t cfg = snapshot_pool_default_config();"
echo "  cfg.use_huge_pages = 1;  // Enable huge pages"
echo "  cfg.lock_memory = 1;     // Enable mlock"
echo ""
echo "Note: Application must have CAP_IPC_LOCK capability or run as root."
echo "Grant capability with: sudo setcap cap_ipc_lock=+ep ./your_binary"
echo ""

exit 0
