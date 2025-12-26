#!/bin/bash
#
# HFT System Configuration Verification Script
#
# Purpose: Verify system is properly configured for low-latency trading
#
# Checks:
# - CPU governor (performance mode vs powersave)
# - Huge pages allocation
# - Memory locking limits
# - Network tuning (if applicable)
# - CPU isolation (if configured)
# - Swap configuration
# - File descriptor limits
#

set -e

# ANSI colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
CYAN='\033[0;36m'
BOLD='\033[1m'
NC='\033[0m'

info() { echo -e "${CYAN}[INFO]${NC} $1"; }
success() { echo -e "${GREEN}[OK]${NC} $1"; }
warn() { echo -e "${YELLOW}[WARN]${NC} $1"; }
error() { echo -e "${RED}[FAIL]${NC} $1"; }
section() { echo -e "\n${BOLD}${CYAN}=== $1 ===${NC}\n"; }

OS=$(uname)
PASS_COUNT=0
WARN_COUNT=0
FAIL_COUNT=0

check_pass() { PASS_COUNT=$((PASS_COUNT + 1)); success "$1"; }
check_warn() { WARN_COUNT=$((WARN_COUNT + 1)); warn "$1"; }
check_fail() { FAIL_COUNT=$((FAIL_COUNT + 1)); error "$1"; }

section "System Information"

info "OS: $OS ($(uname -r))"
info "Architecture: $(uname -m)"
info "Hostname: $(hostname)"
info "Date: $(date)"

# ==============================================================================
# CPU CONFIGURATION
# ==============================================================================

section "CPU Configuration"

if [[ "$OS" == "Linux" ]]; then
    # Check CPU governor
    if [[ -f /sys/devices/system/cpu/cpu0/cpufreq/scaling_governor ]]; then
        GOVERNOR=$(cat /sys/devices/system/cpu/cpu0/cpufreq/scaling_governor)
        if [[ "$GOVERNOR" == "performance" ]]; then
            check_pass "CPU governor: $GOVERNOR (optimal)"
        else
            check_warn "CPU governor: $GOVERNOR (recommend 'performance')"
            info "Fix with: sudo cpupower frequency-set -g performance"
        fi
    else
        check_warn "CPU governor: Not accessible (may require root)"
    fi

    # Check CPU count
    CPU_COUNT=$(nproc)
    info "CPU cores: $CPU_COUNT"
    if [[ $CPU_COUNT -lt 4 ]]; then
        check_warn "Low CPU count ($CPU_COUNT cores) - recommend 4+"
    else
        check_pass "CPU count: $CPU_COUNT cores"
    fi

elif [[ "$OS" == "Darwin" ]]; then
    CPU_COUNT=$(sysctl -n hw.ncpu)
    info "CPU cores: $CPU_COUNT"
    check_pass "CPU count: $CPU_COUNT cores (macOS)"
fi

# ==============================================================================
# MEMORY CONFIGURATION
# ==============================================================================

section "Memory Configuration"

if [[ "$OS" == "Linux" ]]; then
    # Check total memory
    MEMTOTAL_KB=$(grep MemTotal /proc/meminfo | awk '{print $2}')
    MEMTOTAL_GB=$((MEMTOTAL_KB / 1024 / 1024))
    info "Total memory: ${MEMTOTAL_GB}GB"

    if [[ $MEMTOTAL_GB -lt 8 ]]; then
        check_warn "Low memory (${MEMTOTAL_GB}GB) - recommend 8GB+"
    else
        check_pass "Total memory: ${MEMTOTAL_GB}GB"
    fi

    # Check huge pages
    HUGEPAGES_TOTAL=$(grep HugePages_Total /proc/meminfo | awk '{print $2}')
    HUGEPAGES_FREE=$(grep HugePages_Free /proc/meminfo | awk '{print $2}')

    if [[ $HUGEPAGES_TOTAL -eq 0 ]]; then
        check_warn "Huge pages: NOT CONFIGURED (0 pages)"
        info "Configure with: sudo ./scripts/setup_hugepages_linux.sh"
    else
        HUGEPAGES_USED=$((HUGEPAGES_TOTAL - HUGEPAGES_FREE))
        check_pass "Huge pages: $HUGEPAGES_TOTAL total, $HUGEPAGES_FREE free, $HUGEPAGES_USED used"
    fi

    # Check swap
    SWAPTOTAL_KB=$(grep SwapTotal /proc/meminfo | awk '{print $2}')
    SWAPFREE_KB=$(grep SwapFree /proc/meminfo | awk '{print $2}')
    SWAPUSED_KB=$((SWAPTOTAL_KB - SWAPFREE_KB))

    if [[ $SWAPUSED_KB -gt 102400 ]]; then
        check_warn "Swap in use: $((SWAPUSED_KB / 1024))MB (indicates memory pressure)"
    elif [[ $SWAPTOTAL_KB -eq 0 ]]; then
        check_pass "Swap: DISABLED (optimal for HFT)"
    else
        check_pass "Swap: Available but not used ($((SWAPTOTAL_KB / 1024))MB)"
    fi

elif [[ "$OS" == "Darwin" ]]; then
    MEMTOTAL_GB=$(($(sysctl -n hw.memsize) / 1024 / 1024 / 1024))
    info "Total memory: ${MEMTOTAL_GB}GB"
    if [[ $MEMTOTAL_GB -lt 8 ]]; then
        check_warn "Low memory (${MEMTOTAL_GB}GB) - recommend 8GB+"
    else
        check_pass "Total memory: ${MEMTOTAL_GB}GB"
    fi

    check_warn "Huge pages: NOT SUPPORTED on macOS"
fi

# ==============================================================================
# MEMORY LOCKING LIMITS
# ==============================================================================

section "Memory Locking Limits"

MEMLOCK_SOFT=$(ulimit -Sl)
MEMLOCK_HARD=$(ulimit -Hl)

if [[ "$MEMLOCK_SOFT" == "unlimited" ]]; then
    check_pass "memlock soft limit: unlimited"
elif [[ $MEMLOCK_SOFT -lt 524288 ]]; then
    check_warn "memlock soft limit: ${MEMLOCK_SOFT}KB (recommend unlimited)"
    info "Fix with: ulimit -l unlimited (or edit /etc/security/limits.conf)"
else
    check_pass "memlock soft limit: ${MEMLOCK_SOFT}KB"
fi

if [[ "$MEMLOCK_HARD" == "unlimited" ]]; then
    check_pass "memlock hard limit: unlimited"
elif [[ $MEMLOCK_HARD -lt 524288 ]]; then
    check_warn "memlock hard limit: ${MEMLOCK_HARD}KB (recommend unlimited)"
else
    check_pass "memlock hard limit: ${MEMLOCK_HARD}KB"
fi

# ==============================================================================
# FILE DESCRIPTOR LIMITS
# ==============================================================================

section "File Descriptor Limits"

NOFILE_SOFT=$(ulimit -Sn)
NOFILE_HARD=$(ulimit -Hn)

if [[ $NOFILE_SOFT -lt 4096 ]]; then
    check_warn "File descriptor soft limit: $NOFILE_SOFT (recommend 4096+)"
    info "Fix with: ulimit -n 65536"
else
    check_pass "File descriptor soft limit: $NOFILE_SOFT"
fi

if [[ $NOFILE_HARD -lt 4096 ]]; then
    check_warn "File descriptor hard limit: $NOFILE_HARD (recommend 4096+)"
else
    check_pass "File descriptor hard limit: $NOFILE_HARD"
fi

# ==============================================================================
# DISK CONFIGURATION
# ==============================================================================

section "Disk Configuration"

if command -v df &> /dev/null; then
    ROOT_AVAIL=$(df -h / | tail -1 | awk '{print $4}')
    info "Root partition available: $ROOT_AVAIL"

    # Check if running on SSD (Linux only)
    if [[ "$OS" == "Linux" ]] && command -v lsblk &> /dev/null; then
        ROOT_DEV=$(df / | tail -1 | awk '{print $1}' | sed 's/[0-9]*$//')
        ROOT_DEV=$(basename $ROOT_DEV)
        if [[ -f /sys/block/$ROOT_DEV/queue/rotational ]]; then
            ROTATIONAL=$(cat /sys/block/$ROOT_DEV/queue/rotational)
            if [[ $ROTATIONAL -eq 0 ]]; then
                check_pass "Root device: SSD ($ROOT_DEV)"
            else
                check_warn "Root device: HDD ($ROOT_DEV) - recommend SSD"
            fi
        fi
    fi
fi

# ==============================================================================
# NETWORK CONFIGURATION
# ==============================================================================

section "Network Configuration"

if [[ "$OS" == "Linux" ]]; then
    # Check if any network interfaces are up
    if command -v ip &> /dev/null; then
        ACTIVE_IFACES=$(ip link show | grep "state UP" | awk -F: '{print $2}' | xargs)
        if [[ -n "$ACTIVE_IFACES" ]]; then
            info "Active interfaces: $ACTIVE_IFACES"
            check_pass "Network interfaces: UP"
        else
            check_warn "No active network interfaces found"
        fi
    fi

    # Check TCP buffer sizes (important for WebSocket connections)
    if [[ -f /proc/sys/net/core/rmem_max ]]; then
        RMEM_MAX=$(cat /proc/sys/net/core/rmem_max)
        if [[ $RMEM_MAX -lt 16777216 ]]; then
            check_warn "TCP receive buffer: $(($RMEM_MAX / 1024))KB (recommend 16MB+)"
            info "Fix with: sudo sysctl -w net.core.rmem_max=16777216"
        else
            check_pass "TCP receive buffer: $(($RMEM_MAX / 1024 / 1024))MB"
        fi
    fi
fi

# ==============================================================================
# SUMMARY
# ==============================================================================

section "Summary"

TOTAL_CHECKS=$((PASS_COUNT + WARN_COUNT + FAIL_COUNT))

echo "Total checks: $TOTAL_CHECKS"
echo -e "${GREEN}Passed: $PASS_COUNT${NC}"
echo -e "${YELLOW}Warnings: $WARN_COUNT${NC}"
echo -e "${RED}Failed: $FAIL_COUNT${NC}"
echo ""

if [[ $FAIL_COUNT -eq 0 ]] && [[ $WARN_COUNT -eq 0 ]]; then
    success "System is optimally configured for HFT!"
    exit 0
elif [[ $FAIL_COUNT -eq 0 ]]; then
    warn "System is functional but has $WARN_COUNT configuration warnings"
    exit 0
else
    error "System has $FAIL_COUNT critical configuration issues"
    exit 1
fi
