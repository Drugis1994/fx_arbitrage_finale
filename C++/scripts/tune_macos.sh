#!/bin/bash
#
# HFT System Tuning Script - macOS
#
# Purpose: Configure macOS for optimal low-latency performance
#
# Limitations:
# - macOS does NOT support huge pages (2MB)
# - macOS does NOT expose CPU governor control
# - Memory locking requires special entitlements
#
# What this script does:
# - Increase file descriptor limits
# - Increase network buffer sizes
# - Configure memory limits
# - Display current system status
#

set -e

# ANSI colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
CYAN='\033[0;36m'
NC='\033[0m'

info() { echo -e "${CYAN}[INFO]${NC} $1"; }
success() { echo -e "${GREEN}[OK]${NC} $1"; }
warn() { echo -e "${YELLOW}[WARN]${NC} $1"; }
error() { echo -e "${RED}[ERROR]${NC} $1"; }

# Check if running on macOS
if [[ "$(uname)" != "Darwin" ]]; then
    error "This script is for macOS only. Detected OS: $(uname)"
    exit 1
fi

info "Starting macOS performance tuning..."

# ==============================================================================
# STEP 1: System Information
# ==============================================================================

info "System information:"
info "  macOS version: $(sw_vers -productVersion)"
info "  Kernel: $(uname -r)"
info "  CPU cores: $(sysctl -n hw.ncpu)"
info "  Memory: $(($(sysctl -n hw.memsize) / 1024 / 1024 / 1024))GB"

# ==============================================================================
# STEP 2: File Descriptor Limits
# ==============================================================================

info "Configuring file descriptor limits..."

CURRENT_MAXFILES=$(launchctl limit maxfiles | awk '{print $2}')
info "Current maxfiles soft limit: $CURRENT_MAXFILES"

# Increase to 65536 (macOS default is often 256)
if [[ $CURRENT_MAXFILES -lt 65536 ]]; then
    warn "maxfiles is low ($CURRENT_MAXFILES), increasing to 65536..."
    warn "This requires sudo access:"

    if sudo launchctl limit maxfiles 65536 200000; then
        success "Increased maxfiles to 65536 (soft) / 200000 (hard)"
    else
        error "Failed to increase maxfiles (requires sudo)"
    fi
else
    success "maxfiles already configured: $CURRENT_MAXFILES"
fi

# ==============================================================================
# STEP 3: Network Buffer Tuning
# ==============================================================================

info "Configuring network buffers..."

# Check current socket buffer sizes
CURRENT_SOCKBUF=$(sysctl -n kern.ipc.maxsockbuf)
info "Current socket buffer max: $(($CURRENT_SOCKBUF / 1024 / 1024))MB"

if [[ $CURRENT_SOCKBUF -lt 16777216 ]]; then
    warn "Socket buffer is low, increasing to 16MB..."
    if sudo sysctl -w kern.ipc.maxsockbuf=16777216; then
        success "Increased socket buffer to 16MB"
    else
        error "Failed to increase socket buffer (requires sudo)"
    fi
else
    success "Socket buffer already configured: $(($CURRENT_SOCKBUF / 1024 / 1024))MB"
fi

# ==============================================================================
# STEP 4: Memory Configuration
# ==============================================================================

info "Checking memory configuration..."

# macOS doesn't support huge pages, but we can check swap
SWAP_USED=$(sysctl -n vm.swapusage | awk '{print $7}' | sed 's/M//')

if [[ -n "$SWAP_USED" ]] && (( $(echo "$SWAP_USED > 100" | bc -l) )); then
    warn "Swap in use: ${SWAP_USED}MB (indicates memory pressure)"
    warn "Consider closing unnecessary applications"
else
    success "Swap usage: ${SWAP_USED}MB (low, good)"
fi

# ==============================================================================
# STEP 5: Application Entitlements (for mlock)
# ==============================================================================

echo ""
echo "========================================="
echo "  Memory Locking on macOS"
echo "========================================="
echo ""
warn "macOS requires special entitlements for mlock()"
echo ""
echo "To enable memory locking for your application:"
echo ""
echo "1. Create entitlements file (app.entitlements):"
echo ""
cat << 'EOF'
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
    <key>com.apple.security.cs.allow-unsigned-executable-memory</key>
    <true/>
</dict>
</plist>
EOF
echo ""
echo "2. Sign your binary with entitlements:"
echo ""
echo "   codesign --entitlements app.entitlements -s - ./your_binary"
echo ""

# ==============================================================================
# STEP 6: Session Configuration (ulimit)
# ==============================================================================

echo ""
echo "========================================="
echo "  Session Configuration"
echo "========================================="
echo ""

info "Current shell limits:"
info "  File descriptors: $(ulimit -n)"
info "  Max processes: $(ulimit -u)"
info "  Stack size: $(ulimit -s)KB"

echo ""
echo "To increase limits for current session:"
echo ""
echo "  ulimit -n 65536           # File descriptors"
echo "  ulimit -s 16384           # Stack size to 16MB"
echo ""
echo "Add to ~/.zshrc or ~/.bash_profile to persist:"
echo ""
echo "  echo 'ulimit -n 65536' >> ~/.zshrc"
echo ""

# ==============================================================================
# STEP 7: Recommendations
# ==============================================================================

echo ""
echo "========================================="
echo "  macOS Performance Recommendations"
echo "========================================="
echo ""

echo "✓ Disable Spotlight indexing for workspace:"
echo "  sudo mdutil -i off /path/to/workspace"
echo ""

echo "✓ Disable gatekeeper (if building frequently):"
echo "  sudo spctl --master-disable"
echo ""

echo "✓ Use performance power mode:"
echo "  sudo pmset -a hibernatemode 0"
echo "  sudo pmset -a standby 0"
echo ""

echo "✓ Monitor activity:"
echo "  sudo fs_usage -f filesys | grep your_app  # File I/O"
echo "  sudo dtruss -p <pid>                      # System calls"
echo ""

success "macOS tuning complete!"

echo ""
echo "========================================="
echo "  Testing Your Configuration"
echo "========================================="
echo ""

echo "Run verification script:"
echo "  ./scripts/verify_system_config.sh"
echo ""

exit 0
