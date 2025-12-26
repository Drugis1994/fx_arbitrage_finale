# HFT System Configuration Scripts

Production-ready configuration scripts for optimizing system performance for low-latency arbitrage trading.

## Scripts Overview

### Environment Helpers

- `normalize_env.py`: Comment invalid `.env` lines (preserves multiline values)
- `validate_env.py`: Validate `.env` keys and report per-venue key presence from config

### 1. `verify_system_config.sh` ✅ **Run This First**

**Purpose**: Verify system is properly configured for HFT workloads.

**Checks**:
- CPU governor (performance vs powersave)
- Memory configuration (total RAM, swap usage)
- Huge pages allocation (Linux only)
- Memory locking limits (`ulimit -l`)
- File descriptor limits (`ulimit -n`)
- Disk type (SSD vs HDD)
- Network buffer sizes

**Usage**:
```bash
./scripts/verify_system_config.sh
```

**Output**:
```
=== CPU Configuration ===
[OK] CPU governor: performance (optimal)
[OK] CPU count: 8 cores

=== Memory Configuration ===
[OK] Total memory: 16GB
[WARN] Huge pages: NOT CONFIGURED (0 pages)

...

Summary:
  Total checks: 15
  Passed: 12
  Warnings: 3
  Failed: 0
```

---

### 2. `setup_hugepages_linux.sh` (Linux Only)

**Purpose**: Configure 2MB huge pages for zero-fragmentation memory allocation.

**What It Does**:
- Allocates 256 huge pages (512MB) for snapshot pool
- Makes configuration persistent across reboots (`/etc/sysctl.d/99-hugepages.conf`)
- Verifies allocation succeeded

**Performance Impact**:
- Regular 4KB pages: TLB miss every 4KB
- Huge 2MB pages: TLB miss every 2MB (512x fewer misses!)
- Latency reduction: 10-30% for memory-intensive workloads

**Requirements**:
- Linux kernel 2.6.32+
- Root/sudo access
- Sufficient RAM (4GB+ recommended)

**Usage**:
```bash
sudo ./scripts/setup_hugepages_linux.sh
```

**Verification**:
```bash
grep Huge /proc/meminfo
```

Expected output:
```
HugePages_Total:     256
HugePages_Free:      256
HugePages_Rsvd:        0
HugePages_Surp:        0
Hugepagesize:       2048 kB
```

---

### 3. `tune_macos.sh` (macOS Only)

**Purpose**: Optimize macOS for low-latency trading (within platform limitations).

**What It Does**:
- Increases file descriptor limits (256 → 65536)
- Increases socket buffer sizes (default → 16MB)
- Displays swap usage
- Provides guidance for entitlements (mlock support)

**Limitations**:
- ❌ macOS does NOT support huge pages
- ❌ macOS does NOT expose CPU governor
- ❌ Memory locking requires special entitlements

**Usage**:
```bash
./scripts/tune_macos.sh
```

**Post-Configuration**:
```bash
# Add to ~/.zshrc for persistent limits
echo 'ulimit -n 65536' >> ~/.zshrc
source ~/.zshrc
```

---

## Performance Targets

### Phase 1: Memory & Allocation (Current)

| Metric | Before | After Phase 1 | Improvement |
|--------|--------|---------------|-------------|
| Snapshot acquire | 200-500ns | <1ns | **200-500x** |
| Instrument lookup | 50-100ns | 1-2ns | **50-100x** |
| TLB misses | High (4KB pages) | Low (2MB pages) | **512x fewer** |

**Expected p99 latency**: 50μs → **<10μs** (5x faster)

### Future Phases

- **Phase 2** (Concurrency): <10μs → <3μs (seqlock, NUMA)
- **Phase 3** (SIMD): <3μs → <2μs (AVX2 vectorization)
- **Phase 5** (Monitoring): <2μs sustained (circuit breakers)

---

## Application Integration

### 1. Enable Huge Pages in Code

```cpp
#include "snapshot_pool.h"

snapshot_pool_config_t cfg = snapshot_pool_default_config();
cfg.use_huge_pages = 1;  // Enable 2MB pages
cfg.lock_memory = 1;     // Prevent swapping
cfg.capacity = 128;      // 128 snapshots

snapshot_pool_t *pool = snapshot_pool_create(&cfg);
```

### 2. Grant Memory Locking Permission

**Linux**:
```bash
# Grant capability (no root needed at runtime)
sudo setcap cap_ipc_lock=+ep ./run_bot

# OR run as root (not recommended)
sudo ./run_bot
```

**macOS**:
```bash
# Create entitlements file
cat > app.entitlements << EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "...">
<plist version="1.0">
<dict>
    <key>com.apple.security.cs.allow-unsigned-executable-memory</key>
    <true/>
</dict>
</plist>
EOF

# Sign binary
codesign --entitlements app.entitlements -s - ./run_bot
```

### 3. Use Instrument ID Registry

```cpp
#include "instrument_id_registry.h"

// Initialization (once)
instrument_id_registry_t *reg = instrument_id_registry_create();
instrument_id_reserve(reg, 1000);  // Pre-allocate for 1000 pairs

instrument_id_t btc = instrument_id_register(reg, "BTC/USD");
instrument_id_t eth = instrument_id_register(reg, "ETH/USD");

// Hot path (1-2ns lookup)
instrument_id_t id = instrument_id_lookup(reg, "BTC/USD");
const char *name = instrument_id_get_name(reg, id);
```

### 4. Use Pool-Aware Snapshots

```cpp
#include "depth_snapshot.h"

// Create pool once (initialization)
extern snapshot_pool_t *g_snapshot_pool;

// Hot path - acquire snapshot
depth_snapshot_t *snap = depth_snapshot_acquire_or_create(g_snapshot_pool, 50);

// ... use snapshot ...

// Hot path - release snapshot
depth_snapshot_release_or_free(g_snapshot_pool, snap);
```

---

## Troubleshooting

### Huge Pages Not Allocated

**Symptom**:
```bash
HugePages_Total:       0
```

**Causes**:
1. Memory fragmentation (reboot may help)
2. Insufficient memory
3. Huge pages disabled in kernel

**Fix**:
```bash
# Check kernel support
grep CONFIG_HUGETLBFS /boot/config-$(uname -r)

# Reboot to defragment memory
sudo reboot

# Try smaller allocation
sudo sysctl -w vm.nr_hugepages=128  # 256MB instead of 512MB
```

### mlock() Permission Denied

**Symptom**:
```
mlock failed: Operation not permitted
```

**Fix**:
```bash
# Linux: Grant CAP_IPC_LOCK capability
sudo setcap cap_ipc_lock=+ep ./your_binary

# Check current limits
ulimit -l  # Should be "unlimited" or >524288

# Increase limit (temporary)
ulimit -l unlimited

# Increase limit (persistent)
sudo nano /etc/security/limits.conf
# Add: * soft memlock unlimited
#      * hard memlock unlimited
```

### Pool Exhaustion

**Symptom**:
```cpp
depth_snapshot_t *snap = snapshot_pool_acquire(pool);
// snap == NULL (pool exhausted)
```

**Causes**:
1. Snapshots not being released
2. Pool too small for workload
3. Memory leak

**Fix**:
```cpp
// Check pool statistics
snapshot_pool_stats_t stats;
snapshot_pool_get_stats(pool, &stats);
printf("Available: %zu/%zu (highwater: %zu)\n",
       stats.available, stats.capacity, stats.highwater);

// Increase capacity if needed
cfg.capacity = 256;  // Double the pool size
```

---

## Performance Monitoring

### Track Pool Utilization

```cpp
// Add to monitoring loop
snapshot_pool_stats_t stats;
snapshot_pool_get_stats(pool, &stats);

if (stats.available < stats.capacity * 0.1) {
    fprintf(stderr, "WARN: Pool utilization high (%.1f%%)\n",
            100.0 * (1.0 - (double)stats.available / stats.capacity));
}
```

### Track Instrument Lookups

```cpp
instrument_id_stats_t stats;
instrument_id_get_stats(reg, &stats);

printf("Lookups: %zu total, %zu failed (%.2f%% miss rate)\n",
       stats.total_lookups, stats.failed_lookups,
       100.0 * stats.failed_lookups / stats.total_lookups);
```

---

## Next Steps

1. ✅ Run verification: `./scripts/verify_system_config.sh`
2. ⚙️ Configure system:
   - Linux: `sudo ./scripts/setup_hugepages_linux.sh`
   - macOS: `./scripts/tune_macos.sh`
3. 🔧 Update code to use snapshot pool
4. 📊 Benchmark before/after latency
5. 🚀 Proceed to Phase 2 (Concurrency)

---

## References

- Huge Pages: https://www.kernel.org/doc/html/latest/admin-guide/mm/hugetlbpage.html
- mlock(): https://man7.org/linux/man-pages/man2/mlock.2.html
- Performance Tuning: https://wiki.linuxfoundation.org/realtime/documentation/howto/applications/application_base
