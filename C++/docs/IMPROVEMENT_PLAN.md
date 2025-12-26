# Forbedingsplan - Crypto Arbitrage System

## Oversikt

Denne planen dekker alle identifiserte problemer og anbefalte fikser, sortert etter prioritet.

---

## FASE 1: KRITISKE FIKSER (Må gjøres først)

### 1.1 Fullfør Order Event Bus Migrering ✓ (Delvis ferdig)

**Status:** ~90% ferdig

**Problem:** Det gamle `adapter::order_event_bus` systemet forårsaker `wrong_thread` feil fordi flere venue IO-tråder publiserer til én global SPSC ring.

**Utført:**
- [x] binance_adapter.cpp → order_bus::binance::*
- [x] kraken_adapter.cpp → order_bus::kraken::*
- [x] bybit_adapter.cpp → order_bus::bybit::*
- [x] coinbase_out_ws.cpp → order_bus::coinbase::*
- [x] Run.cpp: Fjernet gammel drain, bruker kun order_bus::drain_all()

**Gjenstår:**
- [ ] Verifiser binance_ws_output.cpp bruker riktige publish-funksjoner
- [ ] Fjern gammel order_event_bus.cpp/.h hvis ikke lenger brukt
- [ ] Test at alle venues sender events korrekt

**Filer å sjekke:**
```
webosockets/binance/binance_ws_output.cpp
webosockets/common/order_event_bus.cpp  (kan fjernes?)
webosockets/common/order_event_bus.h    (kan fjernes?)
```

---

### 1.2 Fiks Build-feil i Run.cpp

**Status:** Blokkerer kompilering

**Problem:** Run.cpp kompilerer ikke pga manglende system headers på macOS.

**Utført:**
- [x] Lagt til `_DARWIN_C_SOURCE` for macOS socket API
- [x] Lagt til system headers (sys/socket.h, netinet/in.h, netdb.h)
- [x] Definert manglende heartbeat-variabler
- [x] Fjernet død kode for shared io_context

**Gjenstår:**
- [ ] Verifiser full kompilering

**Kommando:**
```bash
cmake --build build --target run_bot 2>&1 | head -50
```

---

## FASE 2: HFT OPTIMALISERINGER (Høy prioritet)

### 2.1 Bytt til TSC Timestamps

**Gevinst:** ~30ms/sek spart (ved 10K ticks/sek)

**Problem:** `ticks_now_ns()` bruker syscall (~25ns) på hver tick.

**Løsning:** Bruk TSC (Time Stamp Counter) direkte.

**Implementasjon i `core/timer.h`:**
```cpp
#pragma once
#include <cstdint>

// TSC calibration (call once at startup)
void timer_calibrate_tsc();

// Fast timestamp (~5ns vs ~25ns for clock_gettime)
[[gnu::always_inline]]
inline uint64_t timer_rdtsc_ns() {
#if defined(__x86_64__) || defined(_M_X64)
    uint32_t lo, hi;
    __asm__ __volatile__("rdtsc" : "=a"(lo), "=d"(hi));
    extern double g_tsc_ns_multiplier;  // Set by calibrate
    return (uint64_t)((((uint64_t)hi << 32) | lo) * g_tsc_ns_multiplier);
#elif defined(__aarch64__)
    uint64_t val;
    __asm__ __volatile__("mrs %0, cntvct_el0" : "=r"(val));
    extern double g_cntfrq_ns_multiplier;
    return (uint64_t)(val * g_cntfrq_ns_multiplier);
#else
    return timer_mono_ns();  // Fallback
#endif
}
```

**Filer å endre:**
- `core/timer.h` - Legg til rdtsc_ns()
- `core/timer.cpp` - Legg til kalibrering
- `core/engine.cpp` - Bytt ticks_now_ns() → timer_rdtsc_ns()
- `core/runtime.cpp` - Bytt ticks_now_ns() → timer_rdtsc_ns()

---

### 2.2 Fjern runtime_poll() Reallokering

**Gevinst:** Eliminerer potensielle 100μs+ malloc spikes

**Problem:** `cached_engines.clear() + reserve()` kan trigge reallokering.

**Filer å sjekke:**
```
core/runtime.cpp - Søk etter "clear()" og "reserve()" i hot path
```

**Løsning:**
```cpp
// I runtime_ctx struct (init once):
static constexpr size_t MAX_CACHED_ENGINES = 16;
engine_t* cached_engines_[MAX_CACHED_ENGINES];
size_t n_cached_engines_ = 0;

// I runtime_poll (ingen allokering):
n_cached_engines_ = 0;
for (auto& e : engines) {
    if (n_cached_engines_ < MAX_CACHED_ENGINES) {
        cached_engines_[n_cached_engines_++] = e;
    }
}
```

---

### 2.3 Konsolider Matrix-allokeringer

**Gevinst:** 3-4 L1 cache misses → 1 miss per tick

**Problem:** `ask_recip`, `bid_direct`, `venue_ids`, `cells` er separate allokeringer.

**Filer:**
```
core/engine.cpp - engine_create()
```

**Løsning:**
```cpp
// Beregn total størrelse
size_t n = ctx->n_ccy;
size_t matrix_sz = n * n * sizeof(double);
size_t venue_sz = n * n * sizeof(int);
size_t cell_sz = n * n * sizeof(price_cell_t);
size_t total = 2 * matrix_sz + venue_sz + cell_sz;

// Én allokering med huge pages
void* block = mmap(NULL, total, PROT_READ|PROT_WRITE,
                   MAP_PRIVATE|MAP_ANONYMOUS, -1, 0);
#ifdef __linux__
madvise(block, total, MADV_HUGEPAGE);
#endif

// Plasser arrays i blokken
e->ask_recip = (double*)block;
e->bid_direct = (double*)((char*)block + matrix_sz);
e->venue_ids = (int*)((char*)block + 2 * matrix_sz);
e->cells = (price_cell_t*)((char*)block + 2 * matrix_sz + venue_sz);
```

---

### 2.4 Implementer Exponential Backoff

**Gevinst:** Bedre CPU-utnyttelse, samme latency ved høy aktivitet

**Problem:** Spin-wait bruker 100% CPU selv når idle.

**Fil:**
```
core/engine.cpp - engine_thread_main()
```

**Løsning:**
```cpp
uint32_t spin_count = 0;
const uint32_t SPIN_FAST = 100;    // Rask spin
const uint32_t SPIN_SLOW = 1000;   // Treg spin før yield

while (e->running.load(std::memory_order_acquire)) {
    tick_t t;
    if (!e->tick_rb.pop(t)) {
        if (spin_count < SPIN_FAST) {
            _mm_pause();
            spin_count++;
        } else if (spin_count < SPIN_SLOW) {
            for (int i = 0; i < 10; i++) _mm_pause();
            spin_count++;
        } else {
            std::this_thread::yield();
            spin_count = 0;
        }
        continue;
    }
    spin_count = 0;  // Reset på aktivitet
    // Process tick...
}
```

---

## FASE 3: MEDIUM PRIORITET

### 3.1 Huge Pages for Ring Buffers

**Gevinst:** Færre TLB misses

**Fil:**
```
core/ringbuffer.h
```

**Løsning:** Bruk custom allocator med mmap + MADV_HUGEPAGE.

---

### 3.2 Kombiner Valideringer i Hot Path

**Problem:** 4 separate if-statements i runtime_push_tick_by_indices()

**Fil:**
```
core/runtime.cpp - runtime_push_tick_by_indices()
```

**Nåværende:**
```cpp
if (i0 == j0) [[unlikely]] { return 0; }
if (!isfinite(bid) || !isfinite(ask)) [[unlikely]] { return 0; }
if (!(bid > 0.0) || !(ask > 0.0)) [[unlikely]] { return 0; }
if (bid > ask) [[unlikely]] { return 0; }
```

**Forbedret:**
```cpp
if ((i0 == j0) | !isfinite(bid) | !isfinite(ask) |
    !(bid > 0.0) | !(ask > 0.0) | (bid > ask)) [[unlikely]] {
    return 0;
}
```

---

### 3.3 SOA (Structure of Arrays) for Hot Data

**Gevinst:** Bedre cache-utnyttelse

**Problem:** Separate arrays for ask, bid, venue_id.

**Løsning:** Interleave for bedre prefetch.

```cpp
// Nåværende (AOS-ish):
ask_recip[i], bid_direct[i], venue_ids[i]  // 3 cache lines

// Forbedret (tett pakket):
struct hot_cell_t {
    double ask;
    double bid;
    int16_t venue_id;
    int16_t pad;
};  // 20 bytes, 3 per cache line
```

---

## FASE 4: LAV PRIORITET (Nice-to-have)

### 4.1 NUMA Awareness

Kun relevant for multi-socket servere.

```cpp
#include <numaif.h>
numa_set_preferred(numa_node_of_cpu(pinned_core));
```

### 4.2 Per-Venue Engine Threads

Arkitekturendring - eliminer all contention mellom venues.

### 4.3 AVX-512 Support

Dobler SIMD throughput (8 vs 4 doubles), men ikke støttet på Apple Silicon.

---

## IMPLEMENTASJONSREKKEFØLGE

```
┌─────────────────────────────────────────────────────────────────────┐
│  UKE 1: KRITISKE FIKSER                                             │
│  ─────────────────────────                                          │
│  Dag 1-2: Fullfør order bus migrering + fiks build                 │
│  Dag 3-4: Test og verifiser alle venues                            │
│  Dag 5:   Code review og stabilisering                             │
└─────────────────────────────────────────────────────────────────────┘
                               │
                               ▼
┌─────────────────────────────────────────────────────────────────────┐
│  UKE 2: TSC + REALLOKERING                                          │
│  ──────────────────────────                                          │
│  Dag 1-2: Implementer TSC timestamps                               │
│  Dag 3-4: Fjern runtime_poll reallokering                          │
│  Dag 5:   Benchmark før/etter                                      │
└─────────────────────────────────────────────────────────────────────┘
                               │
                               ▼
┌─────────────────────────────────────────────────────────────────────┐
│  UKE 3: MATRIX KONSOLIDERING                                        │
│  ────────────────────────────                                        │
│  Dag 1-3: Konsolider matrix-allokeringer                           │
│  Dag 4-5: Implementer exponential backoff                          │
└─────────────────────────────────────────────────────────────────────┘
                               │
                               ▼
┌─────────────────────────────────────────────────────────────────────┐
│  FREMTID: VALGFRIE FORBEDRINGER                                     │
│  ──────────────────────────────                                      │
│  - Huge pages                                                       │
│  - SOA layout                                                       │
│  - NUMA awareness                                                   │
│  - Per-venue engines                                                │
└─────────────────────────────────────────────────────────────────────┘
```

---

## FORVENTET GEVINST

| Tiltak | Latency Forbedring | P99 Forbedring |
|--------|-------------------|----------------|
| Order bus migrering | 0 | Eliminerer wrong_thread drops |
| TSC timestamps | ~30ms/sek | - |
| Fjern reallokering | ~1ms/sek | Eliminerer 100μs+ spikes |
| Matrix konsolidering | ~1.5ms/sek | - |
| Exponential backoff | 0 | 90% CPU reduksjon ved idle |
| **TOTAL** | **~35ms/sek** | **Stabil P99 <100μs** |

---

## KOMMANDOER FOR TESTING

```bash
# Bygg
cmake --build build --target run_bot

# Kjør med debug output
./build/run_bot --config configs/mainnet.json 2>&1 | tee run.log

# Se etter feil
grep -E "(error|wrong_thread|dropped)" run.log

# Benchmark latency
./build/tests/micro_benchmark_test
```

---

## FILER SOM MÅ ENDRES

### Fase 1 (Kritisk):
- `apps/Run.cpp` - Build fixes ✓
- `webosockets/binance/binance_ws_output.cpp` - Verifiser

### Fase 2 (HFT):
- `core/timer.h` - TSC support
- `core/timer.cpp` - TSC calibration
- `core/engine.cpp` - Timestamps + backoff
- `core/runtime.cpp` - Timestamps + fjern reallokering

### Fase 3 (Medium):
- `core/engine.cpp` - Matrix konsolidering
- `core/runtime.cpp` - Kombiner valideringer
