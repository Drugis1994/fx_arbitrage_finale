/**
 * state_store.cpp - Write-Ahead Log (WAL) Persistence Implementation
 *
 * Uses SPSC ring buffer for lock-free hot path, background thread for disk I/O.
 */

#include "state_store.h"
#include "utils/ringbuffer.h"
#include "utils/cache_line_atomic.h"

#include <atomic>
#include <thread>
#include <mutex>
#include <condition_variable>
#include <cstdio>
#include <cstring>
#include <cstdlib>
#include <cerrno>
#include <sys/stat.h>
#include <dirent.h>
#include <unistd.h>
#include <fcntl.h>

// =============================================================================
// INTERNAL CONSTANTS
// =============================================================================

static constexpr size_t DEFAULT_RING_CAPACITY = 4096;
static constexpr size_t WAL_FILE_HEADER_SIZE = 64;
static constexpr uint32_t WAL_FILE_MAGIC = 0x57414C31;  // "WAL1"
static constexpr uint32_t CHECKPOINT_MAGIC = 0x43484B31; // "CHK1"

// =============================================================================
// WAL FILE HEADER
// =============================================================================

struct wal_file_header {
    uint32_t magic;
    uint32_t version;
    uint64_t created_ns;
    uint64_t first_sequence;
    uint64_t entry_count;
    char reserved[32];
};

static_assert(sizeof(wal_file_header) == WAL_FILE_HEADER_SIZE, "Header size mismatch");

// =============================================================================
// CHECKPOINT FILE HEADER
// =============================================================================

struct checkpoint_header {
    uint32_t magic;
    uint32_t version;
    uint64_t created_ns;
    uint64_t wal_sequence;       // WAL sequence at checkpoint time
    uint32_t n_orders;
    uint32_t n_triangles;
    double realized_pnl;
    char reserved[24];
};

// =============================================================================
// STATE STORE IMPLEMENTATION
// =============================================================================

struct state_store {
    // Configuration
    state_store_config_t cfg;
    char wal_dir[256];
    char checkpoint_dir[256];

    // SPSC ring for hot path
    spsc_ring<wal_entry_t, DEFAULT_RING_CAPACITY> ring;  // Fixed capacity for now

    // Sequence counter (atomic for thread safety)
    std::atomic<uint64_t> next_sequence{1};

    // Background writer thread
    std::thread writer_thread;
    std::atomic<bool> running{false};
    std::atomic<bool> flush_requested{false};
    std::atomic<bool> checkpoint_requested{false};
    std::mutex flush_mutex;
    std::condition_variable flush_cv;

    // Current WAL file
    int wal_fd{-1};
    uint64_t wal_entry_count{0};
    uint64_t wal_first_sequence{0};
    char current_wal_path[512];

    // Statistics (cache-line aligned to prevent false sharing)
    CacheLineAtomic<uint64_t> stats_logged{0};
    CacheLineAtomic<uint64_t> stats_written{0};
    CacheLineAtomic<uint64_t> stats_dropped{0};
    CacheLineAtomic<uint64_t> stats_checkpoints{0};
    std::atomic<uint64_t> last_checkpoint_ns{0};
    std::atomic<uint64_t> last_write_ns{0};

    // In-memory state for recovery tracking
    std::mutex state_mutex;
    // Note: Full state tracking would go here for checkpointing
};

// =============================================================================
// HELPER FUNCTIONS
// =============================================================================

static int ensure_directory(const char* path) {
    struct stat st;
    if (stat(path, &st) == 0) {
        return S_ISDIR(st.st_mode) ? 0 : -1;
    }

    // Create directory with parents
    char tmp[512];
    snprintf(tmp, sizeof(tmp), "%s", path);
    size_t len = strlen(tmp);

    // Remove trailing slash
    if (tmp[len - 1] == '/') {
        tmp[len - 1] = '\0';
    }

    // Create each component
    for (char* p = tmp + 1; *p; p++) {
        if (*p == '/') {
            *p = '\0';
            if (mkdir(tmp, 0755) != 0 && errno != EEXIST) {
                return -1;
            }
            *p = '/';
        }
    }

    return mkdir(tmp, 0755) == 0 || errno == EEXIST ? 0 : -1;
}

static uint64_t generate_wal_filename(char* buf, size_t buflen, const char* dir, uint64_t timestamp_ns) {
    snprintf(buf, buflen, "%s/wal_%020llu.bin",
             dir, (unsigned long long)timestamp_ns);
    return timestamp_ns;
}

static int open_new_wal_file(state_store_t* store) {
    uint64_t now = timer::mono_ns();
    generate_wal_filename(store->current_wal_path, sizeof(store->current_wal_path),
                          store->wal_dir, now);

    store->wal_fd = open(store->current_wal_path, O_WRONLY | O_CREAT | O_TRUNC, 0644);
    if (store->wal_fd < 0) {
        fprintf(stderr, "[state_store] Failed to open WAL file %s: %s\n",
                store->current_wal_path, strerror(errno));
        return -1;
    }

    // Write header
    wal_file_header header = {};
    header.magic = WAL_FILE_MAGIC;
    header.version = 1;
    header.created_ns = now;
    header.first_sequence = store->next_sequence.load(std::memory_order_relaxed);
    header.entry_count = 0;

    if (write(store->wal_fd, &header, sizeof(header)) != sizeof(header)) {
        fprintf(stderr, "[state_store] Failed to write WAL header: %s\n", strerror(errno));
        close(store->wal_fd);
        store->wal_fd = -1;
        return -1;
    }

    store->wal_entry_count = 0;
    store->wal_first_sequence = header.first_sequence;

    return 0;
}

static void update_wal_header(state_store_t* store) {
    if (store->wal_fd < 0) return;

    // Seek to entry_count field and update
    off_t offset = offsetof(wal_file_header, entry_count);
    if (lseek(store->wal_fd, offset, SEEK_SET) == offset) {
        uint64_t count = store->wal_entry_count;
        write(store->wal_fd, &count, sizeof(count));
        lseek(store->wal_fd, 0, SEEK_END);  // Back to end
    }
}

static int write_wal_entry(state_store_t* store, const wal_entry_t* entry) {
    if (store->wal_fd < 0) {
        if (open_new_wal_file(store) != 0) {
            return -1;
        }
    }

    ssize_t written = write(store->wal_fd, entry, sizeof(*entry));
    if (written != sizeof(*entry)) {
        fprintf(stderr, "[state_store] WAL write failed: %s\n", strerror(errno));
        return -1;
    }

    store->wal_entry_count++;
    store->stats_written.fetch_add(1, std::memory_order_relaxed);
    store->last_write_ns.store(timer::mono_ns(), std::memory_order_relaxed);

    // Check if we need to rotate
    if (store->wal_entry_count >= store->cfg.max_wal_entries) {
        update_wal_header(store);
        if (store->cfg.sync_on_write) {
            fsync(store->wal_fd);
        }
        close(store->wal_fd);
        store->wal_fd = -1;
        // Next write will open new file
    } else if (store->cfg.sync_on_write) {
        fsync(store->wal_fd);
    }

    return 0;
}

static void write_checkpoint(state_store_t* store) {
    uint64_t now = timer::mono_ns();
    char path[512];
    snprintf(path, sizeof(path), "%s/checkpoint_%020llu.bin",
             store->checkpoint_dir, (unsigned long long)now);

    int fd = open(path, O_WRONLY | O_CREAT | O_TRUNC, 0644);
    if (fd < 0) {
        fprintf(stderr, "[state_store] Failed to create checkpoint %s: %s\n",
                path, strerror(errno));
        return;
    }

    // Write header
    checkpoint_header header = {};
    header.magic = CHECKPOINT_MAGIC;
    header.version = 1;
    header.created_ns = now;
    header.wal_sequence = store->next_sequence.load(std::memory_order_relaxed) - 1;
    header.n_orders = 0;      // TODO: Track active orders
    header.n_triangles = 0;   // TODO: Track active triangles
    header.realized_pnl = 0;  // TODO: Track P&L

    write(fd, &header, sizeof(header));

    // TODO: Write active orders and triangles

    fsync(fd);
    close(fd);

    store->stats_checkpoints.fetch_add(1, std::memory_order_relaxed);
    store->last_checkpoint_ns.store(now, std::memory_order_relaxed);

    fprintf(stderr, "[state_store] Checkpoint written: %s (seq=%llu)\n",
            path, (unsigned long long)header.wal_sequence);
}

// =============================================================================
// BACKGROUND WRITER THREAD
// =============================================================================

static void writer_thread_func(state_store_t* store) {
    wal_entry_t entry;
    uint64_t last_checkpoint = timer::mono_ns();

    while (store->running.load(std::memory_order_relaxed)) {
        // Drain ring buffer
        int entries_written = 0;
        while (store->ring.pop(entry)) {
            write_wal_entry(store, &entry);
            entries_written++;
        }

        // Check if checkpoint requested or interval elapsed
        uint64_t now = timer::mono_ns();
        bool do_checkpoint = store->checkpoint_requested.exchange(false, std::memory_order_relaxed);
        if (!do_checkpoint && store->cfg.checkpoint_interval_ns > 0) {
            if (now - last_checkpoint >= store->cfg.checkpoint_interval_ns) {
                do_checkpoint = true;
            }
        }

        if (do_checkpoint) {
            // Flush WAL first
            if (store->wal_fd >= 0) {
                update_wal_header(store);
                fsync(store->wal_fd);
            }
            write_checkpoint(store);
            last_checkpoint = now;
        }

        // Check if flush requested
        if (store->flush_requested.load(std::memory_order_relaxed)) {
            // Drain any remaining entries
            while (store->ring.pop(entry)) {
                write_wal_entry(store, &entry);
            }
            if (store->wal_fd >= 0) {
                update_wal_header(store);
                fsync(store->wal_fd);
            }
            store->flush_requested.store(false, std::memory_order_release);
            store->flush_cv.notify_all();
        }

        // Sleep briefly if no entries (avoid busy loop)
        if (entries_written == 0) {
            std::this_thread::sleep_for(std::chrono::microseconds(100));
        }
    }

    // Final flush on shutdown
    while (store->ring.pop(entry)) {
        write_wal_entry(store, &entry);
    }
    if (store->wal_fd >= 0) {
        update_wal_header(store);
        fsync(store->wal_fd);
        close(store->wal_fd);
        store->wal_fd = -1;
    }
}

// =============================================================================
// PUBLIC API IMPLEMENTATION
// =============================================================================

state_store_t* state_store_create(const state_store_config_t* cfg) {
    state_store_t* store = new (std::nothrow) state_store_t();
    if (!store) return nullptr;

    // Apply config or defaults
    if (cfg) {
        store->cfg = *cfg;
    } else {
        store->cfg = state_store_config_default();
    }

    // Copy paths
    snprintf(store->wal_dir, sizeof(store->wal_dir), "%s",
             store->cfg.wal_dir ? store->cfg.wal_dir : "./data/wal");
    snprintf(store->checkpoint_dir, sizeof(store->checkpoint_dir), "%s",
             store->cfg.checkpoint_dir ? store->cfg.checkpoint_dir : "./data/checkpoints");

    // Create directories if requested
    if (store->cfg.create_dirs) {
        if (ensure_directory(store->wal_dir) != 0) {
            fprintf(stderr, "[state_store] Failed to create WAL directory: %s\n", store->wal_dir);
            delete store;
            return nullptr;
        }
        if (ensure_directory(store->checkpoint_dir) != 0) {
            fprintf(stderr, "[state_store] Failed to create checkpoint directory: %s\n",
                    store->checkpoint_dir);
            delete store;
            return nullptr;
        }
    }

    fprintf(stderr, "[state_store] Created (wal_dir=%s, checkpoint_dir=%s)\n",
            store->wal_dir, store->checkpoint_dir);

    return store;
}

int state_store_start(state_store_t* store) {
    if (!store || store->running.load(std::memory_order_relaxed)) {
        return 0;
    }

    store->running.store(true, std::memory_order_release);
    store->writer_thread = std::thread(writer_thread_func, store);

    fprintf(stderr, "[state_store] Background writer started\n");
    return 1;
}

void state_store_stop(state_store_t* store) {
    if (!store || !store->running.load(std::memory_order_relaxed)) {
        return;
    }

    store->running.store(false, std::memory_order_release);
    if (store->writer_thread.joinable()) {
        store->writer_thread.join();
    }

    fprintf(stderr, "[state_store] Background writer stopped\n");
}

void state_store_destroy(state_store_t* store) {
    if (!store) return;

    state_store_stop(store);

    if (store->wal_fd >= 0) {
        close(store->wal_fd);
    }

    delete store;
}

// =============================================================================
// HOT PATH API
// =============================================================================

int state_store_log_order(state_store_t* store,
                          const persistent_order_t* order,
                          wal_entry_type_t type) {
    if (!store || !order) return 0;

    wal_entry_t entry = {};
    entry.sequence = store->next_sequence.fetch_add(1, std::memory_order_relaxed);
    entry.timestamp_ns = timer::mono_ns();
    entry.type = type;
    entry.venue_id = order->venue_id;

    // Copy client_order_id to data
    memcpy(entry.data.order_ref.client_order_id, order->client_order_id,
           sizeof(entry.data.order_ref.client_order_id));

    store->stats_logged.fetch_add(1, std::memory_order_relaxed);

    if (!store->ring.push(entry)) {
        store->stats_dropped.fetch_add(1, std::memory_order_relaxed);
        return 0;
    }

    return 1;
}

int state_store_log_triangle(state_store_t* store,
                             const persistent_triangle_t* tri,
                             wal_entry_type_t type) {
    if (!store || !tri) return 0;

    wal_entry_t entry = {};
    entry.sequence = store->next_sequence.fetch_add(1, std::memory_order_relaxed);
    entry.timestamp_ns = timer::mono_ns();
    entry.type = type;
    entry.venue_id = 0;  // Triangles span multiple venues

    entry.data.triangle_leg.triangle_id = tri->triangle_id;
    entry.data.triangle_leg.leg_idx = tri->current_leg;
    entry.data.triangle_leg.new_state = tri->state;

    store->stats_logged.fetch_add(1, std::memory_order_relaxed);

    if (!store->ring.push(entry)) {
        store->stats_dropped.fetch_add(1, std::memory_order_relaxed);
        return 0;
    }

    return 1;
}

int state_store_log_leg_done(state_store_t* store,
                             uint32_t triangle_id,
                             uint8_t leg_idx,
                             uint8_t new_state,
                             double filled_qty,
                             double filled_price,
                             double commission) {
    if (!store) return 0;

    wal_entry_t entry = {};
    entry.sequence = store->next_sequence.fetch_add(1, std::memory_order_relaxed);
    entry.timestamp_ns = timer::mono_ns();
    entry.type = (wal_entry_type_t)(WAL_ENTRY_TRIANGLE_L1_DONE + leg_idx);
    entry.venue_id = 0;

    entry.data.triangle_leg.triangle_id = triangle_id;
    entry.data.triangle_leg.leg_idx = leg_idx;
    entry.data.triangle_leg.new_state = new_state;
    entry.data.triangle_leg.filled_qty = filled_qty;
    entry.data.triangle_leg.filled_price = filled_price;
    entry.data.triangle_leg.commission = commission;

    store->stats_logged.fetch_add(1, std::memory_order_relaxed);

    if (!store->ring.push(entry)) {
        store->stats_dropped.fetch_add(1, std::memory_order_relaxed);
        return 0;
    }

    return 1;
}

// =============================================================================
// RECOVERY API
// =============================================================================

int state_store_recover(state_store_t* store, recovered_state_t* out) {
    if (!store || !out) return 0;

    memset(out, 0, sizeof(*out));
    uint64_t start_ns = timer::mono_ns();

    // Find latest checkpoint
    DIR* dir = opendir(store->checkpoint_dir);
    if (!dir) {
        // No checkpoints - start fresh
        out->recovery_success = 1;
        out->recovery_time_ns = timer::mono_ns() - start_ns;
        fprintf(stderr, "[state_store] No checkpoints found, starting fresh\n");
        return 1;
    }

    char latest_checkpoint[512] = {0};
    uint64_t latest_time = 0;
    struct dirent* entry;

    while ((entry = readdir(dir)) != nullptr) {
        if (strncmp(entry->d_name, "checkpoint_", 11) == 0) {
            char path[512];
            snprintf(path, sizeof(path), "%s/%s", store->checkpoint_dir, entry->d_name);

            struct stat st;
            if (stat(path, &st) == 0 && (uint64_t)st.st_mtime > latest_time) {
                latest_time = st.st_mtime;
                snprintf(latest_checkpoint, sizeof(latest_checkpoint), "%s", path);
            }
        }
    }
    closedir(dir);

    if (latest_checkpoint[0] == '\0') {
        // No valid checkpoints
        out->recovery_success = 1;
        out->recovery_time_ns = timer::mono_ns() - start_ns;
        fprintf(stderr, "[state_store] No valid checkpoints, starting fresh\n");
        return 1;
    }

    // Load checkpoint
    int fd = open(latest_checkpoint, O_RDONLY);
    if (fd < 0) {
        snprintf(out->error_msg, sizeof(out->error_msg),
                 "Failed to open checkpoint: %s", strerror(errno));
        return 0;
    }

    checkpoint_header header;
    if (read(fd, &header, sizeof(header)) != sizeof(header)) {
        close(fd);
        snprintf(out->error_msg, sizeof(out->error_msg), "Failed to read checkpoint header");
        return 0;
    }

    if (header.magic != CHECKPOINT_MAGIC) {
        close(fd);
        snprintf(out->error_msg, sizeof(out->error_msg), "Invalid checkpoint magic");
        return 0;
    }

    out->checkpoint_sequence = header.wal_sequence;
    out->realized_pnl = header.realized_pnl;

    // TODO: Load orders and triangles from checkpoint

    close(fd);

    // Replay WAL entries after checkpoint
    dir = opendir(store->wal_dir);
    if (dir) {
        while ((entry = readdir(dir)) != nullptr) {
            if (strncmp(entry->d_name, "wal_", 4) == 0) {
                char path[512];
                snprintf(path, sizeof(path), "%s/%s", store->wal_dir, entry->d_name);

                int wal_fd = open(path, O_RDONLY);
                if (wal_fd < 0) continue;

                wal_file_header wal_header;
                if (read(wal_fd, &wal_header, sizeof(wal_header)) != sizeof(wal_header)) {
                    close(wal_fd);
                    continue;
                }

                if (wal_header.magic != WAL_FILE_MAGIC) {
                    close(wal_fd);
                    continue;
                }

                // Read and replay entries after checkpoint sequence
                wal_entry_t wal_entry;
                while (read(wal_fd, &wal_entry, sizeof(wal_entry)) == sizeof(wal_entry)) {
                    if (wal_entry.sequence > out->checkpoint_sequence) {
                        // TODO: Apply this entry to state
                        out->last_sequence = wal_entry.sequence;
                    }
                }

                close(wal_fd);
            }
        }
        closedir(dir);
    }

    // Update sequence counter to continue from where we left off
    if (out->last_sequence > 0) {
        store->next_sequence.store(out->last_sequence + 1, std::memory_order_relaxed);
    }

    out->recovery_success = 1;
    out->recovery_time_ns = timer::mono_ns() - start_ns;

    fprintf(stderr, "[state_store] Recovery complete (checkpoint_seq=%llu, last_seq=%llu, time=%.2fms)\n",
            (unsigned long long)out->checkpoint_sequence,
            (unsigned long long)out->last_sequence,
            out->recovery_time_ns / 1e6);

    return 1;
}

void state_store_free_recovered(recovered_state_t* state) {
    if (!state) return;

    if (state->orders) {
        free(state->orders);
        state->orders = nullptr;
    }
    if (state->triangles) {
        free(state->triangles);
        state->triangles = nullptr;
    }
}

// =============================================================================
// CONTROL API
// =============================================================================

void state_store_checkpoint(state_store_t* store) {
    if (!store) return;
    store->checkpoint_requested.store(true, std::memory_order_release);
}

void state_store_flush(state_store_t* store) {
    if (!store) return;

    store->flush_requested.store(true, std::memory_order_release);

    // Wait for flush to complete
    std::unique_lock<std::mutex> lock(store->flush_mutex);
    store->flush_cv.wait(lock, [store]() {
        return !store->flush_requested.load(std::memory_order_acquire);
    });
}

void state_store_get_stats(state_store_t* store, state_store_stats_t* out) {
    if (!store || !out) return;

    out->entries_logged = store->stats_logged.load(std::memory_order_relaxed);
    out->entries_written = store->stats_written.load(std::memory_order_relaxed);
    out->entries_dropped = store->stats_dropped.load(std::memory_order_relaxed);
    out->checkpoints_written = store->stats_checkpoints.load(std::memory_order_relaxed);
    out->last_checkpoint_ns = store->last_checkpoint_ns.load(std::memory_order_relaxed);
    out->last_write_ns = store->last_write_ns.load(std::memory_order_relaxed);

    // Calculate ring pending (approximate)
    size_t head = store->ring.head();
    size_t tail = store->ring.tail();
    out->ring_pending = (head >= tail) ? (head - tail) : (store->ring.capacity() - tail + head);

    // Get WAL file size
    out->wal_file_size = 0;
    if (store->wal_fd >= 0) {
        struct stat st;
        if (fstat(store->wal_fd, &st) == 0) {
            out->wal_file_size = st.st_size;
        }
    }
}

// =============================================================================
// HELPER FUNCTIONS
// =============================================================================

const char* wal_entry_type_name(wal_entry_type_t type) {
    switch (type) {
        case WAL_ENTRY_NONE: return "NONE";

        case WAL_ENTRY_ORDER_PLACED: return "ORDER_PLACED";
        case WAL_ENTRY_ORDER_ACKED: return "ORDER_ACKED";
        case WAL_ENTRY_ORDER_FILLED: return "ORDER_FILLED";
        case WAL_ENTRY_ORDER_PARTIAL: return "ORDER_PARTIAL";
        case WAL_ENTRY_ORDER_CANCELED: return "ORDER_CANCELED";
        case WAL_ENTRY_ORDER_REJECTED: return "ORDER_REJECTED";
        case WAL_ENTRY_ORDER_TIMEOUT: return "ORDER_TIMEOUT";

        case WAL_ENTRY_TRIANGLE_STARTED: return "TRIANGLE_STARTED";
        case WAL_ENTRY_TRIANGLE_L1_DONE: return "TRIANGLE_L1_DONE";
        case WAL_ENTRY_TRIANGLE_L2_DONE: return "TRIANGLE_L2_DONE";
        case WAL_ENTRY_TRIANGLE_L3_DONE: return "TRIANGLE_L3_DONE";
        case WAL_ENTRY_TRIANGLE_COMPLETE: return "TRIANGLE_COMPLETE";
        case WAL_ENTRY_TRIANGLE_FAILED: return "TRIANGLE_FAILED";
        case WAL_ENTRY_TRIANGLE_UNWOUND: return "TRIANGLE_UNWOUND";

        case WAL_ENTRY_STARTUP: return "STARTUP";
        case WAL_ENTRY_SHUTDOWN: return "SHUTDOWN";
        case WAL_ENTRY_CHECKPOINT: return "CHECKPOINT";

        default: return "UNKNOWN";
    }
}
