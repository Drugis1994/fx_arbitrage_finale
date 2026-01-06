#pragma once

#include <cstddef>
#include <cstdint>

namespace params {

// =============================================================================
// HEALTH - State store / WAL
// =============================================================================

namespace health {
    // State store
    inline constexpr const char* DEFAULT_WAL_DIR = "./data/wal";
    inline constexpr const char* DEFAULT_CHECKPOINT_DIR = "./data/checkpoints";
    constexpr uint32_t WAL_VERSION           = 1;
    constexpr uint32_t CHECKPOINT_VERSION    = 1;
    constexpr uint32_t WAL_FILE_MAGIC        = 0x57414C31;  // "WAL1"
    constexpr uint32_t CHECKPOINT_MAGIC      = 0x43484B31;  // "CHK1"
    constexpr size_t WAL_HEADER_SIZE         = 64;
    constexpr size_t WAL_ENTRY_SIZE          = 64;
    constexpr size_t WAL_ENTRY_ALIGNMENT     = 64;    // Keep WAL entries at 64 bytes
    constexpr size_t WAL_HEADER_RESERVED_SIZE = 32;    // WAL header padding bytes
    constexpr size_t CHECKPOINT_HEADER_RESERVED_SIZE = 24; // Checkpoint header padding bytes
    constexpr size_t WAL_ENTRY_DATA_SIZE     = 40;     // WAL entry payload size
    constexpr int    STATE_STORE_DIR_MODE    = 0755;   // mkdir permissions
    constexpr int    STATE_STORE_FILE_MODE   = 0644;   // WAL/checkpoint file permissions
    constexpr int    STATE_STORE_FILENAME_TS_WIDTH = 20; // Zero-pad width for timestamped files
    constexpr uint64_t STATE_CHECKPOINT_INTERVAL_NS = 60'000'000'000ULL;  // 60s checkpoint interval
    constexpr size_t STATE_MAX_WAL_ENTRIES   = 1000000;     // 1M entries (~64MB per WAL file)
    constexpr size_t STATE_RING_CAPACITY     = 4096;        // State store ring buffer (power of 2)
    constexpr size_t STATE_STORE_ORDER_ID_SIZE = 48;
    constexpr int    STATE_SYNC_ON_WRITE_DEFAULT = 0;
    constexpr int    STATE_CREATE_DIRS_DEFAULT = 1;
}

} // namespace params
