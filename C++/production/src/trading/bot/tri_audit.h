#pragma once

#include <stdint.h>
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

// Request a one-time ingest freeze for audit purposes.
void tri_audit_request_freeze(uint64_t now_ns);

// Start the freeze if requested; returns true if started.
bool tri_audit_start_freeze_if_requested(uint64_t now_ns);

// Returns true while ingest should be blocked.
bool tri_audit_should_block_ingest(uint64_t now_ns);

// Record a signal during an active freeze.
void tri_audit_note_signal(uint64_t now_ns);

// Returns true if any signal fired during freeze.
bool tri_audit_signal_during_freeze(void);

// Returns true once when freeze completes.
bool tri_audit_freeze_completed(uint64_t now_ns);

// Read current freeze end time (0 if never started).
uint64_t tri_audit_freeze_until_ns(void);

#ifdef __cplusplus
}
#endif
