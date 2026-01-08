#include "venue_supervisor.h"

#include "utils/ticks.h"

namespace venue_supervisor {

namespace {
constexpr uint64_t kBookReadyStableNs = 2ULL * params::timing::NS_PER_SEC;
}

VenueSupervisor::VenueSupervisor() {
    stable_ready_cycles_ = ticks_ns_to_cycles(kBookReadyStableNs);
}

VenueConfig VenueSupervisor::config_for(std::string_view name) {
    if (name == "binance") {
        return {true, SeqMode::Range};
    }
    if (name == "bybit") {
        return {true, SeqMode::StrictIncrement};
    }
    if (name == "okx") {
        return {true, SeqMode::StrictIncrement};
    }
    if (name == "kucoin") {
        return {true, SeqMode::StrictIncrement};
    }
    if (name == "coinbase") {
        return {true, SeqMode::Monotonic};
    }
    if (name == "gateio") {
        return {true, SeqMode::Monotonic};
    }
    if (name == "kraken") {
        return {true, SeqMode::Range};
    }
    return {false, SeqMode::None};
}

bool VenueSupervisor::register_venue(int venue_id, std::string_view /*name*/, VenueConfig cfg) {
    VenueEntry* entry = entry_for(venue_id);
    if (!entry) return false;

    entry->depth_track = cfg.depth_track;
    entry->seq_mode = cfg.seq_mode;
    entry->ready_state = false;
    entry->connected_state = false;
    entry->ever_connected = false;
    entry->snapshot_cycles = 0;
    entry->last_gap_cycles = 0;
    entry->last_seq_by_instrument.fill(0);

    seqlock_write_begin(&entry->lock);
    entry->snap = VenueStatusSnapshot{};
    entry->snap.venue_id = venue_id;
    seqlock_write_end(&entry->lock);

    const uint64_t mask = 1ULL << venue_id;
    registered_mask_.fetch_or(mask, std::memory_order_release);
    set_ready_state(venue_id, false);
    set_connected_state(venue_id, false);
    return true;
}

bool VenueSupervisor::all_connected() const noexcept {
    uint64_t registered = registered_mask_.load(std::memory_order_acquire);
    if (registered == 0) return false;
    uint64_t connected = connected_mask_.load(std::memory_order_acquire);
    return (connected & registered) == registered;
}

void VenueSupervisor::on_quote(const venue_quote_t& quote) {
    if (quote.venue_id < 0 || quote.venue_id >= kMaxVenues) return;
    if (quote.bid <= 0.0 || quote.ask <= 0.0) return;
    if (quote.bid >= quote.ask) return;

    VenueEntry* entry = entry_for(quote.venue_id);
    if (!entry) return;

    const uint64_t now_cycles = quote.ts_local_cycles ? quote.ts_local_cycles : ticks_now_cycles();
    uint32_t flags = 0;
    seqlock_write_begin(&entry->lock);
    flags = entry->snap.flags;
    flags |= VENUE_STATUS_SUBSCRIBED;
    flags |= VENUE_STATUS_TOB_VALID;
    entry->snap.flags = flags;
    entry->snap.msg_count += 1;
    entry->snap.tob_updates += 1;
    entry->snap.last_msg_cycles = now_cycles;
    seqlock_write_end(&entry->lock);

    bool ready = (flags & VENUE_STATUS_CONNECTED) &&
                 (flags & VENUE_STATUS_TOB_VALID) &&
                 !(flags & VENUE_STATUS_DEGRADED);
    set_ready_state(quote.venue_id, ready);
}

void VenueSupervisor::on_depth(const venue_depth_t& depth) {
    if (depth.venue_id < 0 || depth.venue_id >= kMaxVenues) return;

    VenueEntry* entry = entry_for(depth.venue_id);
    if (!entry) return;

    const uint64_t now_cycles = depth.ts_local_cycles ? depth.ts_local_cycles : ticks_now_cycles();
    uint32_t flags = 0;
    bool gap = false;
    uint64_t update_id = depth.update_id;
    uint64_t seq_start = depth.seq_start;
    uint64_t seq_end = depth.seq_end;
    if (seq_start == 0 && seq_end == 0) {
        seq_start = update_id;
        seq_end = update_id;
    }
    uint64_t* inst_seq = nullptr;
    if (entry->seq_mode == SeqMode::Range && depth.instrument_id >= 0 &&
        static_cast<size_t>(depth.instrument_id) < entry->last_seq_by_instrument.size()) {
        inst_seq = &entry->last_seq_by_instrument[static_cast<size_t>(depth.instrument_id)];
    }

    seqlock_write_begin(&entry->lock);
    flags = entry->snap.flags;
    flags |= VENUE_STATUS_SUBSCRIBED;
    entry->snap.msg_count += 1;
    entry->snap.last_msg_cycles = now_cycles;

    if (entry->depth_track) {
        if (depth.is_snapshot) {
            if (entry->snapshot_cycles == 0 || entry->snapshot_cycles < entry->last_gap_cycles) {
                entry->snapshot_cycles = now_cycles;
            }
            if (seq_end > 0) {
                entry->snap.last_seq = seq_end;
                if (inst_seq) {
                    *inst_seq = seq_end;
                }
            }
        } else if (seq_end > 0) {
            uint64_t last_seq = inst_seq ? *inst_seq : entry->snap.last_seq;
            if (entry->seq_mode == SeqMode::Range) {
                if (last_seq > 0) {
                    if (seq_start > last_seq + 1) {
                        gap = true;
                    } else if (seq_end > last_seq) {
                        last_seq = seq_end;
                    }
                } else {
                    last_seq = seq_end;
                }
            } else if (entry->seq_mode == SeqMode::StrictIncrement) {
                if (last_seq > 0 && update_id != last_seq + 1) {
                    gap = true;
                }
            } else if (entry->seq_mode == SeqMode::Monotonic) {
                if (last_seq > 0 && update_id <= last_seq) {
                    gap = true;
                }
            }
            if (!gap) {
                if (entry->seq_mode == SeqMode::Range) {
                    if (last_seq > 0) {
                        entry->snap.last_seq = last_seq;
                    }
                    if (inst_seq) {
                        *inst_seq = last_seq;
                    }
                } else {
                    entry->snap.last_seq = update_id;
                }
            }
        }

        if (gap) {
            entry->snap.gaps += 1;
            entry->last_gap_cycles = now_cycles;
            entry->snapshot_cycles = 0;
            entry->snap.last_seq = 0;
            if (inst_seq) {
                *inst_seq = 0;
            }
            flags |= VENUE_STATUS_DEGRADED;
            flags &= ~VENUE_STATUS_BOOK_READY;
        } else {
            uint64_t snapshot_cycles = entry->snapshot_cycles;
            uint64_t last_gap_cycles = entry->last_gap_cycles;
            uint64_t last_seq = entry->snap.last_seq;
            uint64_t anchor = snapshot_cycles > last_gap_cycles ? snapshot_cycles : last_gap_cycles;
            bool have_snapshot = snapshot_cycles > 0;
            bool have_seq = last_seq > 0;
            if (have_snapshot && have_seq &&
                (stable_ready_cycles_ == 0 || now_cycles >= anchor + stable_ready_cycles_)) {
                flags |= VENUE_STATUS_BOOK_READY;
                flags &= ~VENUE_STATUS_DEGRADED;
            } else {
                flags &= ~VENUE_STATUS_BOOK_READY;
            }
        }
    }

    entry->snap.flags = flags;
    seqlock_write_end(&entry->lock);

    bool ready = (flags & VENUE_STATUS_CONNECTED) &&
                 (flags & VENUE_STATUS_TOB_VALID) &&
                 !(flags & VENUE_STATUS_DEGRADED);
    set_ready_state(depth.venue_id, ready);
}

void VenueSupervisor::on_status(int venue_id, venue_conn_status_t status) {
    VenueEntry* entry = entry_for(venue_id);
    if (!entry) return;

    const uint64_t now_cycles = ticks_now_cycles();
    uint32_t flags = 0;

    seqlock_write_begin(&entry->lock);
    flags = entry->snap.flags;

    if (status == VENUE_CONNECTING || status == VENUE_RECONNECTING) {
        flags |= VENUE_STATUS_CONNECTING;
        flags &= ~VENUE_STATUS_CONNECTED;
        flags &= ~VENUE_STATUS_SUBSCRIBED;
        flags &= ~VENUE_STATUS_TOB_VALID;
        flags &= ~VENUE_STATUS_BOOK_READY;
        entry->snap.last_seq = 0;
    } else if (status == VENUE_CONNECTED) {
        flags |= VENUE_STATUS_CONNECTED;
        flags &= ~VENUE_STATUS_CONNECTING;
        if (!entry->connected_state) {
            if (entry->ever_connected) {
                entry->snap.reconnects += 1;
            }
            entry->ever_connected = true;
        }
    } else if (status == VENUE_DISCONNECTED || status == VENUE_ERROR) {
        flags &= ~VENUE_STATUS_CONNECTED;
        flags &= ~VENUE_STATUS_CONNECTING;
        flags &= ~VENUE_STATUS_SUBSCRIBED;
        flags &= ~VENUE_STATUS_TOB_VALID;
        flags &= ~VENUE_STATUS_BOOK_READY;
        entry->snap.last_seq = 0;
        if (status == VENUE_ERROR) {
            flags |= VENUE_STATUS_DEGRADED;
        }
    }

    entry->snap.flags = flags;
    entry->snap.last_msg_cycles = now_cycles;
    seqlock_write_end(&entry->lock);

    bool connected = (flags & VENUE_STATUS_CONNECTED) != 0;
    set_connected_state(venue_id, connected);
    bool ready = connected &&
                 (flags & VENUE_STATUS_TOB_VALID) &&
                 !(flags & VENUE_STATUS_DEGRADED);
    set_ready_state(venue_id, ready);
}

void VenueSupervisor::on_error(int venue_id) {
    VenueEntry* entry = entry_for(venue_id);
    if (!entry) return;

    uint32_t flags = 0;
    seqlock_write_begin(&entry->lock);
    flags = entry->snap.flags;
    flags |= VENUE_STATUS_DEGRADED;
    entry->snap.flags = flags;
    entry->snap.last_msg_cycles = ticks_now_cycles();
    seqlock_write_end(&entry->lock);

    bool ready = (flags & VENUE_STATUS_CONNECTED) &&
                 (flags & VENUE_STATUS_TOB_VALID) &&
                 !(flags & VENUE_STATUS_DEGRADED);
    set_ready_state(venue_id, ready);
}

bool VenueSupervisor::snapshot(int venue_id, VenueStatusSnapshot* out) const {
    if (!out) return false;
    const VenueEntry* entry = entry_for(venue_id);
    if (!entry) return false;
    uint64_t seq = 0;
    do {
        seq = seqlock_read_begin(&entry->lock);
        *out = entry->snap;
    } while (seqlock_read_retry(&entry->lock, seq));
    return true;
}

void VenueSupervisor::set_ready_state(int venue_id, bool ready) {
    VenueEntry* entry = entry_for(venue_id);
    if (!entry) return;
    if (entry->ready_state == ready) return;
    entry->ready_state = ready;
    const uint64_t mask = 1ULL << venue_id;
    if (ready) {
        ready_mask_.fetch_or(mask, std::memory_order_release);
    } else {
        ready_mask_.fetch_and(~mask, std::memory_order_release);
    }
}

void VenueSupervisor::set_connected_state(int venue_id, bool connected) {
    VenueEntry* entry = entry_for(venue_id);
    if (!entry) return;
    if (entry->connected_state == connected) return;
    entry->connected_state = connected;
    const uint64_t mask = 1ULL << venue_id;
    if (connected) {
        connected_mask_.fetch_or(mask, std::memory_order_release);
    } else {
        connected_mask_.fetch_and(~mask, std::memory_order_release);
    }
}

VenueSupervisor::VenueEntry* VenueSupervisor::entry_for(int venue_id) {
    if (venue_id < 0 || venue_id >= kMaxVenues) return nullptr;
    return &venues_[venue_id];
}

const VenueSupervisor::VenueEntry* VenueSupervisor::entry_for(int venue_id) const {
    if (venue_id < 0 || venue_id >= kMaxVenues) return nullptr;
    return &venues_[venue_id];
}

}  // namespace venue_supervisor
