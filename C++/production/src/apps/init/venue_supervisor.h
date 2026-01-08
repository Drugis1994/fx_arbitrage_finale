#pragma once

#include <array>
#include <atomic>
#include <cstdint>
#include <string_view>

#include "infra/seqlock.h"
#include "venue/venue_types.h"
#include "core/config/params.h"

namespace venue_supervisor {

enum VenueStatusFlag : uint32_t {
    VENUE_STATUS_CONNECTING = 1u << 0,
    VENUE_STATUS_CONNECTED  = 1u << 1,
    VENUE_STATUS_SUBSCRIBED = 1u << 2,
    VENUE_STATUS_TOB_VALID  = 1u << 3,
    VENUE_STATUS_BOOK_READY = 1u << 4,
    VENUE_STATUS_DEGRADED   = 1u << 5
};

enum class SeqMode : uint8_t {
    None = 0,
    Monotonic = 1,
    StrictIncrement = 2,
    Range = 3
};

struct VenueStatusSnapshot {
    uint32_t flags{0};
    int32_t venue_id{-1};
    uint64_t msg_count{0};
    uint64_t tob_updates{0};
    uint64_t reconnects{0};
    uint64_t last_msg_cycles{0};
    uint64_t last_seq{0};
    uint64_t gaps{0};
};

struct VenueConfig {
    bool depth_track{false};
    SeqMode seq_mode{SeqMode::None};
};

class VenueSupervisor {
public:
    VenueSupervisor();

    bool register_venue(int venue_id, std::string_view name, VenueConfig cfg);

    static VenueConfig config_for(std::string_view name);

    void on_quote(const venue_quote_t& quote);
    void on_depth(const venue_depth_t& depth);
    void on_status(int venue_id, venue_conn_status_t status);
    void on_error(int venue_id);

    bool snapshot(int venue_id, VenueStatusSnapshot* out) const;

    uint64_t ready_mask() const noexcept {
        return ready_mask_.load(std::memory_order_acquire);
    }
    uint64_t connected_mask() const noexcept {
        return connected_mask_.load(std::memory_order_acquire);
    }
    uint64_t registered_mask() const noexcept {
        return registered_mask_.load(std::memory_order_acquire);
    }
    bool all_connected() const noexcept;

private:
    struct VenueEntry {
        seqlock_t lock{};
        VenueStatusSnapshot snap{};
        bool depth_track{false};
        SeqMode seq_mode{SeqMode::None};
        bool ready_state{false};
        bool connected_state{false};
        bool ever_connected{false};
        uint64_t snapshot_cycles{0};
        uint64_t last_gap_cycles{0};
        std::array<uint64_t, params::buffers::PAIR_ARB_MAX_PAIRS> last_seq_by_instrument{};
    };

    static constexpr int kMaxVenues = params::apps::MAX_VENUE_STATS;
    std::array<VenueEntry, kMaxVenues> venues_{};
    std::atomic<uint64_t> ready_mask_{0};
    std::atomic<uint64_t> connected_mask_{0};
    std::atomic<uint64_t> registered_mask_{0};
    uint64_t stable_ready_cycles_{0};

    void set_ready_state(int venue_id, bool ready);
    void set_connected_state(int venue_id, bool connected);
    VenueEntry* entry_for(int venue_id);
    const VenueEntry* entry_for(int venue_id) const;
};

}  // namespace venue_supervisor
