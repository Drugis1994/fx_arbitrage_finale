#pragma once

#include <atomic>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>

#include "Websocket/shard_manager_core.h"
#include "adapters/common/symbol_cache.h"
#include "core/config/params.h"

namespace adapter {

class CoinbaseAdapter;

class CoinbaseL2ShardManager
    : public ShardManagerCore<CoinbaseL2ShardManager,
                              params::venues::coinbase::L2_SLOT_BYTES,
                              params::venues::coinbase::L2_RING_SIZE> {
    friend class ShardManagerCore<CoinbaseL2ShardManager,
                                  params::venues::coinbase::L2_SLOT_BYTES,
                                  params::venues::coinbase::L2_RING_SIZE>;
public:
    CoinbaseL2ShardManager() = default;
    ~CoinbaseL2ShardManager();

    void start(CoinbaseAdapter& adapter, const char** symbols, size_t n_symbols, int channels);
    void stop();

    void on_base_connect();
    void request_resync_all(const char* reason);

    bool allow_depth(std::string_view product_id, bool is_snapshot);
    const std::vector<const SymbolEntry*>* resolve_entries(std::string_view product_id) const;

    bool is_running() const { return running_.load(std::memory_order_relaxed); }
    bool sharding_enabled() const { return use_depth_; }

private:
    using Base = ShardManagerCore<CoinbaseL2ShardManager,
                                  params::venues::coinbase::L2_SLOT_BYTES,
                                  params::venues::coinbase::L2_RING_SIZE>;
    using Shard = typename Base::Shard;

    // Symbol-state boundary (minimal, per-venue):
    // - Owned/written by shard worker thread (snapshot_seen/missing/subscribe_cycles).
    // - Read by adapter callbacks via allow_depth/resolve_entries (atomics for cross-thread visibility).
    // TODO: formalize a shared per-(venue,symbol) state container without touching orderbook logic.
    struct NormalizedProduct {
        NormalizedProduct() = default;
        NormalizedProduct(const NormalizedProduct&) = delete;
        NormalizedProduct& operator=(const NormalizedProduct&) = delete;
        NormalizedProduct(NormalizedProduct&& other) noexcept
            : normalized_id(std::move(other.normalized_id)),
              requested_ids(std::move(other.requested_ids)),
              entries(std::move(other.entries)),
              snapshot_seen(other.snapshot_seen.load(std::memory_order_relaxed)),
              missing(other.missing.load(std::memory_order_relaxed)),
              subscribe_cycles(other.subscribe_cycles) {}
        NormalizedProduct& operator=(NormalizedProduct&& other) noexcept {
            if (this != &other) {
                normalized_id = std::move(other.normalized_id);
                requested_ids = std::move(other.requested_ids);
                entries = std::move(other.entries);
                snapshot_seen.store(other.snapshot_seen.load(std::memory_order_relaxed),
                                    std::memory_order_relaxed);
                missing.store(other.missing.load(std::memory_order_relaxed),
                              std::memory_order_relaxed);
                subscribe_cycles = other.subscribe_cycles;
            }
            return *this;
        }

        std::string normalized_id;
        std::vector<std::string> requested_ids;
        std::vector<const SymbolEntry*> entries;
        std::atomic<uint8_t> snapshot_seen{0};
        std::atomic<uint8_t> missing{0};
        uint64_t subscribe_cycles{0};
    };

    void build_products(const char** symbols, size_t n_symbols);
    void build_shards();
    void check_snapshot_timeouts(uint64_t now_cycles);
    void maybe_print_metrics(uint64_t now_cycles);

    void handle_shard_frame(const std::shared_ptr<Shard>& shard, std::string_view msg);
    void handle_shard_error(Shard& shard, std::string_view err_msg);
    void handle_error_frame(const std::shared_ptr<Shard>& shard, std::string_view err_msg);
    void handle_sequence_gap(Shard& shard, int64_t seq_num);

    std::string build_subscribe_message(const char* channel,
                                        const std::vector<std::string>& product_ids,
                                        bool include_jwt,
                                        std::string_view jwt);
    std::string build_products_json(const std::vector<std::string>& product_ids);

    void mark_missing_products(const std::vector<std::string>& normalized_ids,
                               const char* reason);
    void mark_missing_product(NormalizedProduct& product, const char* reason);
    void split_shard(const std::shared_ptr<Shard>& shard, std::string_view reason);
    bool is_too_many_streams_error(std::string_view msg) const;

    void refresh_public_jwt();
    uint64_t hash_product_ids(const std::vector<std::string>& ids) const;

    // ShardManagerCore hooks
    void core_on_worker_start();
    void core_periodic(uint64_t now_cycles);
    bool core_use_shards() const { return use_depth_; }
    uint64_t core_subscribe_deadline_cycles() const { return subscribe_deadline_cycles_; }
    void core_on_message(const std::shared_ptr<Shard>& shard, std::string_view msg);
    void core_on_message_enqueued(uint64_t ts_cycles, size_t len);
    void core_on_ring_drop(Shard& shard, size_t len);
    bool core_include_jwt() const;
    std::string_view core_jwt();
    uint64_t core_base_subscribe_key(bool include_jwt) const;
    uint64_t core_shard_subscribe_key(const Shard& shard, bool include_jwt) const;
    void core_build_base_subscriptions(std::vector<std::string>& out,
                                       bool include_jwt,
                                       std::string_view jwt);
    void core_build_shard_subscriptions(const Shard& shard,
                                        std::vector<std::string>& out,
                                        bool include_jwt,
                                        std::string_view jwt);
    void core_on_base_subscribe_sent();
    void core_on_shard_subscribe_sent(Shard& shard, uint64_t now_cycles);
    void core_on_shard_connect_start(const Shard& shard);
    void core_on_shard_subscribe_wait(const Shard& shard);
    void core_on_subscribe_timeout(const Shard& shard);

    CoinbaseAdapter* adapter_{nullptr};
    int channels_{0};
    bool use_depth_{false};
    bool use_ticker_{false};
    bool use_trades_{false};

    std::vector<NormalizedProduct> products_;
    std::unordered_map<std::string, size_t, FNV1aHash, std::equal_to<>> product_index_;

    uint64_t base_products_key_{0};

    std::atomic<uint64_t> requested_products_count_{0};
    std::atomic<uint64_t> normalized_products_count_{0};
    std::atomic<uint64_t> snapshot_products_count_{0};
    std::atomic<uint64_t> missing_products_count_{0};
    std::atomic<uint64_t> depth_msgs_total_{0};
    std::atomic<uint64_t> error_frames_total_{0};
    uint64_t subscribe_deadline_cycles_{0};

    std::unordered_map<std::string, bool, FNV1aHash, std::equal_to<>> missing_set_;
    std::vector<std::string> missing_list_;

    uint64_t last_metrics_cycles_{0};
    uint64_t last_missing_log_cycles_{0};
    uint64_t public_jwt_key_{0};
    std::string public_jwt_;

    int next_shard_id_{0};
};

}  // namespace adapter
