#include "coinbase_l2_shard_manager.h"

#include "coinbase_adapter.h"
#include "coinbase_ws_input.h"
#include "parsing/fast_parser.h"
#include "utils/logger.h"
#include "utils/ticks.h"
#include "core/utils/thread_utils.h"

#include <algorithm>
#include <cctype>

namespace adapter {

namespace {

constexpr uint64_t kFNVOffset = 14695981039346656037ULL;
constexpr uint64_t kFNVPrime = 1099511628211ULL;

std::string normalize_public_product_id(std::string_view pid) {
    if (pid == "USDT-USDC" || pid == "EURC-USDC") {
        return std::string(pid);
    }
    if (pid.size() >= 5 && pid.compare(pid.size() - 5, 5, "-USDC") == 0) {
        std::string out(pid);
        out.pop_back();  // USDC -> USD
        return out;
    }
    return std::string(pid);
}

uint64_t fnv1a_append(uint64_t hash, std::string_view data) {
    for (unsigned char c : data) {
        hash ^= static_cast<uint64_t>(c);
        hash *= kFNVPrime;
    }
    return hash;
}

}  // namespace

CoinbaseL2ShardManager::~CoinbaseL2ShardManager() {
    stop();
}

void CoinbaseL2ShardManager::start(CoinbaseAdapter& adapter,
                                   const char** symbols,
                                   size_t n_symbols,
                                   int channels) {
    stop();
    adapter_ = &adapter;
    channels_ = channels;
    use_depth_ = (channels & CHANNEL_DEPTH) != 0;
    use_ticker_ = (channels & CHANNEL_QUOTES) != 0;
    use_trades_ = (channels & CHANNEL_TRADES) != 0;

    build_products(symbols, n_symbols);
    build_shards();

    const bool already_connected =
        adapter.get_state().ws_connected.load(std::memory_order_relaxed);
    set_base_ws(adapter.get_state().ws_client);
    set_base_connected(already_connected);
    if (already_connected) {
        request_base_subscribe();
    } else {
        base_pending_subscribe_.store(false, std::memory_order_relaxed);
        base_subscribed_.store(false, std::memory_order_relaxed);
    }

    limiter_.reset(params::venues::coinbase::L2_SUB_RATE_PER_SEC,
                   params::venues::coinbase::L2_SUB_BURST);
    subscribe_deadline_cycles_ =
        ticks_ns_to_cycles(5ULL * params::timing::NS_PER_SEC);

    start_core();
}

void CoinbaseL2ShardManager::stop() {
    stop_core();

    for (auto& shard : shards_) {
        if (!shard) continue;
        shard->active.store(false, std::memory_order_relaxed);
        shard->epoch.fetch_add(1, std::memory_order_relaxed);
        if (shard->ws) {
            shard->ws->stop();
        }
    }

    reset_core_state();
    products_.clear();
    product_index_.clear();
    missing_set_.clear();
    missing_list_.clear();
    public_jwt_.clear();
    public_jwt_key_ = 0;
    adapter_ = nullptr;
}

void CoinbaseL2ShardManager::on_base_connect() {
    set_base_connected(true);
    if (base_pending_subscribe_.exchange(true, std::memory_order_relaxed)) {
        return;
    }
    base_subscribed_.store(false, std::memory_order_relaxed);
}

void CoinbaseL2ShardManager::request_resync_all(const char* reason) {
    if (!use_depth_) return;
    if (!reason || !*reason) reason = "unknown";
    fprintf(stderr, "[coinbase-l2] resync_all reason=%s\n", reason);
    for (auto& shard : shards_) {
        if (!shard || !shard->active.load(std::memory_order_relaxed)) continue;
        shard->epoch.fetch_add(1, std::memory_order_relaxed);
        shard->connected.store(false, std::memory_order_relaxed);
        shard->subscribed.store(false, std::memory_order_relaxed);
        if (shard->ws) {
            shard->ws->restart();
        }
    }
}

const std::vector<const SymbolEntry*>* CoinbaseL2ShardManager::resolve_entries(
    std::string_view product_id) const {
    auto it = product_index_.find(product_id);
    if (it == product_index_.end()) {
        return nullptr;
    }
    return &products_[it->second].entries;
}

bool CoinbaseL2ShardManager::allow_depth(std::string_view product_id, bool is_snapshot) {
    auto it = product_index_.find(product_id);
    if (it == product_index_.end()) {
        return false;
    }
    NormalizedProduct& product = products_[it->second];
    if (product.missing.load(std::memory_order_relaxed) != 0) {
        return false;
    }
    if (is_snapshot) {
        if (product.snapshot_seen.exchange(1, std::memory_order_relaxed) == 0) {
            snapshot_products_count_.fetch_add(product.requested_ids.size(),
                                               std::memory_order_relaxed);
        }
        return true;
    }
    return product.snapshot_seen.load(std::memory_order_relaxed) != 0;
}

void CoinbaseL2ShardManager::build_products(const char** symbols, size_t n_symbols) {
    products_.clear();
    product_index_.clear();
    missing_set_.clear();
    missing_list_.clear();
    requested_products_count_.store(0, std::memory_order_relaxed);
    normalized_products_count_.store(0, std::memory_order_relaxed);
    snapshot_products_count_.store(0, std::memory_order_relaxed);
    missing_products_count_.store(0, std::memory_order_relaxed);
    depth_msgs_total_.store(0, std::memory_order_relaxed);
    error_frames_total_.store(0, std::memory_order_relaxed);

    std::unordered_map<std::string, std::vector<std::string>, FNV1aHash, std::equal_to<>> normalized_map;
    std::unordered_map<std::string, bool, FNV1aHash, std::equal_to<>> requested_seen;

    for (size_t i = 0; i < n_symbols; ++i) {
        if (!symbols[i]) continue;
        std::string venue_sym = adapter_->symbol_to_venue(symbols[i]);
        if (venue_sym.empty()) continue;
        if (requested_seen.emplace(venue_sym, true).second) {
            requested_products_count_.fetch_add(1, std::memory_order_relaxed);
        }
        std::string normalized = normalize_public_product_id(venue_sym);
        auto& list = normalized_map[normalized];
        if (std::find(list.begin(), list.end(), venue_sym) == list.end()) {
            list.push_back(venue_sym);
        }
    }

    std::vector<std::string> normalized_ids;
    normalized_ids.reserve(normalized_map.size());
    for (const auto& kv : normalized_map) {
        normalized_ids.push_back(kv.first);
    }
    std::sort(normalized_ids.begin(), normalized_ids.end());
    base_products_key_ = hash_product_ids(normalized_ids);

    products_.reserve(normalized_ids.size());
    for (const auto& normalized_id : normalized_ids) {
        NormalizedProduct product;
        product.normalized_id = normalized_id;
        product.requested_ids = normalized_map[normalized_id];
        for (const auto& req : product.requested_ids) {
            const auto* entry = adapter_->get_state().sym_cache.lookup(req);
            if (entry) {
                product.entries.push_back(entry);
            } else {
                if (missing_set_.emplace(req, true).second) {
                    missing_list_.push_back(req);
                    missing_products_count_.fetch_add(1, std::memory_order_relaxed);
                }
                product.missing.store(1, std::memory_order_relaxed);
            }
        }
        size_t idx = products_.size();
        products_.push_back(std::move(product));
        product_index_[normalized_id] = idx;
    }

    normalized_products_count_.store(products_.size(), std::memory_order_relaxed);

    fprintf(stderr,
            "[coinbase-l2] products requested=%llu normalized=%llu\n",
            (unsigned long long)requested_products_count_.load(std::memory_order_relaxed),
            (unsigned long long)normalized_products_count_.load(std::memory_order_relaxed));
}

void CoinbaseL2ShardManager::build_shards() {
    reset_core_state();
    next_shard_id_ = 0;

    if (!use_depth_) {
        return;
    }

    const size_t cap = params::venues::coinbase::L2_MAX_PRODUCTS_PER_CONN;
    if (cap == 0 || products_.empty()) {
        return;
    }

    auto& state = adapter_->get_state();
    if (!state.loop) {
        fprintf(stderr, "[coinbase-l2] no loop available for shard setup\n");
        return;
    }

    std::vector<std::string> normalized_ids;
    normalized_ids.reserve(products_.size());
    for (const auto& p : products_) {
        normalized_ids.push_back(p.normalized_id);
    }

    for (size_t i = 0; i < normalized_ids.size(); i += cap) {
        size_t end = std::min(normalized_ids.size(), i + cap);
        std::vector<std::string> chunk(normalized_ids.begin() + i, normalized_ids.begin() + end);

        auto shard = std::make_shared<Shard>();
        shard->id = next_shard_id_++;
        shard->product_ids = std::move(chunk);
        shard->product_key = hash_product_ids(shard->product_ids);

        auto weak = std::weak_ptr<Shard>(shard);
        shard->ws = std::make_shared<WsClientAsync>(
            *state.loop,
            state.ws_url,
            [this, weak](std::string_view msg) {
                if (auto s = weak.lock()) {
                    enqueue_message(*s, msg);
                }
            },
            [this, weak](std::string_view err) {
                if (auto s = weak.lock()) {
                    handle_shard_error(*s, err);
                }
            });
        shard->ws->set_venue_id(state.venue_id);
        shard->ws->set_ping_interval(state.ws_ping_sec);
        shard->ws->set_sub_delay_ms(0);
        shard->ws->set_on_connect([this, weak]() {
            if (auto s = weak.lock()) {
                notify_shard_connected(s);
                fprintf(stderr,
                        "[coinbase-l2] shard_connected id=%d products=%zu\n",
                        s->id, s->product_ids.size());
            }
        });

        shards_.push_back(shard);
        connect_queue_.push_back(shard);
    }

    fprintf(stderr,
            "[coinbase-l2] shards=%zu cap=%zu\n",
            shards_.size(),
            params::venues::coinbase::L2_MAX_PRODUCTS_PER_CONN);
}

uint64_t CoinbaseL2ShardManager::hash_product_ids(
    const std::vector<std::string>& ids) const {
    uint64_t hash = kFNVOffset;
    for (const auto& id : ids) {
        hash = fnv1a_append(hash, id);
        // Separator to reduce collisions between concatenated strings.
        hash ^= 0xFFu;
        hash *= kFNVPrime;
    }
    return hash;
}

void CoinbaseL2ShardManager::refresh_public_jwt() {
    public_jwt_.clear();
    public_jwt_key_ = 0;
    if (!adapter_ || !adapter_->public_ws_jwt_enabled()) {
        return;
    }
    // TODO: refresh when JWT rotates; currently cached for the session.
    public_jwt_ = adapter_->build_public_ws_jwt();
    public_jwt_key_ = public_jwt_.empty() ? kFNVOffset : fnv1a_append(kFNVOffset, public_jwt_);
}

void CoinbaseL2ShardManager::core_on_worker_start() {
    thread_utils::set_thread_name("coinbase_l2");
    last_metrics_cycles_ = ticks_now_cycles();
}

void CoinbaseL2ShardManager::core_periodic(uint64_t now_cycles) {
    check_snapshot_timeouts(now_cycles);
    maybe_print_metrics(now_cycles);
}

void CoinbaseL2ShardManager::core_on_message(const std::shared_ptr<Shard>& shard,
                                             std::string_view msg) {
    if (!adapter_ || !shard) return;
    adapter_->record_ws_activity();
    adapter_->emit_ws_message(msg);
    handle_shard_frame(shard, msg);
}

void CoinbaseL2ShardManager::core_on_message_enqueued(uint64_t ts_cycles, size_t len) {
    (void)len;
    if (!adapter_) return;
    adapter_->get_state().conn_stats.last_rx_cycles.store(ts_cycles, std::memory_order_relaxed);
}

void CoinbaseL2ShardManager::core_on_ring_drop(Shard& shard, size_t len) {
    (void)shard;
    (void)len;
}

bool CoinbaseL2ShardManager::core_include_jwt() const {
    return adapter_ && adapter_->public_ws_jwt_enabled();
}

std::string_view CoinbaseL2ShardManager::core_jwt() {
    if (!core_include_jwt()) {
        return {};
    }
    if (public_jwt_key_ == 0) {
        refresh_public_jwt();
    }
    return public_jwt_;
}

uint64_t CoinbaseL2ShardManager::core_base_subscribe_key(bool include_jwt) const {
    uint64_t key = base_products_key_;
    key ^= static_cast<uint64_t>(use_ticker_) << 1;
    key ^= static_cast<uint64_t>(use_trades_) << 2;
    if (include_jwt) {
        key ^= 0x9e3779b97f4a7c15ULL;
        key ^= public_jwt_key_;
    }
    return key;
}

uint64_t CoinbaseL2ShardManager::core_shard_subscribe_key(const Shard& shard,
                                                          bool include_jwt) const {
    uint64_t key = shard.product_key;
    if (include_jwt) {
        key ^= 0x9e3779b97f4a7c15ULL;
        key ^= public_jwt_key_;
    }
    return key;
}

void CoinbaseL2ShardManager::core_build_base_subscriptions(std::vector<std::string>& out,
                                                           bool include_jwt,
                                                           std::string_view jwt) {
    out.clear();
    std::vector<std::string> product_ids;
    product_ids.reserve(products_.size());
    for (const auto& p : products_) {
        product_ids.push_back(p.normalized_id);
    }
    if (product_ids.empty()) {
        return;
    }

    out.reserve(1 + (use_ticker_ ? 1 : 0) + (use_trades_ ? 1 : 0));
    out.push_back(build_subscribe_message("heartbeats", product_ids, include_jwt, jwt));
    if (use_ticker_) {
        out.push_back(build_subscribe_message("ticker", product_ids, include_jwt, jwt));
    }
    if (use_trades_) {
        out.push_back(build_subscribe_message("market_trades", product_ids, include_jwt, jwt));
    }
}

void CoinbaseL2ShardManager::core_build_shard_subscriptions(const Shard& shard,
                                                            std::vector<std::string>& out,
                                                            bool include_jwt,
                                                            std::string_view jwt) {
    out.clear();
    if (shard.product_ids.empty()) {
        return;
    }
    out.reserve(2);
    out.push_back(build_subscribe_message("heartbeats", shard.product_ids, include_jwt, jwt));
    out.push_back(build_subscribe_message("level2", shard.product_ids, include_jwt, jwt));
}

void CoinbaseL2ShardManager::core_on_base_subscribe_sent() {
    fprintf(stderr,
            "[coinbase-l2] base_subscribe products=%zu ticker=%d trades=%d\n",
            products_.size(),
            use_ticker_ ? 1 : 0,
            use_trades_ ? 1 : 0);
}

void CoinbaseL2ShardManager::core_on_shard_subscribe_sent(Shard& shard, uint64_t now_cycles) {
    for (const auto& pid : shard.product_ids) {
        auto it = product_index_.find(pid);
        if (it == product_index_.end()) continue;
        NormalizedProduct& product = products_[it->second];
        if (product.missing.load(std::memory_order_relaxed) != 0) continue;
        product.subscribe_cycles = now_cycles;
        product.snapshot_seen.store(0, std::memory_order_relaxed);
    }

    fprintf(stderr,
            "[coinbase-l2] shard_subscribe id=%d products=%zu\n",
            shard.id,
            shard.product_ids.size());
}

void CoinbaseL2ShardManager::core_on_shard_connect_start(const Shard& shard) {
    fprintf(stderr,
            "[coinbase-l2] shard_connect id=%d products=%zu\n",
            shard.id, shard.product_ids.size());
}

void CoinbaseL2ShardManager::core_on_shard_subscribe_wait(const Shard& shard) {
    fprintf(stderr,
            "[coinbase-l2] shard_subscribe_wait id=%d ws=%d connected=%d\n",
            shard.id,
            shard.ws ? 1 : 0,
            shard.connected.load(std::memory_order_relaxed) ? 1 : 0);
}

void CoinbaseL2ShardManager::core_on_subscribe_timeout(const Shard& shard) {
    log_warn("coinbase", "subscribe_timeout", "shard=%d", shard.id);
    fprintf(stderr, "[coinbase-l2] shard_subscribe_timeout id=%d\n", shard.id);
}

void CoinbaseL2ShardManager::check_snapshot_timeouts(uint64_t now_cycles) {
    if (!use_depth_) return;
    uint64_t timeout_cycles = ticks_ms_to_cycles(
        params::venues::coinbase::L2_SNAPSHOT_TIMEOUT_MS);
    for (auto& product : products_) {
        if (product.missing.load(std::memory_order_relaxed) != 0) continue;
        if (product.snapshot_seen.load(std::memory_order_relaxed) != 0) continue;
        uint64_t sub_cycles = product.subscribe_cycles;
        if (sub_cycles == 0) continue;
        if (now_cycles > sub_cycles && (now_cycles - sub_cycles) > timeout_cycles) {
            mark_missing_product(product, "snapshot_timeout");
        }
    }
}

void CoinbaseL2ShardManager::maybe_print_metrics(uint64_t now_cycles) {
    const uint64_t interval_cycles =
        ticks_ns_to_cycles(5ULL * params::timing::NS_PER_SEC);
    if (now_cycles - last_metrics_cycles_ < interval_cycles) return;
    last_metrics_cycles_ = now_cycles;

    fprintf(stderr,
            "[coinbase-l2] stats shards=%zu depth_msgs=%llu snapshots=%llu missing=%llu errors=%llu\n",
            shards_.size(),
            (unsigned long long)depth_msgs_total_.load(std::memory_order_relaxed),
            (unsigned long long)snapshot_products_count_.load(std::memory_order_relaxed),
            (unsigned long long)missing_products_count_.load(std::memory_order_relaxed),
            (unsigned long long)error_frames_total_.load(std::memory_order_relaxed));

    for (const auto& shard : shards_) {
        if (!shard) continue;
        const uint64_t depth_msgs = shard->stats.depth_msgs.load(std::memory_order_relaxed);
        const uint64_t dropped = shard->stats.dropped.load(std::memory_order_relaxed);
        const uint64_t max_len = shard->stats.max_msg_len_seen.load(std::memory_order_relaxed);
        fprintf(stderr,
                "[coinbase-l2] shard=%d products=%zu depth_msgs=%llu dropped=%llu max_len=%llu\n",
                shard->id,
                shard->product_ids.size(),
                (unsigned long long)depth_msgs,
                (unsigned long long)dropped,
                (unsigned long long)max_len);
    }

    if (!missing_list_.empty()) {
        fprintf(stderr, "[coinbase-l2] missing_list=%zu ", missing_list_.size());
        for (size_t i = 0; i < missing_list_.size(); ++i) {
            if (i) fprintf(stderr, ",");
            fprintf(stderr, "%s", missing_list_[i].c_str());
        }
        fprintf(stderr, "\n");
    }
}

void CoinbaseL2ShardManager::handle_shard_frame(const std::shared_ptr<Shard>& shard,
                                                 std::string_view msg) {
    if (!shard) return;
    auto& parser = fast_json::get_dom_parser();
    auto& ws_buf = fast_json::get_ws_buffer();
    const char* buf = ws_buf.prepare(msg);
    auto parse_result = parser.parse(buf, msg.size());
    if (parse_result.error()) {
        shard->stats.error_frames.fetch_add(1, std::memory_order_relaxed);
        error_frames_total_.fetch_add(1, std::memory_order_relaxed);
        return;
    }
    simdjson::dom::element doc = parse_result.value();
    if (!doc.is_object()) return;

    std::string_view type_sv;
    auto type_result = doc["type"];
    if (!type_result.error() && type_result.is_string()) {
        type_sv = type_result.get_string().value();
    }
    if (type_sv == "error") {
        std::string_view msg_sv;
        if (doc["message"].get_string().get(msg_sv)) msg_sv = std::string_view{};
        handle_error_frame(shard, msg_sv);
        return;
    }

    std::string_view channel_sv;
    auto channel_result = doc["channel"];
    if (!channel_result.error() && channel_result.is_string()) {
        channel_sv = channel_result.get_string().value();
    }

    if (channel_sv == "l2_data" || channel_sv == "level2") {
        shard->stats.depth_msgs.fetch_add(1, std::memory_order_relaxed);
        depth_msgs_total_.fetch_add(1, std::memory_order_relaxed);

        int64_t seq_num = -1;
        auto seq_result = doc["sequence_num"];
        if (!seq_result.error()) {
            if (seq_result.is_int64()) {
                seq_num = seq_result.get_int64().value();
            } else if (seq_result.is_uint64()) {
                seq_num = static_cast<int64_t>(seq_result.get_uint64().value());
            } else if (seq_result.is_string()) {
                std::string_view sv;
                if (!seq_result.get_string().get(sv)) {
                    fast_parse::parse_int64(sv, seq_num);
                }
            }
        }
        if (seq_num >= 0) {
            handle_sequence_gap(*shard, seq_num);
        }
    }

    CoinbaseWsIn::handle_cdp_message(*adapter_, doc);
}

void CoinbaseL2ShardManager::handle_shard_error(Shard& shard, std::string_view err_msg) {
    shard.stats.error_frames.fetch_add(1, std::memory_order_relaxed);
    error_frames_total_.fetch_add(1, std::memory_order_relaxed);
    if (!err_msg.empty()) {
        log_event("coinbase", "ws_error", "shard=%d msg=%.*s",
                  shard.id, (int)err_msg.size(), err_msg.data());
    }
}

void CoinbaseL2ShardManager::handle_error_frame(const std::shared_ptr<Shard>& shard,
                                                std::string_view err_msg) {
    if (!shard) return;
    shard->stats.error_frames.fetch_add(1, std::memory_order_relaxed);
    error_frames_total_.fetch_add(1, std::memory_order_relaxed);
    if (!err_msg.empty()) {
        log_event("coinbase", "sub_error", "shard=%d msg=%.*s",
                  shard->id, (int)err_msg.size(), err_msg.data());
    }
    if (is_too_many_streams_error(err_msg)) {
        split_shard(shard, "too_many_streams");
        return;
    }
    mark_missing_products(shard->product_ids, "subscribe_error");
}

void CoinbaseL2ShardManager::handle_sequence_gap(Shard& shard, int64_t seq_num) {
    int64_t last = shard.last_seq.load(std::memory_order_relaxed);
    if (last >= 0 && seq_num <= last) {
        log_warn("coinbase", "seq_gap", "shard=%d seq=%lld last=%lld",
                 shard.id,
                 static_cast<long long>(seq_num),
                 static_cast<long long>(last));
        shard.epoch.fetch_add(1, std::memory_order_relaxed);
        shard.connected.store(false, std::memory_order_relaxed);
        shard.subscribed.store(false, std::memory_order_relaxed);
        if (shard.ws) {
            shard.ws->restart();
        }
        return;
    }
    shard.last_seq.store(seq_num, std::memory_order_relaxed);
}

std::string CoinbaseL2ShardManager::build_products_json(
    const std::vector<std::string>& product_ids) {
    size_t total = 2;
    for (const auto& id : product_ids) {
        total += id.size() + 3;
    }
    std::string out;
    out.reserve(total);
    out.push_back('[');
    for (size_t i = 0; i < product_ids.size(); ++i) {
        if (i) out.push_back(',');
        out.push_back('"');
        out.append(product_ids[i]);
        out.push_back('"');
    }
    out.push_back(']');
    return out;
}

std::string CoinbaseL2ShardManager::build_subscribe_message(
    const char* channel,
    const std::vector<std::string>& product_ids,
    bool include_jwt,
    std::string_view jwt) {
    const std::string_view jwt_sv = include_jwt ? jwt : std::string_view{};
    std::string ids_json = build_products_json(product_ids);
    std::string msg;
    msg.reserve(64 + ids_json.size() + (jwt_sv.empty() ? 0 : jwt_sv.size()));
    msg += R"({"type":"subscribe","product_ids":)";
    msg += ids_json;
    msg += R"(,"channel":")";
    msg += channel;
    msg += '"';
    if (!jwt_sv.empty()) {
        msg += R"(,"jwt":")";
        msg += jwt_sv;
        msg += '"';
    }
    msg += '}';
    return msg;
}

void CoinbaseL2ShardManager::mark_missing_products(
    const std::vector<std::string>& normalized_ids,
    const char* reason) {
    for (const auto& id : normalized_ids) {
        auto it = product_index_.find(id);
        if (it == product_index_.end()) continue;
        mark_missing_product(products_[it->second], reason);
    }
}

void CoinbaseL2ShardManager::mark_missing_product(NormalizedProduct& product,
                                                  const char* reason) {
    if (product.missing.exchange(1, std::memory_order_relaxed) != 0) {
        return;
    }
    for (const auto& req : product.requested_ids) {
        if (missing_set_.emplace(req, true).second) {
            missing_list_.push_back(req);
            missing_products_count_.fetch_add(1, std::memory_order_relaxed);
        }
    }
    fprintf(stderr,
            "[coinbase-l2] missing reason=%s normalized=%s\n",
            (reason && *reason) ? reason : "unknown",
            product.normalized_id.c_str());
}

void CoinbaseL2ShardManager::split_shard(const std::shared_ptr<Shard>& shard,
                                         std::string_view reason) {
    if (!shard || !shard->active.load(std::memory_order_relaxed)) {
        return;
    }
    if (shard->split_attempted || shard->product_ids.size() <= 1) {
        mark_missing_products(shard->product_ids, "too_many_streams");
        return;
    }
    shard->split_attempted = true;

    auto& state = adapter_->get_state();
    if (!state.loop) {
        fprintf(stderr, "[coinbase-l2] reshard failed: loop missing\n");
        mark_missing_products(shard->product_ids, "loop_missing");
        return;
    }

    size_t mid = shard->product_ids.size() / 2;
    std::vector<std::string> left(shard->product_ids.begin(),
                                  shard->product_ids.begin() + mid);
    std::vector<std::string> right(shard->product_ids.begin() + mid,
                                   shard->product_ids.end());

    auto make_shard = [&](std::vector<std::string>& ids) {
        auto new_shard = std::make_shared<Shard>();
        new_shard->id = next_shard_id_++;
        new_shard->product_ids = std::move(ids);
        new_shard->product_key = hash_product_ids(new_shard->product_ids);
        new_shard->split_attempted = true;

        auto weak = std::weak_ptr<Shard>(new_shard);
        new_shard->ws = std::make_shared<WsClientAsync>(
            *state.loop,
            state.ws_url,
            [this, weak](std::string_view msg) {
                if (auto s = weak.lock()) {
                    enqueue_message(*s, msg);
                }
            },
            [this, weak](std::string_view err) {
                if (auto s = weak.lock()) {
                    handle_shard_error(*s, err);
                }
            });
        new_shard->ws->set_venue_id(state.venue_id);
        new_shard->ws->set_ping_interval(state.ws_ping_sec);
        new_shard->ws->set_sub_delay_ms(0);
        new_shard->ws->set_on_connect([this, weak]() {
            if (auto s = weak.lock()) {
                notify_shard_connected(s);
                fprintf(stderr,
                        "[coinbase-l2] shard_connected id=%d products=%zu\n",
                        s->id, s->product_ids.size());
            }
        });

        return new_shard;
    };

    auto left_shard = make_shard(left);
    auto right_shard = make_shard(right);

    shard->active.store(false, std::memory_order_relaxed);
    shard->epoch.fetch_add(1, std::memory_order_relaxed);
    if (shard->ws) {
        shard->ws->stop();
    }

    {
        std::lock_guard<std::mutex> lock(shards_mtx_);
        shards_.push_back(left_shard);
        shards_.push_back(right_shard);
    }
    connect_queue_.push_back(left_shard);
    connect_queue_.push_back(right_shard);

    fprintf(stderr,
            "[coinbase-l2] reshard reason=%.*s old=%zu new_left=%zu new_right=%zu\n",
            (int)reason.size(), reason.data(),
            shard->product_ids.size(),
            left_shard->product_ids.size(),
            right_shard->product_ids.size());
}

bool CoinbaseL2ShardManager::is_too_many_streams_error(std::string_view msg) const {
    if (msg.empty()) return false;
    std::string lowered;
    lowered.reserve(msg.size());
    for (char c : msg) {
        lowered.push_back(static_cast<char>(std::tolower(static_cast<unsigned char>(c))));
    }
    if (lowered.find("too many") == std::string::npos) {
        return false;
    }
    if (lowered.find("level2") != std::string::npos ||
        lowered.find("l2") != std::string::npos ||
        lowered.find("stream") != std::string::npos) {
        return true;
    }
    return false;
}

}  // namespace adapter
