// kraken_adapter.cpp - Kraken adapter implementation
// Refactored using BaseAdapter CRTP
// Split files: kraken_book_snapshot.cpp, kraken_rest_orders.cpp,
//              kraken_exchange_info.cpp, kraken_async_orders.cpp

#include "kraken_adapter.h"
#include "base_adapter_impl.h"
#include "utils/logger.h"
#include "core/config/params.h"
#include "./kraken_ws_input.h"
#include "./kraken_ws_utils.h"
#include "../../Usocket Adapters/kraken/kraken_ws_client_usocket.h"
#include "kraken_constants.h"
#include <nlohmann/json.hpp>
#include <algorithm>
#include <cstdlib>
#include <limits>
#include <type_traits>

using json = nlohmann::json;

namespace {
bool env_flag(const char* key) {
    const char* val = std::getenv(key);
    if (!val || !*val) return false;
    switch (val[0]) {
        case '1':
        case 'y':
        case 'Y':
        case 't':
        case 'T':
            return true;
        default:
            return false;
    }
}

int env_int(const char* key, int fallback) {
    const char* val = std::getenv(key);
    if (!val || !*val) return fallback;
    char* end = nullptr;
    long parsed = std::strtol(val, &end, 10);
    if (end == val) return fallback;
    if (parsed <= 0) return fallback;
    if (parsed > std::numeric_limits<int>::max()) return fallback;
    return static_cast<int>(parsed);
}
} // namespace

namespace adapter {

// =============================================================================
// C Interface Trampolines
// =============================================================================
DEFINE_ADAPTER_TRAMPOLINES(KrakenAdapter, kraken)

// =============================================================================
// Extra State Initialization
// =============================================================================

void KrakenAdapter::init_extra_state(const venue_config_t* cfg) {
    // Kraken only supports specific depth levels: 10, 25, 100, 500, 1000
    int requested = cfg->depth_levels > 0 ? cfg->depth_levels : params::venues::kraken::DEPTH_LEVELS;

    // Map to smallest supported depth >= requested (bandwidth-friendly ceil)
    if (requested <= params::venues::kraken::DEPTH_THRESHOLD_10) {
        depth_levels_ = params::venues::kraken::DEPTH_THRESHOLD_10;
    } else if (requested <= params::venues::kraken::DEPTH_THRESHOLD_25) {
        depth_levels_ = params::venues::kraken::DEPTH_THRESHOLD_25;
    } else if (requested <= params::venues::kraken::DEPTH_THRESHOLD_100) {
        depth_levels_ = params::venues::kraken::DEPTH_THRESHOLD_100;
    } else if (requested <= params::venues::kraken::DEPTH_THRESHOLD_500) {
        depth_levels_ = params::venues::kraken::DEPTH_THRESHOLD_500;
    } else {
        depth_levels_ = params::venues::kraken::DEPTH_MAX;
    }

    if (depth_levels_ != requested) {
        log_event("kraken", "depth_adjusted", "requested=%d using=%d", requested, depth_levels_);
    }

    ws_reconcile_cancel_all_ = env_flag("KRAKEN_WS_RECONCILE_CANCEL_ALL");
    ws_reconcile_timeout_ms_ = env_int("KRAKEN_WS_RECONCILE_TIMEOUT_MS",
                                       ws_reconcile_timeout_ms_);
    ws_reconcile_cancel_after_sec_ = env_int("KRAKEN_WS_RECONCILE_CANCEL_AFTER_SEC",
                                             ws_reconcile_cancel_after_sec_);
    ws_reconcile_fallback_rest_ = env_flag("KRAKEN_WS_RECONCILE_FALLBACK_REST");
    if (ws_reconcile_cancel_all_) {
        log_event("kraken", "ws_reconcile_cancel_all", "enabled");
    }
    if (ws_reconcile_cancel_after_sec_ > 0) {
        log_event("kraken", "ws_reconcile_cancel_after",
                  "enabled timeout=%ds", ws_reconcile_cancel_after_sec_);
    }
    if (ws_reconcile_fallback_rest_) {
        log_warn("kraken", "ws_reconcile_fallback_rest", "enabled");
    }
}

void KrakenAdapter::configure_ws_client(WsClientAsync& client) {
    // Kraken docs recommend 500-1000ms between subscriptions to avoid rate limiting.
    // 200ms was too aggressive and could cause 429 errors or dropped subscriptions.
    client.set_sub_delay_ms(params::network::KRAKEN_SUB_DELAY_MS);

    // Keepalive: Kraken closes idle connections ~1 min; use app-level ping.
    std::string ws_url = state_.ws_url.empty()
        ? AdapterTraits<KrakenAdapter>::default_ws_url
        : state_.ws_url;
    client.set_app_ping_payload(std::string(kraken_ws_ping_payload(kraken_ws_version(ws_url))));
}

int KrakenAdapter::connect_impl(const char** symbols, size_t n_symbols, int channels) {
    if (state_.running.load()) return -1;

    std::vector<std::string> sym_list;
    sym_list.reserve(n_symbols);
    for (size_t i = 0; i < n_symbols; ++i) {
        sym_list.push_back(symbols[i]);
    }

    if (!state_.metadata_preloaded.load(std::memory_order_acquire)) {
        log_warn("kraken", "connect", "preload_metadata must be called before connect");
        return -1;
    }

    {
        std::lock_guard<std::mutex> lock(state_.sub_mtx);
        state_.subscribed_symbols.clear();
        state_.preallocate_books(n_symbols);

        // Determine WS version to use correct symbol format
        std::string ws_url = state_.ws_url.empty()
            ? AdapterTraits<KrakenAdapter>::default_ws_url
            : state_.ws_url;
        const auto ws_version = kraken_ws_version(ws_url);
        // WS v2 uses slash format (XBT/USD), v1 uses concatenated (XBTUSD)
        const bool use_ws_format = (ws_version == KrakenWsVersion::V2);

        for (size_t i = 0; i < n_symbols; ++i) {
            std::string canonical = sym_to_canonical(symbols[i]);
            // Use WS format for cache key since that's what Kraken WS sends back
            std::string venue_sym = use_ws_format
                ? sym_to_venue(canonical, VENUE_KRAKEN_WS)
                : symbol_to_venue(canonical);
            state_.subscribed_symbols.insert(symbols[i]);
            if (i == 0) {
                log_warn("kraken", "cache_format",
                         "use_ws_format=%d canonical=%s venue_sym=%s",
                         use_ws_format ? 1 : 0, canonical.c_str(), venue_sym.c_str());
            }

            int16_t i0 = -1, j0 = -1;
            int8_t resolved = 0;
            if (state_.runtime_ctx_ptr) {
                resolved_pair_t rp;
                if (runtime_resolve_pair(state_.runtime_ctx_ptr, canonical.c_str(), &rp)) {
                    i0 = static_cast<int16_t>(rp.i0);
                    j0 = static_cast<int16_t>(rp.j0);
                    resolved = 1;
                }
            }

            int cache_idx = state_.sym_cache.add(canonical, venue_sym, static_cast<int32_t>(i),
                                                 state_.venue_id, i0, j0, resolved);
            if (cache_idx < 0) {
                log_warn("kraken", "sym_cache_full", "capacity=%zu symbol=%s",
                         state_.sym_cache.capacity(), canonical.c_str());
            } else {
                state_.link_book_to_symbol(static_cast<int32_t>(i), venue_sym);
                log_event("kraken", "cache_add", "%s -> %s (id=%d, i0=%d, j0=%d, resolved=%d)",
                          canonical.c_str(), venue_sym.c_str(), static_cast<int>(i),
                          i0, j0, resolved);
            }
        }
        state_.subscribed_channels = channels;
    }

    std::string ws_url = build_ws_url(sym_list, channels);
    log_warn("kraken", "connect_impl", "n_symbols=%zu channels=0x%x", n_symbols, channels);
    std::string sub_payload = build_subscribe_payload(sym_list, channels);

    set_status(VENUE_CONNECTING);

    if (!state_.ioc) {
        using IoContext = std::remove_pointer_t<decltype(state_.ioc)>;
        state_.ioc = new IoContext();
        state_.owns_ioc = true;
        state_.ioc_work = std::make_unique<CommonState::work_guard_t>(
            state_.ioc->get_executor());
    }
    if (state_.order_bus_id >= 0 && state_.ioc) {
        order_bus::set_publish_router(state_.order_bus_id,
                                      &BaseAdapter<KrakenAdapter>::publish_on_ioc,
                                      state_.ioc);
    }

    if (ws_public_) {
        ws_public_->close();
        ws_public_->stop();
        ws_public_.reset();
    }

    ws_public_ = std::make_shared<KrakenWsClientUsocket>();
    ws_public_->set_venue_id(state_.venue_id);
    ws_public_->set_ping_interval_ms(state_.ws_ping_sec * 1000);
    ws_public_->set_sub_delay_ms(params::network::KRAKEN_SUB_DELAY_MS);
    ws_public_->set_max_retries(params::venues::kraken::WS_API_MAX_RETRIES);
    ws_public_->set_app_ping_payload(std::string(kraken_ws_ping_payload(kraken_ws_version(ws_url))));

    log_warn("kraken", "sub_payload_parse", "len=%zu empty=%d",
             sub_payload.size(), sub_payload.empty() ? 1 : 0);
    if (!sub_payload.empty()) {
        size_t start = 0;
        size_t end = sub_payload.find('\n');
        bool first = true;
        int count = 0;
        while (end != std::string::npos) {
            std::string msg = sub_payload.substr(start, end - start);
            if (!msg.empty()) {
                if (first) {
                    ws_public_->set_write_payload(msg);
                    first = false;
                } else {
                    ws_public_->add_write_payload(msg);
                }
                ++count;
            }
            start = end + 1;
            end = sub_payload.find('\n', start);
        }
        std::string remaining = sub_payload.substr(start);
        if (!remaining.empty()) {
            if (first) {
                ws_public_->set_write_payload(remaining);
            } else {
                ws_public_->add_write_payload(remaining);
            }
            ++count;
        }
        log_warn("kraken", "sub_payload_added", "count=%d", count);
    }

    state_.running.store(true);
    state_.ws_connected.store(false, std::memory_order_relaxed);

    log_warn("kraken", "ws_public_connect", "url=%s", ws_url.c_str());
    if (!ws_public_->connect(
            ws_url,
            [this]() {
                log_warn("kraken", "ws_public_handshake_done", "sending subscriptions");
                handle_ws_connected();
            },
            [this](std::string_view msg) { handle_ws_message(msg); },
            [this](int code) {
                if (state_.running.load(std::memory_order_relaxed)) {
                    char buf[64];
                    snprintf(buf, sizeof(buf), "ws_closed code=%d", code);
                    handle_ws_error(buf);
                }
            },
            [this](std::string_view err) { handle_ws_error(err); })) {
        state_.running.store(false, std::memory_order_relaxed);
        set_status(VENUE_DISCONNECTED);
        return -1;
    }

    set_status(VENUE_CONNECTED);

    if (state_.owns_ioc) {
        const int num_threads = params::adapters::IO_THREAD_COUNT;
        for (int i = 0; i < num_threads; ++i) {
            state_.io_threads.emplace_back([this, i]() {
                if (state_.io_thread_core >= 0) {
                    pin_to_core(state_.io_thread_core + i);
                }
                try {
                    state_.ioc->run();
                } catch (const std::exception &e) {
                    log_event("kraken", "io_error", "%s", e.what());
                }
            });
        }
    }

    return 0;
}

void KrakenAdapter::disconnect_impl() {
    on_disconnect();
    stop_rest_async_worker();

    if (ws_public_) {
        ws_public_->close();
        ws_public_->stop();
        if (state_.ioc) {
            state_.ioc->poll();
        }
        ws_public_.reset();
    }

    {
        std::lock_guard<std::mutex> lock(state_.resync_mtx);
        if (state_.resync_thread.joinable()) {
            state_.resync_thread.join();
        }
    }
    state_.resync_in_progress.store(false, std::memory_order_relaxed);
    state_.ws_connected.store(false, std::memory_order_relaxed);

    if (state_.order_bus_id >= 0) {
        order_bus::set_publish_router(state_.order_bus_id, nullptr, nullptr);
    }
    if (state_.owns_ioc) {
        state_.ioc_work.reset();
        if (state_.ioc) {
            state_.ioc->stop();
        }
        for (auto &t : state_.io_threads) {
            if (t.joinable()) t.join();
        }
        state_.io_threads.clear();
        delete state_.ioc;
    }
    state_.ioc = nullptr;
    state_.running.store(false);
    set_status(VENUE_DISCONNECTED);
}

void KrakenAdapter::request_book_resync(const char* reason, const char* symbol) {
    constexpr uint64_t kMinIntervalNs = params::timing::MD_RESYNC_THROTTLE_NS;
    uint64_t now = mono_ns_fast();
    uint64_t last = state_.last_md_resync_ns.load(std::memory_order_relaxed);
    if (now - last < kMinIntervalNs) {
        return;
    }
    if (!state_.last_md_resync_ns.compare_exchange_strong(
            last, now, std::memory_order_relaxed, std::memory_order_relaxed)) {
        return;
    }

    const char* sym = (symbol && *symbol) ? symbol : "*";
    const char* why = (reason && *reason) ? reason : "unknown";
    log_warn("kraken", "book_resync", "reason=%s symbol=%s", why, sym);

    {
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        if (symbol && *symbol) {
            auto it = state_.books.find(symbol);
            if (it != state_.books.end() && it->second) {
                it->second->clear();
            }
        } else {
            for (auto& kv : state_.books) {
                if (kv.second) {
                    kv.second->clear();
                }
            }
        }
    }

    if (ws_public_) {
        ws_public_->request_reconnect();
    }
}

// =============================================================================
// Symbol Handling & Subscribe Payload
// =============================================================================

std::string KrakenAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    const std::string ws_url = state_.ws_url.empty()
        ? AdapterTraits<KrakenAdapter>::default_ws_url
        : state_.ws_url;
    const auto ws_version = kraken_ws_version(ws_url);

    // WS v2 uses slash format (XBT/USD), v1 uses concatenated (XBTUSD)
    std::vector<std::string> kr_syms;
    for (const auto& sym : symbols) {
        if (ws_version == KrakenWsVersion::V2) {
            kr_syms.push_back(sym_to_venue(sym, VENUE_KRAKEN_WS));
        } else {
            kr_syms.push_back(symbol_to_venue(sym));
        }
    }
    if (!kr_syms.empty()) {
        log_warn("kraken", "subscribe_symbols",
                 "ws_version=%d sample=%s total=%zu",
                 static_cast<int>(ws_version), kr_syms[0].c_str(), kr_syms.size());
    }

    std::vector<std::string> messages;
    const size_t kMaxPairsPerMsg = params::buffers::KRAKEN_BATCH_SIZE;

    auto enqueue_v1_batches = [&](const char* name, bool include_depth) {
        for (size_t i = 0; i < kr_syms.size(); i += kMaxPairsPerMsg) {
            size_t end = std::min(i + kMaxPairsPerMsg, kr_syms.size());
            std::vector<std::string> batch(kr_syms.begin() + i, kr_syms.begin() + end);
            json sub;
            sub["event"] = kraken::kWsMethodSubscribe;
            sub["pair"] = batch;
            sub["subscription"] = {{"name", name}};
            if (include_depth) {
                sub["subscription"]["depth"] = depth_levels_;
            }
            messages.push_back(sub.dump());
        }
    };

    auto enqueue_v2_batches = [&](const char* channel, bool include_depth, bool include_snapshot,
                                  const char* event_trigger) {
        for (size_t i = 0; i < kr_syms.size(); i += kMaxPairsPerMsg) {
            size_t end = std::min(i + kMaxPairsPerMsg, kr_syms.size());
            std::vector<std::string> batch(kr_syms.begin() + i, kr_syms.begin() + end);
            json sub;
            sub[kraken::kJsonFieldMethod] = kraken::kWsMethodSubscribe;
            sub[kraken::kJsonFieldParams][kraken::kJsonFieldChannel] = channel;
            sub[kraken::kJsonFieldParams][kraken::kJsonFieldSymbol] = batch;
            if (include_depth) {
                sub[kraken::kJsonFieldParams][kraken::kJsonFieldDepth] = depth_levels_;
            }
            if (include_snapshot) {
                sub[kraken::kJsonFieldParams][kraken::kJsonFieldSnapshot] = true;
            }
            if (event_trigger) {
                sub[kraken::kJsonFieldParams][kraken::kJsonFieldEventTrigger] = event_trigger;
            }
            messages.push_back(sub.dump());
        }
    };

    if (ws_version == KrakenWsVersion::V2) {
        // v2: ticker with event_trigger=bbo for BBO, book for depth, trade for prints
        if (channels & CHANNEL_QUOTES) {
            enqueue_v2_batches(kraken::kWsChannelTicker, false, true, "bbo");
        }
        if (channels & CHANNEL_DEPTH) {
            enqueue_v2_batches(kraken::kWsChannelBook, true, true, nullptr);
        }
        if (channels & CHANNEL_TRADES) {
            enqueue_v2_batches(kraken::kWsChannelTrades, false, true, nullptr);
        }
    } else {
        // v1: spread for BBO, book for depth, trade for prints
        if (channels & CHANNEL_QUOTES) {
            enqueue_v1_batches(kraken::kWsChannelSpread, false);
        }
        if (channels & CHANNEL_DEPTH) {
            enqueue_v1_batches(kraken::kWsChannelBook, true);
        }
        if (channels & CHANNEL_TRADES) {
            enqueue_v1_batches(kraken::kWsChannelTrade, false);
        }
    }

    if (messages.empty()) return "";

    // Log first subscription for debugging
    if (!messages.empty()) {
        log_warn("kraken", "subscribe_payload", "first=%s total=%zu",
                 messages[0].substr(0, 200).c_str(), messages.size());
    }

    // Return newline-separated messages (one JSON per WS frame in BaseAdapter)
    std::string result;
    for (size_t i = 0; i < messages.size(); ++i) {
        if (i > 0) result += '\n';
        result += messages[i];
    }
    return result;
}

// =============================================================================
// WebSocket Message Handler
// =============================================================================

void KrakenAdapter::handle_ws_message(std::string_view msg) {
    KrakenWsIn::handle_message(*this, msg);
}

} // namespace adapter

// =============================================================================
// C Factory Function
// =============================================================================

venue_stream_t* kraken_stream_create(const venue_config_t* cfg) {
    using namespace adapter;

    auto* stream = create_adapter_stream<KrakenAdapter>(cfg, "kraken");
    WIRE_ADAPTER_INTERFACE(stream, KrakenAdapter, kraken);

    // Initialize WS API if credentials present
    auto* adapter = static_cast<KrakenAdapter*>(stream->state);
    adapter->init_ws_order_api();

    return stream;
}
