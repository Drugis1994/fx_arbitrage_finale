// connect_all_venues_test.cpp - Connect configured venues and print status for N seconds

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>
#include <thread>
#include <vector>

#include <curl/curl.h>

#include "apps/init/venue_supervisor.h"
#include "adapters/kraken/kraken_ws_input.h"
#include "config/config.h"
#include "config/params.h"
#include "core/venue/instrument_id_cache.h"
#include "runtime/runtime.h"
#include "tsc_timer.h"
#include "venue/venue_stream.h"

namespace {

using venue_supervisor::VenueSupervisor;
using venue_supervisor::VenueStatusSnapshot;
using venue_supervisor::VENUE_STATUS_BOOK_READY;
using venue_supervisor::VENUE_STATUS_CONNECTED;
using venue_supervisor::VENUE_STATUS_CONNECTING;
using venue_supervisor::VENUE_STATUS_DEGRADED;
using venue_supervisor::VENUE_STATUS_SUBSCRIBED;
using venue_supervisor::VENUE_STATUS_TOB_VALID;
using venue_supervisor::SeqMode;
using SupervisorConfig = venue_supervisor::VenueConfig;

struct VenueCtx {
    int id{0};
    std::string name;
    std::string start_ccy;
    venue_stream_t* stream{nullptr};
    std::vector<std::string> instruments;
    SupervisorConfig cfg{};
    bool use_depth{false};
    uint32_t channels{0};
    int depth_levels{params::buffers::DEPTH_LEVELS};
};

struct CallbackCtx {
    VenueSupervisor* supervisor{nullptr};
    std::atomic<uint64_t>* depth_msgs{nullptr};
    std::atomic<uint64_t>* depth_snaps{nullptr};
};

std::vector<std::string> uniq(const std::vector<std::string>& v) {
    std::vector<std::string> out = v;
    std::sort(out.begin(), out.end());
    out.erase(std::unique(out.begin(), out.end()), out.end());
    return out;
}

venue_stream_t* create_stream(const std::string& type, const venue_config_t* cfg) {
    if (type == "binance" || type == "binance_native") {
        return binance_stream_create(cfg);
    }
    if (type == "okx" || type == "okx_native") {
        return okx_stream_create(cfg);
    }
    if (type == "kraken" || type == "kraken_native") {
        return kraken_stream_create(cfg);
    }
    if (type == "coinbase" || type == "coinbase_native") {
        return coinbase_stream_create(cfg);
    }
    return nullptr;
}

venue_config_t build_venue_cfg(const VenueConfig& v) {
    venue_config_t cfg{};
    cfg.venue_id = v.id;
    cfg.rest_url = v.rest_url.empty() ? nullptr : v.rest_url.c_str();
    cfg.ws_url = v.ws_url.empty() ? nullptr : v.ws_url.c_str();
    cfg.api_key = v.api_key.empty() ? nullptr : v.api_key.c_str();
    cfg.api_secret = v.api_secret.empty() ? nullptr : v.api_secret.c_str();
    cfg.api_passphrase = v.api_passphrase.empty() ? nullptr : v.api_passphrase.c_str();
    cfg.ed25519_private_key = v.ed25519_private_key.empty() ? nullptr : v.ed25519_private_key.c_str();
    cfg.use_fix = v.use_fix ? 1 : 0;
    cfg.ws_ping_interval_sec = v.ws_ping_interval_sec;
    cfg.reconnect_delay_ms = params::apps::RECONNECT_DELAY_MS;
    cfg.max_reconnect_attempts = params::apps::RECONNECT_MAX_ATTEMPTS;
    cfg.depth_levels = params::buffers::DEPTH_LEVELS;
    if (v.name == "kraken") {
        cfg.depth_levels = params::venues::kraken::DEPTH_THRESHOLD_25;
    }
    cfg.rate_limit_per_sec = v.rest_rate_per_sec;
    cfg.rate_limit_burst = v.rest_burst;
    cfg.shared_ioc = nullptr;
    return cfg;
}

bool register_venues_with_runtime(const std::vector<VenueCtx>& venues, runtime_ctx* ctx) {
    if (!ctx) return false;
    bool all_ok = true;
    for (const auto& v : venues) {
        if (v.start_ccy.empty()) {
            fprintf(stderr, "connect_all: missing start_ccy for %s\n", v.name.c_str());
            all_ok = false;
            continue;
        }
        std::vector<const char*> syms;
        syms.reserve(v.instruments.size());
        for (const auto& s : v.instruments) syms.push_back(s.c_str());
        if (!runtime_register_venue_with_start(ctx, v.id, v.start_ccy.c_str(),
                                               syms.data(), static_cast<int>(syms.size()))) {
            fprintf(stderr, "connect_all: runtime_register_venue_with_start failed for %s\n",
                    v.name.c_str());
            all_ok = false;
        }
    }
    return all_ok;
}

void handle_quote(const venue_quote_t* quote, void* user) {
    if (!quote || !user) return;
    auto* ctx = static_cast<CallbackCtx*>(user);
    ctx->supervisor->on_quote(*quote);
}

void handle_depth(const venue_depth_t* depth, void* user) {
    if (!depth || !user) return;
    auto* ctx = static_cast<CallbackCtx*>(user);
    ctx->supervisor->on_depth(*depth);
    if (depth->venue_id >= 0 && depth->venue_id < params::apps::MAX_VENUE_STATS) {
        ctx->depth_msgs[depth->venue_id].fetch_add(1, std::memory_order_relaxed);
        if (depth->is_snapshot) {
            ctx->depth_snaps[depth->venue_id].fetch_add(1, std::memory_order_relaxed);
        }
    }
}

void handle_error(int venue_id, const char* /*msg*/, void* user) {
    if (!user) return;
    auto* ctx = static_cast<CallbackCtx*>(user);
    ctx->supervisor->on_error(venue_id);
}

void handle_status(int venue_id, venue_conn_status_t status, void* user) {
    if (!user) return;
    auto* ctx = static_cast<CallbackCtx*>(user);
    ctx->supervisor->on_status(venue_id, status);
}

const char* flag(bool v) {
    return v ? "Y" : "N";
}

const char* seq_mode_str(SeqMode mode) {
    switch (mode) {
        case SeqMode::None: return "none";
        case SeqMode::Monotonic: return "monotonic";
        case SeqMode::StrictIncrement: return "strict";
        case SeqMode::Range: return "range";
    }
    return "unknown";
}

std::string channel_names_for(const VenueCtx& v) {
    std::string out;
    auto add = [&](const std::string& s) {
        if (!out.empty()) out += ",";
        out += s;
    };

    if (v.name == "binance") {
        if (v.channels & CHANNEL_QUOTES) add("bookTicker");
        if (v.channels & CHANNEL_DEPTH) {
            char buf[32];
            std::snprintf(buf, sizeof(buf), "depth@%dms", params::venues::binance::DEPTH_UPDATE_MS);
            add(buf);
        }
    } else if (v.name == "okx") {
        if (v.channels & CHANNEL_QUOTES) add("bbo-tbt");
        if (v.channels & CHANNEL_DEPTH) add("books5");
    } else if (v.name == "kraken") {
        if (v.channels & CHANNEL_QUOTES) add("ticker");
        if (v.channels & CHANNEL_DEPTH) {
            std::string depth = "book(depth=" + std::to_string(v.depth_levels) + ")";
            add(depth);
        }
    } else if (v.name == "coinbase") {
        if (v.channels & CHANNEL_QUOTES) add("ticker");
        if (v.channels & CHANNEL_DEPTH) add("level2");
        add("heartbeats");
    } else {
        if (v.channels & CHANNEL_QUOTES) add("quotes");
        if (v.channels & CHANNEL_DEPTH) add("depth");
        if (v.channels & CHANNEL_TRADES) add("trades");
    }

    if (out.empty()) out = "none";
    return out;
}

void print_summary(const std::vector<VenueCtx>& venues,
                   VenueSupervisor& supervisor,
                   const std::atomic<uint64_t>* depth_msgs,
                   const std::atomic<uint64_t>* depth_snaps,
                   double elapsed_sec) {
    printf("\n=== Connect-All Summary (%.1fs) ===\n", elapsed_sec);
    printf("ready_mask=0x%llx connected_mask=0x%llx registered_mask=0x%llx all_connected=%s\n",
           (unsigned long long)supervisor.ready_mask(),
           (unsigned long long)supervisor.connected_mask(),
           (unsigned long long)supervisor.registered_mask(),
           supervisor.all_connected() ? "Y" : "N");
    for (const auto& v : venues) {
        VenueStatusSnapshot snap{};
        if (!supervisor.snapshot(v.id, &snap)) {
            printf("%s (id=%d): no snapshot\n", v.name.c_str(), v.id);
            continue;
        }
        uint64_t depth_count = 0;
        uint64_t snap_count = 0;
        if (depth_msgs && depth_snaps &&
            v.id >= 0 && v.id < params::apps::MAX_VENUE_STATS) {
            depth_count = depth_msgs[v.id].load(std::memory_order_relaxed);
            snap_count = depth_snaps[v.id].load(std::memory_order_relaxed);
        }
        uint64_t resync_count = 0;
        uint64_t checksum_ok = 0;
        uint64_t checksum_fail = 0;
        uint64_t checksum_seen = 0;
        uint32_t trunc_depth = 0;
        if (v.name == "kraken") {
            resync_count = adapter::KrakenWsIn::resync_count();
            checksum_ok = adapter::KrakenWsIn::checksum_ok();
            checksum_fail = adapter::KrakenWsIn::checksum_fail();
            checksum_seen = adapter::KrakenWsIn::checksum_seen();
            trunc_depth = adapter::KrakenWsIn::truncation_depth();
        }
        double msgs_per_sec = (elapsed_sec > 0.0)
            ? static_cast<double>(snap.msg_count) / elapsed_sec
            : 0.0;
        bool connecting = (snap.flags & VENUE_STATUS_CONNECTING) != 0;
        bool connected = (snap.flags & VENUE_STATUS_CONNECTED) != 0;
        bool subscribed = (snap.flags & VENUE_STATUS_SUBSCRIBED) != 0;
        bool tob_valid = (snap.flags & VENUE_STATUS_TOB_VALID) != 0;
        bool book_ready = (snap.flags & VENUE_STATUS_BOOK_READY) != 0;
        bool degraded = (snap.flags & VENUE_STATUS_DEGRADED) != 0;

        const char* book_source = (v.use_depth && depth_count > 0) ? "L2" : "TOB-only";
        std::string channels = channel_names_for(v);

        printf("%s (id=%d): msgs/s=%.1f reconnects=%llu tob=%llu "
               "TOB=%s BOOK=%s SUB=%s CONN=%s CONNCT=%s DEG=%s seq=%s depth_cfg=%s "
               "last_seq=%llu gaps=%llu depth_msgs=%llu depth_snaps=%llu book_source=%s channels=%s "
               "kraken_resync=%llu kraken_checksum_ok=%llu kraken_checksum_fail=%llu kraken_checksum_seen=%llu trunc_depth=%u\n",
               v.name.c_str(), v.id,
               msgs_per_sec,
               (unsigned long long)snap.reconnects,
               (unsigned long long)snap.tob_updates,
               flag(tob_valid), flag(book_ready), flag(subscribed),
               flag(connected), flag(connecting), flag(degraded),
               seq_mode_str(v.cfg.seq_mode),
               flag(v.cfg.depth_track),
               (unsigned long long)snap.last_seq,
               (unsigned long long)snap.gaps,
               (unsigned long long)depth_count,
               (unsigned long long)snap_count,
               book_source,
               channels.c_str(),
               (unsigned long long)resync_count,
               (unsigned long long)checksum_ok,
               (unsigned long long)checksum_fail,
               (unsigned long long)checksum_seen,
               trunc_depth);
    }
}

}  // namespace

int main(int argc, char* argv[]) {
    const char* cfg_path = (argc > 1) ? argv[1] : std::getenv("CONFIG_PATH");
    int duration_sec = (argc > 2) ? std::atoi(argv[2]) : 60;
    const char* filter_arg = (argc > 3) ? argv[3] : nullptr;
    if (duration_sec <= 0) duration_sec = 60;

    load_dotenv_env();
    AppConfig cfg;
    if (load_config(cfg, cfg_path) != 0) {
        fprintf(stderr, "connect_all: load_config failed\n");
        return 1;
    }
    if (cfg.venues.empty()) {
        fprintf(stderr, "connect_all: no venues in config\n");
        return 1;
    }

    venue::instrument_id_cache_init();
    tsc_init();
    curl_global_init(CURL_GLOBAL_ALL);

    std::string venue_filter;
    if (filter_arg && *filter_arg) {
        if (std::strcmp(filter_arg, "binance-only") == 0 ||
            std::strcmp(filter_arg, "binance_only") == 0) {
            venue_filter = "binance";
        } else {
            venue_filter = filter_arg;
        }
        fprintf(stderr, "connect_all: filtering to venue=%s\n", venue_filter.c_str());
    }

    std::vector<VenueCtx> venues;
    venues.reserve(cfg.venues.size());
    for (const auto& v : cfg.venues) {
        if (!venue_filter.empty() && v.name != venue_filter) {
            continue;
        }
        venue_config_t vcfg = build_venue_cfg(v);
        venue_stream_t* stream = create_stream(v.type, &vcfg);
        if (!stream) {
            fprintf(stderr, "connect_all: unknown adapter type %s for venue %s\n",
                    v.type.c_str(), v.name.c_str());
            continue;
        }

        VenueCtx vctx;
        vctx.id = v.id;
        vctx.name = v.name;
        vctx.start_ccy = !v.start_ccy.empty() ? v.start_ccy : cfg.start_ccy;
        vctx.stream = stream;
        vctx.cfg = VenueSupervisor::config_for(v.name);
        vctx.use_depth = v.use_depth;
        vctx.channels = CHANNEL_QUOTES | (v.use_depth ? CHANNEL_DEPTH : 0);
        vctx.depth_levels = vcfg.depth_levels;
        if (!v.use_depth) {
            vctx.cfg.depth_track = false;
        }
        if (v.instruments_explicit) {
            vctx.instruments = uniq(v.instruments);
        } else {
            vctx.instruments = uniq(cfg.instruments);
        }
        if (vctx.instruments.empty()) {
            fprintf(stderr, "connect_all: no instruments for venue %s\n", v.name.c_str());
            stream->destroy(stream);
            continue;
        }
        if (vctx.start_ccy.empty()) {
            fprintf(stderr, "connect_all: missing start_ccy for venue %s\n", v.name.c_str());
            stream->destroy(stream);
            continue;
        }
        venues.push_back(std::move(vctx));
    }

    if (venues.empty()) {
        fprintf(stderr, "connect_all: no venues initialized\n");
        curl_global_cleanup();
        return 1;
    }

    std::vector<const char*> instr_ptrs;
    instr_ptrs.reserve(cfg.instruments.size());
    for (auto& s : cfg.instruments) instr_ptrs.push_back(s.c_str());

    const char* start_ccy = !cfg.start_ccy.empty() ? cfg.start_ccy.c_str()
                                                   : venues[0].start_ccy.c_str();
    runtime_ctx* ctx = runtime_create(instr_ptrs.data(), static_cast<int>(instr_ptrs.size()), start_ccy);
    if (!ctx) {
        fprintf(stderr, "connect_all: runtime_create failed\n");
        for (auto& v : venues) v.stream->destroy(v.stream);
        curl_global_cleanup();
        return 1;
    }

    if (!register_venues_with_runtime(venues, ctx)) {
        fprintf(stderr, "connect_all: runtime venue registration failed\n");
        for (auto& v : venues) v.stream->destroy(v.stream);
        runtime_destroy(ctx);
        curl_global_cleanup();
        return 1;
    }
    runtime_seal_venues(ctx);

    VenueSupervisor supervisor;
    std::array<std::atomic<uint64_t>, params::apps::MAX_VENUE_STATS> depth_msgs{};
    std::array<std::atomic<uint64_t>, params::apps::MAX_VENUE_STATS> depth_snaps{};
    for (auto& v : depth_msgs) v.store(0, std::memory_order_relaxed);
    for (auto& v : depth_snaps) v.store(0, std::memory_order_relaxed);
    CallbackCtx cb_ctx{&supervisor, depth_msgs.data(), depth_snaps.data()};

    for (const auto& v : venues) {
        if (!supervisor.register_venue(v.id, v.name, v.cfg)) {
            fprintf(stderr, "connect_all: supervisor register failed for %s (id=%d)\n",
                    v.name.c_str(), v.id);
        }
    }

    for (auto& v : venues) {
        v.stream->attach_on_quote(v.stream, handle_quote, &cb_ctx);
        v.stream->attach_on_depth(v.stream, handle_depth, &cb_ctx);
        v.stream->attach_on_error(v.stream, handle_error, &cb_ctx);
        v.stream->attach_on_status(v.stream, handle_status, &cb_ctx);
    }

    fprintf(stderr, "connect_all: preloading venue metadata\n");
    for (auto& v : venues) {
        std::vector<const char*> syms;
        syms.reserve(v.instruments.size());
        for (const auto& s : v.instruments) syms.push_back(s.c_str());
        v.stream->preload_metadata(v.stream, syms.data(), syms.size());
    }

    fprintf(stderr, "connect_all: connecting %zu venues for %ds\n",
            venues.size(), duration_sec);
    for (auto& v : venues) {
        std::vector<const char*> syms;
        syms.reserve(v.instruments.size());
        for (const auto& s : v.instruments) syms.push_back(s.c_str());
        v.stream->set_runtime_ctx(v.stream, ctx);
        v.stream->connect(v.stream, syms.data(), syms.size(), v.channels);
    }

    auto start = std::chrono::steady_clock::now();
    std::this_thread::sleep_for(std::chrono::seconds(duration_sec));
    auto end = std::chrono::steady_clock::now();
    double elapsed_sec = std::chrono::duration<double>(end - start).count();

    print_summary(venues, supervisor, depth_msgs.data(), depth_snaps.data(), elapsed_sec);
    if (!venue_filter.empty()) {
        for (const auto& v : venues) {
            VenueStatusSnapshot snap{};
            if (!supervisor.snapshot(v.id, &snap)) continue;
            bool subscribed = (snap.flags & VENUE_STATUS_SUBSCRIBED) != 0;
            bool received_any = snap.msg_count > 0;
            printf("%s: received_any=%s SUB=%s msgs=%llu\n",
                   v.name.c_str(),
                   flag(received_any),
                   flag(subscribed),
                   (unsigned long long)snap.msg_count);
        }
    }

    for (auto& v : venues) {
        v.stream->disconnect(v.stream);
        v.stream->destroy(v.stream);
    }
    runtime_stop(ctx);
    runtime_destroy(ctx);
    curl_global_cleanup();
    return 0;
}
