// binance_book_snapshot.cpp - Order book snapshot fetching
// Split from binance_adapter.cpp for modularity

#include "binance_adapter.h"
#include "http/http_client.h"
#include "parsing/fast_parser.h"
#include "http/http_helpers.h"
#include "parsing/simdjson_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "core/utils/thread_utils.h"

using namespace simdjson;

namespace adapter {

size_t BinanceAdapter::depth_snapshot_limit() const {
    size_t limit = state_.depth_levels > 0
                       ? static_cast<size_t>(state_.depth_levels)
                       : params::venues::binance::DEPTH_SNAPSHOT_DEFAULT;
    for (size_t i = 0; i < params::venues::binance::DEPTH_SNAPSHOT_LIMIT_COUNT; ++i) {
        if (limit == params::venues::binance::DEPTH_SNAPSHOT_LIMITS[i]) {
            return limit;
        }
    }
    return params::venues::binance::DEPTH_SNAPSHOT_DEFAULT;
}

void BinanceAdapter::fetch_book_snapshot(const std::string& bn_sym) {
    if (bn_sym.empty()) return;
    if (!rest_allow()) return;
    sleep_backoff();

    size_t limit = depth_snapshot_limit();
    std::string url = state_.rest_url + "/api/v3/depth?symbol=" + bn_sym +
                      "&limit=" + std::to_string(limit);

    HttpResponse resp;
    int ret = http_get(url.c_str(), {}, resp);
    if (!http_helpers::check_http_result(ret, resp, params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        return;
    }
    decay_backoff();

    // Parse with simdjson DOM
    auto& parser = fast_json::get_dom_parser();
    padded_string padded(resp.body);
    dom::element doc;
    if (parser.parse(padded).get(doc)) {
        log_event("binance", "depth_snapshot_parse_error", "JSON parse failed");
        return;
    }

    uint64_t last_id = 0;
    if (doc["lastUpdateId"].get_uint64().get(last_id)) return;

    dom::array bids_arr, asks_arr;
    if (doc["bids"].get_array().get(bids_arr)) return;
    if (doc["asks"].get_array().get(asks_arr)) return;

    // Parse snapshot levels (apply on IO thread to preserve single-writer book updates)
    struct PxLevel {
        double price;
        double qty;
    };
    std::vector<PxLevel> bids;
    std::vector<PxLevel> asks;
    bids.reserve(bids_arr.size());
    asks.reserve(asks_arr.size());

    for (dom::element lvl : bids_arr) {
        dom::array lvl_arr;
        if (lvl.get_array().get(lvl_arr) || lvl_arr.size() < 2) continue;
        double px = 0.0, qty = 0.0;
        std::string_view px_sv, qty_sv;
        if (!lvl_arr.at(0).get_string().get(px_sv)) fast_parse::parse_double(px_sv, px);
        if (!lvl_arr.at(1).get_string().get(qty_sv)) fast_parse::parse_double(qty_sv, qty);
        if (qty > 0.0) {
            bids.push_back(PxLevel{px, qty});
        }
    }

    for (dom::element lvl : asks_arr) {
        dom::array lvl_arr;
        if (lvl.get_array().get(lvl_arr) || lvl_arr.size() < 2) continue;
        double px = 0.0, qty = 0.0;
        std::string_view px_sv, qty_sv;
        if (!lvl_arr.at(0).get_string().get(px_sv)) fast_parse::parse_double(px_sv, px);
        if (!lvl_arr.at(1).get_string().get(qty_sv)) fast_parse::parse_double(qty_sv, qty);
        if (qty > 0.0) {
            asks.push_back(PxLevel{px, qty});
        }
    }

    if (!state_.loop) {
        log_event("binance", "depth_snapshot_no_loop", "symbol=%s", bn_sym.c_str());
        return;
    }

    auto sym_copy = bn_sym;
    state_.loop->post([this,
                       sym = std::move(sym_copy),
                       bids = std::move(bids),
                       asks = std::move(asks),
                       last_id]() mutable {
        size_t n_bids = 0, n_asks = 0;
        bool snap_ready = false;
        uint64_t publish_update_id = last_id;
        uint64_t now_cycles = tsc_cycles();

        const auto* entry = state_.sym_cache.lookup(sym);
        if (!entry) {
            return;
        }
        hft::HftOrderBook* book_ptr = state_.get_book_fast(entry->instrument_id);
        if (!book_ptr) {
            return;
        }
        {
            auto& book = *book_ptr;
            orderbook::DepthDeltaBuffer* delta_buf = depth_delta_buffer(entry->instrument_id);
            if (delta_buf && delta_buf->overflowed()) {
                delta_buf->reset();
                book.clear();
                return;
            }
            auto& back = book.begin_write();
            back.clear();

#if USE_SLOT_ORDERBOOK
            // Slot-based: get tick info and convert prices to ticks
            const char* canonical = entry ? entry->canonical : sym.c_str();
            tick::TickInfo info = tick::get_info(canonical);
            if (!info.supported) {
                info = tick::get_info(sym.c_str());
            }
            if (info.supported) {
                back.set_tick_info(info);
                book.set_tick_info(info);
            }

            for (const auto& lvl : bids) {
                if (lvl.qty > 0.0 && info.supported) {
                    int64_t tick_val = tick::bid_to_tick(lvl.price, info.tick_recip);
                    back.set_bid(tick_val, lvl.qty);
                    n_bids++;
                }
            }

            for (const auto& lvl : asks) {
                if (lvl.qty > 0.0 && info.supported) {
                    int64_t tick_val = tick::ask_to_tick(lvl.price, info.tick_recip);
                    back.set_ask(tick_val, lvl.qty);
                    n_asks++;
                }
            }
#else
            // Parsed snapshot -> SoA scratch
            hft::ob::ScratchBook scratch;
            scratch.reset();
            for (const auto& lvl : bids) {
                if (lvl.qty <= 0.0) continue;
                if (!scratch.bids.push(lvl.price, lvl.qty)) {
                    book.clear();
                    return;
                }
            }
            for (const auto& lvl : asks) {
                if (lvl.qty <= 0.0) continue;
                if (!scratch.asks.push(lvl.price, lvl.qty)) {
                    book.clear();
                    return;
                }
            }
            back.apply_snapshot(scratch);
#endif

            uint64_t current_id = last_id;
            bool gap = false;
            if (delta_buf) {
                orderbook::DepthDelta delta{};
                while (delta_buf->pop(delta)) {
                    if (delta.seq_end < current_id + 1) {
                        continue;
                    }
                    if (delta.seq_start > current_id + 1) {
                        gap = true;
                        break;
                    }
                    hft::ob::ScratchBook delta_scratch;
                    delta_scratch.reset();
                    for (uint16_t i = 0; i < delta.n_bids; ++i) {
                        if (!delta_scratch.bids.push(delta.bids[i].price, delta.bids[i].qty)) {
                            gap = true;
                            break;
                        }
                    }
                    if (gap) break;
                    for (uint16_t i = 0; i < delta.n_asks; ++i) {
                        if (!delta_scratch.asks.push(delta.asks[i].price, delta.asks[i].qty)) {
                            gap = true;
                            break;
                        }
                    }
                    if (gap) break;
                    back.apply_delta(delta_scratch);
                    current_id = delta.seq_end;
                }
                delta_buf->reset();
            }

            if (gap) {
                book.clear();
                return;
            }

            back.update_id = current_id;
            publish_update_id = current_id;
            n_bids = back.bids.count;
            n_asks = back.asks.count;
            snap_ready = n_bids > 0 && n_asks > 0;
            back.ready = snap_ready;
            book.end_write();
            book.mark_snapshot(current_id, now_cycles);
        }

        if (state_.cb_depth && snap_ready) {
            venue_depth_t depth{};
            const auto* entry = state_.sym_cache.lookup(sym);
            init_depth(depth, sym, entry);
            depth.is_snapshot = 1;
            depth.update_id = publish_update_id;
            depth.seq_start = publish_update_id;
            depth.seq_end = publish_update_id;
            depth.n_bids = n_bids;
            depth.n_asks = n_asks;
            depth.ts_local_cycles = now_cycles;
            state_.cb_depth(&depth, state_.cb_depth_user);
        }
    });
}

void BinanceAdapter::schedule_book_snapshot(const std::string& bn_sym) {
    if (bn_sym.empty()) return;
    {
        std::lock_guard<std::mutex> lock(book_snap_mtx_);
        if (book_snap_shutdown_.load(std::memory_order_relaxed)) {
            return;
        }
        if (book_snap_inflight_.count(bn_sym)) {
            return;
        }
        book_snap_inflight_.insert(bn_sym);
    }

    std::thread worker([this, bn_sym]() {
        thread_utils::set_thread_name("bn_snap");
        try {
            fetch_book_snapshot(bn_sym);
        } catch (const std::exception& e) {
            log_event("binance", "book_snapshot_err", "symbol=%s err=%s", bn_sym.c_str(), e.what());
        } catch (...) {
            log_event("binance", "book_snapshot_err", "symbol=%s err=unknown", bn_sym.c_str());
        }
        std::lock_guard<std::mutex> lock(book_snap_mtx_);
        book_snap_inflight_.erase(bn_sym);
    });

    {
        std::lock_guard<std::mutex> lock(book_snap_mtx_);
        if (book_snap_shutdown_.load(std::memory_order_relaxed)) {
            if (worker.joinable()) {
                worker.join();
            }
            return;
        }
        book_snap_threads_.emplace_back(std::move(worker));
    }
}

}  // namespace adapter
