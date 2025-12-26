// kraken_adapter.cpp - Kraken adapter implementation
// Refactored using BaseAdapter CRTP (~300 lines, down from 979)

#include "kraken_adapter.h"
#include "../common/base_adapter_impl.h"
#include "../common/http_client.h"
#include "../common/fast_parser.h"
#include "../common/fast_format.h"
#include "../common/json_helpers.h"
#include "../common/http_helpers.h"
#include "../common/rest_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "venue/venue_symbol_normalizer.h"
#include "registry/symbol_limits_registry.h"
#include "./kraken_in_ws.h"
#include "./kraken_out_ws.h"
#include <nlohmann/json.hpp>
#include <algorithm>

using json = nlohmann::json;
using namespace simdjson;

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
    int requested = cfg->depth_levels > 0 ? cfg->depth_levels : 10;

    // Map to nearest supported depth
    if (requested <= 10) {
        depth_levels_ = 10;
    } else if (requested <= 25) {
        depth_levels_ = 25;
    } else if (requested <= 100) {
        depth_levels_ = 100;
    } else if (requested <= 500) {
        depth_levels_ = 500;
    } else {
        depth_levels_ = 1000;
    }

    if (depth_levels_ != requested) {
        log_event("kraken", "depth_adjusted", "requested=%d using=%d", requested, depth_levels_);
    }
}

void KrakenAdapter::configure_ws_client(WsClientAsync& client) {
    // Kraken docs recommend 500-1000ms between subscriptions to avoid rate limiting.
    // 200ms was too aggressive and could cause 429 errors or dropped subscriptions.
    client.set_sub_delay_ms(500);
}

// =============================================================================
// Symbol Handling & Subscribe Payload
// =============================================================================

std::string KrakenAdapter::build_subscribe_payload(const std::vector<std::string>& symbols, int channels) {
    std::vector<std::string> kr_syms;
    for (const auto& sym : symbols) {
        kr_syms.push_back(symbol_to_venue(sym));
    }

    std::vector<std::string> messages;
    const size_t kMaxPairsPerMsg = 100;

    auto enqueue_batches = [&](const char* name, bool include_depth) {
        for (size_t i = 0; i < kr_syms.size(); i += kMaxPairsPerMsg) {
            size_t end = std::min(i + kMaxPairsPerMsg, kr_syms.size());
            std::vector<std::string> batch(kr_syms.begin() + i, kr_syms.begin() + end);
            json sub;
            sub["event"] = "subscribe";
            sub["pair"] = batch;
            sub["subscription"] = {{"name", name}};
            if (include_depth) {
                sub["subscription"]["depth"] = depth_levels_;
            }
            messages.push_back(sub.dump());
        }
    };

    // Subscribe to ticker for CHANNEL_QUOTES (event-driven BBO updates)
    if (channels & CHANNEL_QUOTES) {
        enqueue_batches("ticker", false);
    }

    // Subscribe to book for CHANNEL_DEPTH
    if (channels & CHANNEL_DEPTH) {
        enqueue_batches("book", true);
    }

    // Subscribe to trade for CHANNEL_TRADES
    if (channels & CHANNEL_TRADES) {
        enqueue_batches("trade", false);
    }

    if (messages.empty()) return "";

    // Return newline-separated messages
    std::string result;
    for (size_t i = 0; i < messages.size(); ++i) {
        if (i > 0) result += '\n';
        result += messages[i];
    }
    return result;
}

// =============================================================================
// Exchange Info & Fees
// =============================================================================

void KrakenAdapter::load_trading_fees() {
    // Kraken has a PUBLIC fee API - use it even without API keys
    std::string pub_url = state_.rest_url + "/0/public/AssetPairs?pair=XBTUSD";
    HttpResponse pub_resp;
    if (http_helpers::check_http_result(http_get(pub_url.c_str(), {}, pub_resp), pub_resp, 200)) {
        auto j = json_helpers::try_parse(pub_resp.body);
        if (j && j->contains("result") && !(*j)["result"].empty()) {
            for (auto& [pair, info] : (*j)["result"].items()) {
                if (info.contains("fees") && info["fees"].is_array() && !info["fees"].empty()) {
                    auto& base_tier = info["fees"][0];
                    if (base_tier.is_array() && base_tier.size() >= 2) {
                        state_.taker_fee_bps = base_tier[1].get<double>() * 100.0;
                    }
                }
                if (info.contains("fees_maker") && info["fees_maker"].is_array() && !info["fees_maker"].empty()) {
                    auto& base_tier = info["fees_maker"][0];
                    if (base_tier.is_array() && base_tier.size() >= 2) {
                        state_.maker_fee_bps = base_tier[1].get<double>() * 100.0;
                    }
                }
                break;
            }
        }
        if (state_.taker_fee_bps > 0.0) {
            log_event("kraken", "fees_public", "taker=%.2f maker=%.2f bps (from public API)",
                      state_.taker_fee_bps, state_.maker_fee_bps);
        } else if (!j) {
            log_warn("kraken", "parse_failed", "failed to parse public fee API response");
        }
    } else {
        log_warn("kraken", "api_failed", "public fee API request failed");
    }

    // If we have API keys, try to get user-specific fees (may be lower due to volume)
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        if (state_.taker_fee_bps == 0.0) {
            log_warn("kraken", "no_fees", "no fee information available");
        }
        return;
    }
    if (!rest_allow()) return;

    uint64_t nonce = timer::wall_ms() * 1000;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[128];
    snprintf(postdata, sizeof(postdata), "nonce=%s", nonce_str.c_str());

    std::string uri = "/0/private/TradeVolume";
    std::string sig = sign_request(uri, nonce_str, postdata);

    if (sig.empty()) {
        log_event("kraken", "fees_failed", "signing error");
        return;
    }

    std::string url = state_.rest_url + uri;
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("API-Key", state_.api_key.c_str());
    hb.add("API-Sign", sig.c_str());
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    auto headers = hb.to_vector();

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp, 200)) {
        log_event("kraken", "fees_failed", "status=%ld", resp.status);
        return;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "fees");
    if (!j) return;

    if (j->contains("error") && !(*j)["error"].empty()) {
        log_event("kraken", "fees_error", "%s", (*j)["error"][0].get<std::string>().c_str());
        return;
    }
    if (j->contains("result")) {
        auto& result = (*j)["result"];
        if (result.contains("fees")) {
            for (auto& [pair, fee_obj] : result["fees"].items()) {
                if (fee_obj.contains("fee")) {
                    double fee_pct = std::stod(fee_obj["fee"].get<std::string>());
                    state_.taker_fee_bps = fee_pct * 100.0;
                    break;
                }
            }
        }
        if (result.contains("fees_maker")) {
            for (auto& [pair, fee_obj] : result["fees_maker"].items()) {
                if (fee_obj.contains("fee")) {
                    double fee_pct = std::stod(fee_obj["fee"].get<std::string>());
                    state_.maker_fee_bps = fee_pct * 100.0;
                    break;
                }
            }
        }
    }
    if (state_.taker_fee_bps > 0.0) {
        log_event("kraken", "fees_loaded", "taker=%.2f maker=%.2f bps (from private API)",
                  state_.taker_fee_bps, state_.maker_fee_bps);
    } else {
        log_warn("kraken", "zero_fees", "private API returned 0 fees");
    }
}

void KrakenAdapter::load_exchange_info(const std::vector<std::string>& symbols) {
    if (!rest_allow()) return;

    // Build pair query string
    std::string pairs;
    for (const auto& sym : symbols) {
        if (!pairs.empty()) pairs += ",";
        pairs += symbol_to_venue(sym);
    }

    std::string url = state_.rest_url + "/0/public/AssetPairs";
    if (!pairs.empty()) {
        url += "?pair=" + pairs;
    }

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp, 200)) {
        log_event("kraken", "exchange_info_failed", "status=%ld", resp.status);
        return;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "AssetPairs");
    if (!j || !j->contains("result")) return;

    std::lock_guard<std::mutex> lock(state_.meta_mtx);
    for (auto& [pair, info] : (*j)["result"].items()) {
        // Skip alt name entries
        if (info.contains("wsname") && info["wsname"].is_null()) continue;

        CommonState::InstrumentMeta m;

        // Kraken uses "ordermin" for minimum order size
        if (info.contains("ordermin")) {
            m.min_qty = std::stod(info["ordermin"].get<std::string>());
        }

        // Kraken uses pair_decimals for price precision, lot_decimals for qty precision
        int price_dec = 5, qty_dec = 8;
        if (info.contains("pair_decimals")) {
            price_dec = info["pair_decimals"].get<int>();
        }
        if (info.contains("lot_decimals")) {
            qty_dec = info["lot_decimals"].get<int>();
        }

        // Calculate tick size from decimals
        m.price_tick = 1.0;
        for (int i = 0; i < price_dec; ++i) m.price_tick /= 10.0;

        m.lot_step = 1.0;
        for (int i = 0; i < qty_dec; ++i) m.lot_step /= 10.0;

        // Kraken doesn't have explicit max_qty or min_notional in this endpoint
        m.max_qty = 1e9;  // Large default
        m.min_notional = 0.0;

        state_.meta[pair] = m;

        // Push to risk controller
        std::string canonical = symbol_from_venue(pair);
        if (!canonical.empty()) {
            symbol_limits_t lim = {
                .min_qty = m.min_qty, .max_qty = m.max_qty,
                .step_size = m.lot_step, .min_notional = m.min_notional,
                .price_precision = price_dec, .qty_precision = qty_dec
            };
            symbol_limits_register(state_.venue_id, canonical.c_str(), &lim);
        }
    }
    log_event("kraken", "metadata_loaded", "n=%zu", state_.meta.size());
}

// =============================================================================
// Time Synchronization
// =============================================================================

int64_t KrakenAdapter::fetch_server_time_ms() {
    if (!rest_allow()) return 0;

    std::string url = state_.rest_url + "/0/public/Time";
    HttpResponse resp;

    uint64_t t0 = timer::wall_ms();
    if (!http_helpers::check_http_result(http_get(url.c_str(), {}, resp), resp, 200)) {
        log_event("kraken", "time_sync_failed", "status=%ld", resp.status);
        return 0;
    }
    uint64_t t1 = timer::wall_ms();

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "time");
    if (j && j->contains("result") && (*j)["result"].contains("unixtime")) {
        int64_t server_sec = (*j)["result"]["unixtime"].get<int64_t>();
        // Return server time adjusted for half RTT
        return server_sec * 1000 + (int64_t)(t1 - t0) / 2;
    }
    return 0;
}

// =============================================================================
// Request Signing
// =============================================================================

std::string KrakenAdapter::sign_request(const std::string& uri, const std::string& nonce,
                                         const std::string& postdata) {
    return auth::kraken_sign(state_.api_secret, uri, nonce, postdata);
}

// =============================================================================
// WebSocket Message Handler (HOT PATH - simdjson DOM)
// =============================================================================

// Thread-local DOM parser: Use fast_json::get_dom_parser() from fast_parser.h

void KrakenAdapter::apply_book_side_bid(flat_book::bids_t& book, dom::array arr) {
    for (dom::element lvl : arr) {
        dom::array level_arr = lvl.get_array().value();
        if (level_arr.size() < 2) continue;

        double px = 0.0, qty = 0.0;
        auto px_elem = level_arr.at(0);
        auto qty_elem = level_arr.at(1);

        if (px_elem.is_string()) {
            fast_parse::parse_double(px_elem.get_string().value(), px);
        } else if (px_elem.is_double()) {
            px = px_elem.get_double().value();
        }

        if (qty_elem.is_string()) {
            fast_parse::parse_double(qty_elem.get_string().value(), qty);
        } else if (qty_elem.is_double()) {
            qty = qty_elem.get_double().value();
        }

        flat_book::update_bid(book, px, qty);
    }
}

void KrakenAdapter::apply_book_side_ask(flat_book::asks_t& book, dom::array arr) {
    for (dom::element lvl : arr) {
        dom::array level_arr = lvl.get_array().value();
        if (level_arr.size() < 2) continue;

        double px = 0.0, qty = 0.0;
        auto px_elem = level_arr.at(0);
        auto qty_elem = level_arr.at(1);

        if (px_elem.is_string()) {
            fast_parse::parse_double(px_elem.get_string().value(), px);
        } else if (px_elem.is_double()) {
            px = px_elem.get_double().value();
        }

        if (qty_elem.is_string()) {
            fast_parse::parse_double(qty_elem.get_string().value(), qty);
        } else if (qty_elem.is_double()) {
            qty = qty_elem.get_double().value();
        }

        flat_book::update_ask(book, px, qty);
    }
}

void KrakenAdapter::handle_ws_message(std::string_view msg) {
    KrakenWsIn::handle_message(*this, msg);
}

// =============================================================================
// REST Trading (Not implemented - would require private API)
// =============================================================================

int KrakenAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!out || !n || state_.api_key.empty() || state_.api_secret.empty())
        return rest_helpers::clear_count_and_fail(n);
    if (!rest_allow())
        return rest_helpers::clear_count_and_fail(n);

    uint64_t nonce = timer::wall_ms() * 1000;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[64];
    snprintf(postdata, sizeof(postdata), "nonce=%s", nonce_str.c_str());

    std::string uri = "/0/private/Balance";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty())
        return rest_helpers::clear_count_and_fail(n);

    std::string url = state_.rest_url + uri;
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("API-Key", state_.api_key.c_str());
    hb.add("API-Sign", sig.c_str());
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    auto headers = hb.to_vector();

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp, 200)) {
        return rest_helpers::clear_count_and_fail(n);
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "balances");
    if (!j)
        return rest_helpers::clear_count_and_fail(n);

    if (j->contains("error") && !(*j)["error"].empty()) {
        log_event("kraken", "balances_error", "%s", (*j)["error"][0].get<std::string>().c_str());
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!j->contains("result")) {
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = 0;
    for (auto& [asset, val] : (*j)["result"].items()) {
        if (count >= max) break;
        double total = 0.0;
        if (val.is_string()) {
            total = std::stod(val.get<std::string>());
        } else if (val.is_number()) {
            total = val.get<double>();
        }
        if (!(total > 0.0))
            continue;

        std::string canon = ccy_normalize(asset);
        if (canon.empty())
            canon = asset;

        out[count].venue_id = state_.venue_id;
        rest_helpers::safe_strcpy(out[count].currency, canon);
        out[count].free = total;
        out[count].locked = 0.0;
        out[count].total = total;
        out[count].ts_local = timer::mono_ns();
        count++;
    }

    *n = count;
    return 0;
}

int KrakenAdapter::get_balance_impl(const char* /*ccy*/, double* free, double* locked) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (free) *free = 0.0;
    if (locked) *locked = 0.0;
    return -1;
}

int KrakenAdapter::place_market_impl(const char* symbol, const char* side,
                                      double size, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    rest_helpers::clear_output(out);

    if (state_.api_key.empty() || state_.api_secret.empty()) {
        emit_error("market rejected: no API credentials");
        return -1;
    }
    if (!rest_allow()) {
        emit_error("market rejected: rate limit");
        return -1;
    }

    std::string kr_pair = symbol_to_venue(symbol);
    const char* type_str = (strcmp(side, "buy") == 0) ? "buy" : "sell";

    // Build POST data for Kraken AddOrder (market)
    uint64_t nonce = timer::wall_ms() * 1000;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[512];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&pair=%s&type=%s&ordertype=market&volume=%.8f",
        nonce_str.c_str(), kr_pair.c_str(), type_str, size);

    std::string uri = "/0/private/AddOrder";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty()) {
        emit_error("market rejected: signing failed");
        return -1;
    }

    std::string url = state_.rest_url + uri;
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("API-Key", state_.api_key.c_str());
    hb.add("API-Sign", sig.c_str());
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    auto headers = hb.to_vector();

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp, 200)) {
        log_event("kraken", "market_failed", "status=%ld", resp.status);
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "market");
    if (!j) return -1;

    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "market_error", "%s", err.c_str());
        return -1;
    }
    if (j->contains("result")) {
        auto& result = (*j)["result"];
        if (result.contains("txid") && !result["txid"].empty()) {
            out->venue_id = state_.venue_id;
            rest_helpers::safe_strcpy(out->order_id, result["txid"][0].get<std::string>());
            rest_helpers::safe_strcpy(out->symbol, kr_pair);
            rest_helpers::safe_strcpy(out->side, side);
            out->size = size;
            out->ts_local = timer::mono_ns();
            log_event("kraken", "market_placed", "txid=%s", out->order_id);
            return 0;
        }
    }
    return -1;
}

int KrakenAdapter::place_limit_impl(const char* symbol, const char* side,
                                     double size, double price, venue_order_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    rest_helpers::clear_output(out);

    if (state_.api_key.empty() || state_.api_secret.empty()) {
        emit_error("limit rejected: no API credentials");
        return -1;
    }
    if (!rest_allow()) {
        emit_error("limit rejected: rate limit");
        return -1;
    }

    std::string kr_pair = symbol_to_venue(symbol);
    const char* type_str = (strcmp(side, "buy") == 0) ? "buy" : "sell";

    // Build POST data for Kraken AddOrder (limit GTC)
    uint64_t nonce = timer::wall_ms() * 1000;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[512];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&pair=%s&type=%s&ordertype=limit&price=%.8f&volume=%.8f",
        nonce_str.c_str(), kr_pair.c_str(), type_str, price, size);

    std::string uri = "/0/private/AddOrder";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty()) {
        emit_error("limit rejected: signing failed");
        return -1;
    }

    std::string url = state_.rest_url + uri;
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("API-Key", state_.api_key.c_str());
    hb.add("API-Sign", sig.c_str());
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    auto headers = hb.to_vector();

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp, 200)) {
        log_event("kraken", "limit_failed", "status=%ld", resp.status);
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "limit");
    if (!j) return -1;

    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "limit_error", "%s", err.c_str());
        return -1;
    }
    if (j->contains("result")) {
        auto& result = (*j)["result"];
        if (result.contains("txid") && !result["txid"].empty()) {
            out->venue_id = state_.venue_id;
            rest_helpers::safe_strcpy(out->order_id, result["txid"][0].get<std::string>());
            rest_helpers::safe_strcpy(out->symbol, kr_pair);
            rest_helpers::safe_strcpy(out->side, side);
            rest_helpers::safe_strcpy(out->type, "limit");
            rest_helpers::safe_strcpy(out->status, "new");
            out->price = price;
            out->size = size;
            out->filled = 0;
            out->ts_local = timer::mono_ns();
            log_event("kraken", "limit_placed", "txid=%s price=%.8f size=%.8f",
                      out->order_id, price, size);
            return 0;
        }
    }
    return -1;
}

int KrakenAdapter::place_ioc_impl(const char* symbol, const char* side,
                                   double size, double price, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    rest_helpers::clear_output(out);

    if (state_.api_key.empty() || state_.api_secret.empty()) {
        emit_error("ioc rejected: no API credentials");
        return -1;
    }
    if (!rest_allow()) {
        emit_error("ioc rejected: rate limit");
        return -1;
    }

    std::string kr_pair = symbol_to_venue(symbol);
    const char* type_str = (strcmp(side, "buy") == 0) ? "buy" : "sell";

    // Build POST data for Kraken AddOrder
    uint64_t nonce = timer::wall_ms() * 1000;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[512];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&pair=%s&type=%s&ordertype=limit&price=%.8f&volume=%.8f&timeinforce=ioc",
        nonce_str.c_str(), kr_pair.c_str(), type_str, price, size);

    std::string uri = "/0/private/AddOrder";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty()) {
        emit_error("ioc rejected: signing failed");
        return -1;
    }

    std::string url = state_.rest_url + uri;
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("API-Key", state_.api_key.c_str());
    hb.add("API-Sign", sig.c_str());
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    auto headers = hb.to_vector();

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp, 200)) {
        log_event("kraken", "ioc_failed", "status=%ld", resp.status);
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "ioc");
    if (!j) return -1;

    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "ioc_error", "%s", err.c_str());
        return -1;
    }
    if (j->contains("result")) {
        auto& result = (*j)["result"];
        if (result.contains("txid") && !result["txid"].empty()) {
            out->venue_id = state_.venue_id;
            rest_helpers::safe_strcpy(out->order_id, result["txid"][0].get<std::string>());
            rest_helpers::safe_strcpy(out->symbol, kr_pair);
            rest_helpers::safe_strcpy(out->side, side);
            // Note: Kraken AddOrder doesn't return fill info immediately
            // Would need to query order status for actual fill
            out->price = price;
            out->size = size;
            out->ts_local = timer::mono_ns();
            log_event("kraken", "ioc_placed", "txid=%s", out->order_id);
            return 0;
        }
    }
    return -1;
}

int KrakenAdapter::place_fok_impl(const char* /*symbol*/, const char* /*side*/,
                                   double /*size*/, double /*price*/, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    rest_helpers::clear_output(out);
    // Kraken does not support Fill-or-Kill (FOK) orders natively
    log_event("kraken", "fok_not_supported", "Kraken API does not support FOK orders");
    emit_error("fok rejected: not supported by Kraken");
    return -1;
}

int KrakenAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!order_id || !*order_id) return -1;
    if (state_.api_key.empty() || state_.api_secret.empty()) return -1;
    if (!rest_allow()) return -1;

    uint64_t nonce = timer::wall_ms() * 1000;
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[256];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&txid=%s", nonce_str.c_str(), order_id);

    std::string uri = "/0/private/CancelOrder";
    std::string sig = sign_request(uri, nonce_str, postdata);
    if (sig.empty()) return -1;

    std::string url = state_.rest_url + uri;
    auto& hb = fast_fmt::get_header_builder();
    hb.reset();
    hb.add("API-Key", state_.api_key.c_str());
    hb.add("API-Sign", sig.c_str());
    hb.add_literal("Content-Type: application/x-www-form-urlencoded");
    auto headers = hb.to_vector();

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp, 200)) {
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "cancel");
    if (!j) return -1;
    if (j->contains("error") && !(*j)["error"].empty()) {
        log_event("kraken", "cancel_error", "%s", (*j)["error"][0].get<std::string>().c_str());
        return -1;
    }
    if (j->contains("result") && (*j)["result"].contains("count")) {
        int count = (*j)["result"]["count"].get<int>();
        return (count > 0) ? 0 : -1;
    }
    return -1;
}

int KrakenAdapter::get_open_orders_impl(venue_order_t* /*out*/, size_t /*max*/, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    return rest_helpers::clear_count_and_fail(n);
}

// =============================================================================
// WebSocket Order API Implementation
// =============================================================================

void KrakenAdapter::init_ws_order_api() {
    if (state_.api_key.empty() || state_.api_secret.empty()) {
        log_event("kraken", "ws_out_skip", "no API credentials");
        return;
    }

    try {
        ws_out_ = std::make_unique<KrakenWsOut>(
            state_.api_key,
            state_.api_secret,
            state_.rest_url
        );
        ws_out_->start();
        ws_out_enabled_.store(true, std::memory_order_relaxed);
        log_event("kraken", "ws_out_enabled", "low-latency order execution ready");
    } catch (const std::exception& e) {
        log_event("kraken", "ws_out_failed", "%s", e.what());
    }
}

void KrakenAdapter::on_disconnect() {
    if (ws_out_) {
        ws_out_->stop();
        ws_out_.reset();
    }
    ws_out_enabled_.store(false, std::memory_order_relaxed);
}

bool KrakenAdapter::parse_ws_fill(const std::string& response, const std::string& kr_sym,
                                   const char* side, venue_fill_t* out) {
    auto j = json_helpers::try_parse(response);
    if (!j || !j->contains("success") || !(*j)["success"].get<bool>()) {
        return false;
    }

    if (!j->contains("result")) {
        return false;
    }

    auto& result = (*j)["result"];
    out->venue_id = state_.venue_id;
    if (result.contains("order_id")) {
        rest_helpers::safe_strcpy(out->order_id, result["order_id"].get<std::string>());
    }
    rest_helpers::safe_strcpy(out->symbol, kr_sym);
    rest_helpers::safe_strcpy(out->side, side);
    out->ts_local = timer::mono_ns();

    // Note: Kraken WS API add_order response doesn't include fill details
    // We assume IOC orders fill immediately at the limit price
    // For accurate fill info, would need to subscribe to executions channel
    return true;
}

// Async order context for callback
struct KrakenAsyncOrderContext {
    async_order_t* order;
    on_async_order_cb callback;
    void* user;
    std::string kr_sym;
    std::string side;
    double price;
    double qty;
};

async_order_t* KrakenAdapter::place_market_async_impl(const char* symbol, const char* side,
                                                        double size, on_async_order_cb cb, void* user) {
    // Pre-flight checks
    if (!ws_out_enabled_.load() || !ws_out_ || !ws_out_->is_connected()) {
        log_event("kraken", "async_market", "WS API not available, use sync path");
        return nullptr;
    }

    if (feed_stale(5000)) {
        emit_error("async order rejected: stale feed");
        return nullptr;
    }

    std::string kr_sym = symbol_to_venue(symbol);

    // Get current price from book (needed for IOC order)
    double ref_price = 0.0;
    {
        std::lock_guard<std::mutex> lock(state_.books_mtx);
        auto it = state_.books.find(kr_sym);
        if (it != state_.books.end() && it->second && it->second->is_ready()) {
            const auto& book = it->second->front();
            if (strcmp(side, "buy") == 0 && !book.asks.empty()) {
                ref_price = book.asks.begin()->first;
            } else if (strcmp(side, "sell") == 0 && !book.bids.empty()) {
                ref_price = book.bids.begin()->first;
            }
        }
    }

    if (ref_price <= 0.0) {
        emit_error("async order rejected: no price available");
        return nullptr;
    }

    // Create async order handle (from pool or heap)
    static std::atomic<uint64_t> s_order_id{1};
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

    // Create context for callback
    auto* ctx = new KrakenAsyncOrderContext{order, cb, user, kr_sym, side, ref_price, size};

    // Submit to WS API (non-blocking)
    // Kraken uses "buy"/"sell" directly (not uppercase)
    ws_out_->place_market_order(kr_sym, side, size, ref_price,
        [this, ctx](bool success, const std::string& response) {
            // This callback runs on IO thread
            const int64_t ts_local = timer::mono_ns();
            ctx->order->complete_time_ns = ts_local;

            char client_id[32];
            snprintf(client_id, sizeof(client_id), "%llu", (unsigned long long)ctx->order->id);

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_ns_local = ts_local;
            ev.client_order_id = client_id;
            ev.symbol = ctx->kr_sym;
            ev.side = (ctx->side.size() > 0 && (ctx->side[0] == 'b' || ctx->side[0] == 'B')) ? 1 :
                      (ctx->side.size() > 0 && (ctx->side[0] == 's' || ctx->side[0] == 'S')) ? -1 : 0;
            ev.symbol = ctx->kr_sym;
            ev.side = (ctx->side.size() > 0 && (ctx->side[0] == 'b' || ctx->side[0] == 'B')) ? 1 :
                      (ctx->side.size() > 0 && (ctx->side[0] == 's' || ctx->side[0] == 'S')) ? -1 : 0;

            bool have_fill = false;
            if (success && parse_ws_fill(response, ctx->kr_sym, ctx->side.c_str(), &ctx->order->fill)) {
                if (ctx->order->fill.order_id[0]) {
                    ev.venue_order_id = ctx->order->fill.order_id;
                }
                have_fill = (ctx->order->fill.size > 0.0 && ctx->order->fill.price > 0.0);
                if (have_fill) {
                    async_order_status_update(ctx->order, ASYNC_ORDER_FILLED);
                    ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                    ev.type = OrderEventType::FILLED;
                    ev.filled_qty = ctx->order->fill.size;
                    ev.avg_price = ctx->order->fill.price;
                    ev.last_fill_qty = ctx->order->fill.size;
                    ev.last_fill_price = ctx->order->fill.price;
                    ev.cumulative_quote = ctx->order->fill.size * ctx->order->fill.price;
                    log_event("kraken", "async_fill", "id=%s price=%.8f size=%.8f",
                              ctx->order->fill.order_id, ctx->order->fill.price, ctx->order->fill.size);
                } else {
                    ev.type = OrderEventType::ACKED;
                }
            } else {
                ctx->order->error_msg = "WS API order failed or no fill";
                async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                ev.type = OrderEventType::REJECTED;
                ev.error_code = -1;
                log_event("kraken", "async_reject", "response=%s", response.c_str());
            }

            queue_order_event(ev);

            if (ctx->callback && async_order_status_load(ctx->order) != ASYNC_ORDER_PENDING) {
                ctx->callback(ctx->order, ctx->user);
            }

            delete ctx;
        });

    log_event("kraken", "async_submit", "id=%llu sym=%s side=%s qty=%.8f price=%.8f",
              (unsigned long long)order->id, kr_sym.c_str(), side, size, ref_price);

    return order;
}

async_order_t* KrakenAdapter::place_ioc_async_impl(const char* symbol, const char* side,
                                                     double size, double price,
                                                     on_async_order_cb cb, void* user) {
    // Pre-flight checks
    if (!ws_out_enabled_.load() || !ws_out_ || !ws_out_->is_connected()) {
        log_event("kraken", "ioc_async", "WS API not available, use sync path");
        return nullptr;
    }

    if (feed_stale(5000)) {
        emit_error("async ioc rejected: stale feed");
        return nullptr;
    }

    std::string kr_sym = symbol_to_venue(symbol);

    // Create async order handle (from pool or heap)
    static std::atomic<uint64_t> s_order_id{1};
    async_order_t* order = order_pool_.acquire();
    if (!order) order = new async_order_t{};
    order->id = s_order_id.fetch_add(1, std::memory_order_relaxed);
    order->venue_id = state_.venue_id;
    async_order_status_store(order, ASYNC_ORDER_PENDING);
    order->submit_time_ns = timer::mono_ns();
    order->user_data = user;

    // Create context for callback
    auto* ctx = new KrakenAsyncOrderContext{order, cb, user, kr_sym, side, price, size};

    // Submit to WS API (non-blocking)
    ws_out_->place_ioc_order(kr_sym, side, size, price,
        [this, ctx](bool success, const std::string& response) {
            const int64_t ts_local = timer::mono_ns();
            ctx->order->complete_time_ns = ts_local;

            char client_id[32];
            snprintf(client_id, sizeof(client_id), "%llu", (unsigned long long)ctx->order->id);

            OrderEvent ev{};
            ev.venue_id = state_.venue_id;
            ev.ts_ns_local = ts_local;
            ev.client_order_id = client_id;

            bool have_fill = false;
            if (success && parse_ws_fill(response, ctx->kr_sym, ctx->side.c_str(), &ctx->order->fill)) {
                if (ctx->order->fill.order_id[0]) {
                    ev.venue_order_id = ctx->order->fill.order_id;
                }
                have_fill = (ctx->order->fill.size > 0.0 && ctx->order->fill.price > 0.0);
                if (have_fill) {
                    async_order_status_update(ctx->order, ASYNC_ORDER_FILLED);
                    ws_orders_sent_.fetch_add(1, std::memory_order_relaxed);
                    ev.type = OrderEventType::FILLED;
                    ev.filled_qty = ctx->order->fill.size;
                    ev.avg_price = ctx->order->fill.price;
                    ev.last_fill_qty = ctx->order->fill.size;
                    ev.last_fill_price = ctx->order->fill.price;
                    ev.cumulative_quote = ctx->order->fill.size * ctx->order->fill.price;
                    log_event("kraken", "async_ioc_fill", "id=%s price=%.8f size=%.8f",
                              ctx->order->fill.order_id, ctx->order->fill.price, ctx->order->fill.size);
                } else {
                    ev.type = OrderEventType::ACKED;
                }
            } else {
                ctx->order->error_msg = "WS API IOC failed or no fill";
                async_order_status_update(ctx->order, ASYNC_ORDER_REJECTED);
                ev.type = OrderEventType::REJECTED;
                ev.error_code = -1;
                log_event("kraken", "async_ioc_reject", "response=%s", response.c_str());
            }

            queue_order_event(ev);

            if (ctx->callback && async_order_status_load(ctx->order) != ASYNC_ORDER_PENDING) {
                ctx->callback(ctx->order, ctx->user);
            }

            delete ctx;
        });

    log_event("kraken", "async_ioc_submit", "id=%llu sym=%s side=%s qty=%.8f price=%.8f",
              (unsigned long long)order->id, kr_sym.c_str(), side, size, price);

    return order;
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
