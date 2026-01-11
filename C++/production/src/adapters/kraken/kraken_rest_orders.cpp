// kraken_rest_orders.cpp - Kraken REST order execution
// Split from kraken_adapter.cpp for modularity

#include "kraken_adapter.h"
#include "kraken_constants.h"
#include "kraken_nonce.h"
#include "kraken_ws_protocol.h"
#include "http/http_client.h"
#include "parsing/fast_format.h"
#include "parsing/json_helpers.h"
#include "http/http_helpers.h"
#include "http/rest_helpers.h"
#include "utils/logger.h"
#include "utils/timer.h"
#include "core/config/params.h"
#include "venue/venue_symbol_normalizer.h"

#include <cstdlib>

using json = nlohmann::json;

namespace adapter {

namespace {
constexpr size_t kMaxKrakenErrorBody = 4096;

void log_kraken_http_body(const char* event, long status, const std::string& body) {
    const size_t n = body.size();
    if (n == 0) {
        log_warn("kraken", event, "status=%ld body=<empty>", status);
        return;
    }
    const size_t clipped = n > kMaxKrakenErrorBody ? kMaxKrakenErrorBody : n;
    log_warn("kraken", event, "status=%ld body=%.*s%s",
              status,
              static_cast<int>(clipped),
              body.data(),
              (n > clipped) ? " <truncated>" : "");
}

bool parse_double_str(const std::string& s, double& out) {
    if (s.empty()) return false;
    char* end = nullptr;
    out = std::strtod(s.c_str(), &end);
    return end && end != s.c_str();
}

int fetch_balances_rest(const std::string& api_key,
                        const std::string& api_secret,
                        const std::string& rest_url,
                        int venue_id,
                        venue_balance_t* out,
                        size_t max,
                        size_t* n) {
    if (!out || !n || max == 0) return -1;
    *n = 0;

    std::string uri = "/0/private/Balance";
    uint64_t nonce = kraken_next_nonce();
    std::string nonce_str = std::to_string(nonce);
    std::string postdata = "nonce=" + nonce_str;

    std::string sig = auth::kraken_sign(api_secret, uri, nonce_str, postdata);
    if (sig.empty()) {
        log_warn("kraken", "balances_rest_failed", "reason=signing_error");
        return -1;
    }

    std::string url = rest_url + uri;
    std::vector<std::string> headers = {
        "API-Key: " + api_key,
        "API-Sign: " + sig,
        "Content-Type: application/x-www-form-urlencoded"
    };

    HttpResponse resp;
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp),
                                         resp, params::http::STATUS_OK, [] {})) {
        log_kraken_http_body("balances_rest_http_failed", resp.status, resp.body);
        return -1;
    }

    auto parsed = json_helpers::try_parse(resp.body);
    if (!parsed) {
        log_kraken_http_body("balances_rest_parse_failed", resp.status, resp.body);
        return -1;
    }

    auto& j = *parsed;
    if (j.contains("error") && !j["error"].empty()) {
        std::string err = j["error"][0].get<std::string>();
        log_warn("kraken", "balances_rest_error", "%s", err.c_str());
        return -1;
    }
    if (!j.contains("result") || !j["result"].is_object()) {
        log_warn("kraken", "balances_rest_error", "reason=missing_result");
        return -1;
    }

    size_t count = 0;
    const auto& result = j["result"];
    for (auto it = result.begin(); it != result.end() && count < max; ++it) {
        const std::string asset = it.key();
        double total = 0.0;
        if (it.value().is_string()) {
            if (!parse_double_str(it.value().get<std::string>(), total)) continue;
        } else if (it.value().is_number()) {
            total = it.value().get<double>();
        } else {
            continue;
        }

        venue_balance_t& bal = out[count++];
        bal = venue_balance_t{};
        bal.venue_id = venue_id;
        std::string canon = ccy_normalize(asset);
        if (canon.empty()) canon.assign(asset);
        rest_helpers::safe_strcpy(bal.currency, canon);
        bal.total = total;
        bal.free = total;
        bal.locked = 0.0;
        bal.ts_local = tsc_cycles();
    }

    *n = count;
    return 0;
}

void log_reconcile_skip(const char* event,
                        kraken::ws::ReconcileError err,
                        const std::string& detail) {
    const char* reason = kraken::ws::reconcile_error_name(err);
    if (!detail.empty()) {
        log_warn("kraken", event, "reason=%s detail=%s", reason, detail.c_str());
    } else {
        log_warn("kraken", event, "reason=%s", reason);
    }
}
} // namespace

// =============================================================================
// Balance Operations
// =============================================================================

int KrakenAdapter::get_balances_impl(venue_balance_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!out || !n) {
        log_warn("kraken", "balances_skipped", "reason=missing_output");
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!ws_out_) {
        log_warn("kraken", "balances_skipped", "reason=ws_out_unavailable");
        return rest_helpers::clear_count_and_fail(n);
    }
    std::string detail;
    auto err = ws_out_->reconcile_error(&detail);
    if (err != kraken::ws::ReconcileError::None) {
        log_reconcile_skip("balances_skipped", err, detail);
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!ws_out_->is_connected()) {
        log_reconcile_skip("balances_skipped", kraken::ws::ReconcileError::WsConnectFailed,
                           "ws_not_connected");
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!ws_out_->wait_for_balances_snapshot(ws_reconcile_timeout_ms_)) {
        detail.clear();
        err = ws_out_->reconcile_error(&detail);
        if (err == kraken::ws::ReconcileError::None) {
            err = kraken::ws::ReconcileError::TimeoutWaitingSnapshot;
        }
        if ((err == kraken::ws::ReconcileError::TimeoutWaitingSnapshot ||
             err == kraken::ws::ReconcileError::SnapshotNotSupported) &&
            ws_reconcile_fallback_rest_) {
            if (state_.api_key.empty() || state_.api_secret.empty()) {
                log_warn("kraken", "balances_fallback_rest_skipped", "reason=missing_api_keys");
            } else if (!rest_allow()) {
                log_warn("kraken", "balances_fallback_rest_skipped", "reason=rate_limit");
            } else {
                sleep_backoff();
                sleep_adaptive();
                size_t rest_count = 0;
                if (fetch_balances_rest(state_.api_key, state_.api_secret, state_.rest_url,
                                        state_.venue_id, out, max, &rest_count) == 0) {
                    *n = rest_count;
                    on_rest_success();
                    log_warn("kraken", "balances_fallback_rest_ok", "count=%zu", rest_count);
                    return 0;
                }
                log_warn("kraken", "balances_fallback_rest_failed", "reason=rest_error");
            }
        }
        log_reconcile_skip("balances_skipped", err, detail);
        return rest_helpers::clear_count_and_fail(n);
    }
    size_t count = ws_out_->copy_balances(out, max);
    *n = count;
    return 0;
}

int KrakenAdapter::get_balance_impl(const char* /*ccy*/, double* free, double* locked) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (free) *free = 0.0;
    if (locked) *locked = 0.0;
    return -1;
}

// =============================================================================
// Market Order
// =============================================================================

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

    sleep_backoff();
    sleep_adaptive();

    std::string kr_pair = symbol_to_venue(symbol);
    const char* type_str = (strcmp(side, "buy") == 0) ? "buy" : "sell";

    // Build POST data for Kraken AddOrder (market)
    uint64_t nonce = kraken_next_nonce();
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&pair=%s&type=%s&ordertype=market&volume=%.*f",
        nonce_str.c_str(), kr_pair.c_str(), type_str,
        params::buffers::DEFAULT_QTY_PRECISION, size);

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
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp,
                                         params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kraken", "market_failed", "status=%ld", resp.status);
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "market");
    if (!j) return -1;

    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "market_error", "%s", err.c_str());
        if (err.find("Rate limit exceeded") != std::string::npos) {
            backoff_on_429();
        }
        return -1;
    }
    on_rest_success();
    if (j->contains("result")) {
        auto& result = (*j)["result"];
        if (result.contains("txid") && !result["txid"].empty()) {
            out->venue_id = state_.venue_id;
            rest_helpers::safe_strcpy(out->order_id, result["txid"][0].get<std::string>());
            rest_helpers::safe_strcpy(out->symbol, kr_pair);
            rest_helpers::safe_strcpy(out->side, side);
            out->size = size;
            out->ts_local = tsc_cycles();
            log_event("kraken", "market_placed", "txid=%s", out->order_id);
            return 0;
        }
    }
    return -1;
}

// =============================================================================
// Limit Order
// =============================================================================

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

    sleep_backoff();
    sleep_adaptive();

    std::string kr_pair = symbol_to_venue(symbol);
    const char* type_str = (strcmp(side, "buy") == 0) ? "buy" : "sell";

    // Build POST data for Kraken AddOrder (limit GTC)
    uint64_t nonce = kraken_next_nonce();
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&pair=%s&type=%s&ordertype=limit&price=%.*f&volume=%.*f",
        nonce_str.c_str(), kr_pair.c_str(), type_str,
        params::buffers::DEFAULT_PRICE_PRECISION, price,
        params::buffers::DEFAULT_QTY_PRECISION, size);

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
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp,
                                         params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kraken", "limit_failed", "status=%ld", resp.status);
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "limit");
    if (!j) return -1;

    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "limit_error", "%s", err.c_str());
        if (err.find("Rate limit exceeded") != std::string::npos) {
            backoff_on_429();
        }
        return -1;
    }
    on_rest_success();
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
            out->ts_local = tsc_cycles();
            log_event("kraken", "limit_placed", "txid=%s price=%.8f size=%.8f",
                      out->order_id, price, size);
            return 0;
        }
    }
    return -1;
}

// =============================================================================
// IOC Order
// =============================================================================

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

    sleep_backoff();
    sleep_adaptive();

    std::string kr_pair = symbol_to_venue(symbol);
    const char* type_str = (strcmp(side, "buy") == 0) ? "buy" : "sell";

    // Build POST data for Kraken AddOrder
    uint64_t nonce = kraken_next_nonce();
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER_XLARGE];
    snprintf(postdata, sizeof(postdata),
        "nonce=%s&pair=%s&type=%s&ordertype=limit&price=%.*f&volume=%.*f&timeinforce=ioc",
        nonce_str.c_str(), kr_pair.c_str(), type_str,
        params::buffers::DEFAULT_PRICE_PRECISION, price,
        params::buffers::DEFAULT_QTY_PRECISION, size);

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
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp,
                                         params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        log_event("kraken", "ioc_failed", "status=%ld", resp.status);
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "ioc");
    if (!j) return -1;

    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "ioc_error", "%s", err.c_str());
        if (err.find("Rate limit exceeded") != std::string::npos) {
            backoff_on_429();
        }
        return -1;
    }
    on_rest_success();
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
            out->ts_local = tsc_cycles();
            log_event("kraken", "ioc_placed", "txid=%s", out->order_id);
            return 0;
        }
    }
    return -1;
}

// =============================================================================
// FOK Order (not supported by Kraken)
// =============================================================================

int KrakenAdapter::place_fok_impl(const char* /*symbol*/, const char* /*side*/,
                                   double /*size*/, double /*price*/, venue_fill_t* out) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    rest_helpers::clear_output(out);
    // Kraken does not support Fill-or-Kill (FOK) orders natively
    log_event("kraken", "fok_not_supported", "Kraken API does not support FOK orders");
    emit_error("fok rejected: not supported by Kraken");
    return -1;
}

// =============================================================================
// Cancel Order
// =============================================================================

int KrakenAdapter::cancel_order_impl(const char* order_id) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!order_id || !*order_id) return -1;
    if (state_.api_key.empty() || state_.api_secret.empty()) return -1;
    if (!rest_allow()) return -1;

    sleep_backoff();
    sleep_adaptive();

    uint64_t nonce = kraken_next_nonce();
    auto nonce_sv = fast_fmt::u64(nonce);
    std::string nonce_str(nonce_sv);

    char postdata[params::buffers::TEMP_FORMAT_BUFFER_LARGE];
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
    if (!http_helpers::check_http_result(http_post(url.c_str(), headers, postdata, resp), resp,
                                         params::http::STATUS_OK, [this]{ backoff_on_429(); })) {
        return -1;
    }

    auto j = json_helpers::try_parse_logged(resp.body, "kraken", "cancel");
    if (!j) return -1;
    if (j->contains("error") && !(*j)["error"].empty()) {
        std::string err = (*j)["error"][0].get<std::string>();
        log_event("kraken", "cancel_error", "%s", err.c_str());
        if (err.find("Rate limit exceeded") != std::string::npos) {
            backoff_on_429();
        }
        return -1;
    }
    on_rest_success();
    if (j->contains("result") && (*j)["result"].contains("count")) {
        int count = (*j)["result"]["count"].get<int>();
        return (count > 0) ? 0 : -1;
    }
    return -1;
}

// =============================================================================
// Open Orders
// =============================================================================

int KrakenAdapter::get_open_orders_impl(venue_order_t* out, size_t max, size_t* n) {
    std::lock_guard<std::mutex> rest_lock(rest_mutex_);  // REST Safety Contract
    if (!out || !n) {
        log_warn("kraken", "open_orders_skipped", "reason=missing_output");
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!ws_out_) {
        log_warn("kraken", "open_orders_skipped", "reason=ws_out_unavailable");
        return rest_helpers::clear_count_and_fail(n);
    }
    std::string detail;
    auto err = ws_out_->reconcile_error(&detail);
    if (err != kraken::ws::ReconcileError::None) {
        log_reconcile_skip("open_orders_skipped", err, detail);
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!ws_out_->is_connected()) {
        log_reconcile_skip("open_orders_skipped", kraken::ws::ReconcileError::WsConnectFailed,
                           "ws_not_connected");
        return rest_helpers::clear_count_and_fail(n);
    }
    if (!ws_out_->wait_for_executions_snapshot(ws_reconcile_timeout_ms_)) {
        detail.clear();
        err = ws_out_->reconcile_error(&detail);
        if (err == kraken::ws::ReconcileError::None) {
            err = kraken::ws::ReconcileError::TimeoutWaitingSnapshot;
        }
        log_reconcile_skip("open_orders_skipped", err, detail);
        return rest_helpers::clear_count_and_fail(n);
    }

    size_t count = ws_out_->copy_open_orders(out, max);
    *n = count;
    if (count > 0 && (ws_reconcile_cancel_all_ || ws_reconcile_cancel_after_sec_ > 0)) {
        if (!ws_reconcile_cancel_sent_.exchange(true, std::memory_order_relaxed)) {
            if (ws_reconcile_cancel_all_) {
                ws_out_->cancel_all_orders();
                log_event("kraken", "ws_reconcile_cancel_all", "sent count=%zu", count);
            } else if (ws_reconcile_cancel_after_sec_ > 0) {
                ws_out_->cancel_all_orders_after_once(ws_reconcile_cancel_after_sec_);
                log_event("kraken", "ws_reconcile_cancel_after",
                          "sent timeout=%ds count=%zu",
                          ws_reconcile_cancel_after_sec_, count);
            }
        }
    }
    return 0;
}

} // namespace adapter
