#pragma once
/**
 * kraken_ws_auth.h - Token fetch/refresh with lock-free publication
 */

#include <algorithm>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <cstdio>
#include <memory>
#include <mutex>
#include <string>
#include <string_view>
#include <thread>
#include <vector>

#include "../../Usocket Adapters/common/http/us_http_client.h"
#include "../common/auth/hmac_sha512.h"
#include "../common/parsing/json_helpers.h"
#include "kraken_constants.h"
#include "kraken_nonce.h"
#include "core/config/params.h"
#include "utils/logger.h"
#include "utils/timer.h"

namespace adapter {

struct KrakenTokenView {
    std::shared_ptr<const std::string> storage;
    std::string_view view;

    explicit operator bool() const { return !view.empty(); }
};

class KrakenWsAuth {
public:
    enum class TokenErrorCode : uint8_t {
        None = 0,
        SigningFailed,
        HttpError,
        ParseError,
        ApiError,
        MissingToken
    };

    KrakenWsAuth(std::string api_key,
                std::string api_secret,
                std::string rest_url)
        : api_key_(std::move(api_key))
        , api_secret_(std::move(api_secret))
        , rest_url_(std::move(rest_url)) {}

    ~KrakenWsAuth() {
        cancel_refresh();
    }

    bool fetch_ws_token() {
        const uint64_t t0 = timer::wall_ms();
        uint64_t nonce = adapter::kraken_next_nonce();
        char nonce_buf[params::buffers::KRAKEN_NONCE_SIZE];
        int nonce_len = snprintf(nonce_buf, sizeof(nonce_buf), "%llu",
                                 static_cast<unsigned long long>(nonce));
        std::string nonce_str(nonce_buf, nonce_len);
        std::string postdata = "nonce=" + nonce_str;
        std::string uri = kraken::kRestPathGetWebSocketsToken;

        std::string sig = auth::kraken_sign(api_secret_, uri, nonce_str, postdata);
        if (sig.empty()) {
            set_last_error(TokenErrorCode::SigningFailed, "signing_error");
            log_warn("kraken_ws_auth", "token_fetch_failed", "reason=signing_error");
            return false;
        }

        std::string url = rest_url_ + uri;
        log_warn("kraken_ws_auth", "token_fetch_start", "url=%s", url.c_str());
        std::vector<std::string> headers = {
            "API-Key: " + api_key_,
            "API-Sign: " + sig,
            "Content-Type: application/x-www-form-urlencoded"
        };

        HttpResponse resp;
        const int rc = us_http_post(url.c_str(), headers, postdata, resp);
        const uint64_t t1 = timer::wall_ms();
        const uint64_t latency_ms = t1 >= t0 ? (t1 - t0) : 0;
        if (rc != 0 || resp.status != params::http::STATUS_OK) {
            set_last_error(TokenErrorCode::HttpError, "http_error");
            log_warn("kraken_ws_auth", "token_fetch_failed",
                     "status=%ld latency_ms=%llu body=%.*s%s",
                     resp.status,
                     static_cast<unsigned long long>(latency_ms),
                     static_cast<int>(std::min<size_t>(resp.body.size(), 320)),
                     resp.body.data(),
                     resp.body.size() > 320 ? " <truncated>" : "");
            return false;
        }

        // Parse with simdjson DOM for simplicity (not hot path)
        auto parsed = json_helpers::try_parse(resp.body);
        if (!parsed) {
            set_last_error(TokenErrorCode::ParseError, "invalid_json");
            log_warn("kraken_ws_auth", "token_parse_error",
                     "latency_ms=%llu body=%.*s%s",
                     static_cast<unsigned long long>(latency_ms),
                     static_cast<int>(std::min<size_t>(resp.body.size(), 320)),
                     resp.body.data(),
                     resp.body.size() > 320 ? " <truncated>" : "");
            return false;
        }

        auto& j = *parsed;
        if (j.contains("error") && !j["error"].empty()) {
            std::string err = j["error"][0].get<std::string>();
            set_last_error(TokenErrorCode::ApiError, err);
            log_warn("kraken_ws_auth", "token_error", "latency_ms=%llu err=%s",
                     static_cast<unsigned long long>(latency_ms), err.c_str());
            return false;
        }
        if (!j.contains("result") || !j["result"].contains("token")) {
            set_last_error(TokenErrorCode::MissingToken, "missing_token");
            log_warn("kraken_ws_auth", "token_fetch_failed", "reason=missing_token latency_ms=%llu",
                     static_cast<unsigned long long>(latency_ms));
            return false;
        }

        std::string token = j["result"]["token"].get<std::string>();
        if (token.empty()) {
            set_last_error(TokenErrorCode::MissingToken, "empty_token");
            log_warn("kraken_ws_auth", "token_fetch_failed", "reason=empty_token latency_ms=%llu",
                     static_cast<unsigned long long>(latency_ms));
            return false;
        }

        const int64_t expire_ms = now_ms() +
            static_cast<int64_t>(params::venues::kraken::TOKEN_EXPIRE_SEC) * params::timing::MS_PER_SEC;

        publish_token(std::move(token), expire_ms);
        clear_last_error();
        log_warn("kraken_ws_auth", "token_fetch_ok", "latency_ms=%llu token_len=%zu expires_in=%ds",
                 static_cast<unsigned long long>(latency_ms),
                 token_view().view.size(),
                 params::venues::kraken::TOKEN_EXPIRE_SEC);
        return true;
    }

    void schedule_refresh() {
        bool expected = false;
        if (!refresh_running_.compare_exchange_strong(expected, true, std::memory_order_acq_rel)) {
            return;
        }
        if (refresh_thread_.joinable()) {
            refresh_thread_.join();
        }
        refresh_stop_.store(false, std::memory_order_relaxed);
        refresh_thread_ = std::thread([this]() { refresh_loop(); });
    }

    void cancel_refresh() {
        refresh_stop_.store(true, std::memory_order_relaxed);
        refresh_cv_.notify_all();
        if (refresh_thread_.joinable()) {
            refresh_thread_.join();
        }
        refresh_running_.store(false, std::memory_order_relaxed);
    }

    [[nodiscard]] KrakenTokenView token_view() const {
        auto ptr = std::atomic_load_explicit(&token_, std::memory_order_acquire);
        if (!ptr || ptr->empty()) return {};
        return {ptr, std::string_view(*ptr)};
    }

    [[nodiscard]] bool has_valid_token() const {
        auto ptr = std::atomic_load_explicit(&token_, std::memory_order_acquire);
        if (!ptr || ptr->empty()) return false;
        return now_ms() < token_expire_time_ms_.load(std::memory_order_acquire);
    }

    [[nodiscard]] TokenErrorCode last_error_code() const {
        return static_cast<TokenErrorCode>(last_error_code_.load(std::memory_order_relaxed));
    }

    [[nodiscard]] std::string last_error_detail() const {
        std::lock_guard<std::mutex> lock(last_error_mtx_);
        return last_error_detail_;
    }

    [[nodiscard]] int64_t token_expires_in_ms() const {
        auto ptr = std::atomic_load_explicit(&token_, std::memory_order_acquire);
        if (!ptr || ptr->empty()) return 0;
        int64_t remaining = token_expire_time_ms_.load(std::memory_order_acquire) - now_ms();
        return remaining > 0 ? remaining : 0;
    }

    void clear() {
        std::atomic_store_explicit(&token_, std::shared_ptr<const std::string>{}, std::memory_order_release);
        token_expire_time_ms_.store(0, std::memory_order_release);
    }

private:
    static int64_t now_ms() {
        return static_cast<int64_t>(std::chrono::duration_cast<std::chrono::milliseconds>(
            std::chrono::system_clock::now().time_since_epoch()).count());
    }

    void refresh_loop() {
        while (!refresh_stop_.load(std::memory_order_relaxed)) {
            {
                std::unique_lock<std::mutex> lock(refresh_mtx_);
                auto refresh_delay = std::chrono::minutes(params::venues::kraken::TOKEN_REFRESH_MIN);
                if (refresh_cv_.wait_for(lock, refresh_delay, [this]() {
                        return refresh_stop_.load(std::memory_order_relaxed);
                    })) {
                    break;
                }
            }
            if (refresh_stop_.load(std::memory_order_relaxed)) break;
            if (fetch_ws_token()) {
                continue;
            }
            log_event("kraken_ws_auth", "token_refresh_failed", "will retry");
            {
                std::unique_lock<std::mutex> lock(refresh_mtx_);
                auto retry_delay = std::chrono::seconds(params::venues::kraken::TOKEN_RETRY_SEC);
                if (refresh_cv_.wait_for(lock, retry_delay, [this]() {
                        return refresh_stop_.load(std::memory_order_relaxed);
                    })) {
                    break;
                }
            }
            if (refresh_stop_.load(std::memory_order_relaxed)) break;
            (void)fetch_ws_token();
        }
    }

    void publish_token(std::string token, int64_t expire_ms) {
        auto ptr = std::make_shared<const std::string>(std::move(token));
        std::atomic_store_explicit(&token_, std::move(ptr), std::memory_order_release);
        token_expire_time_ms_.store(expire_ms, std::memory_order_release);
    }

    void set_last_error(TokenErrorCode code, std::string_view detail) {
        last_error_code_.store(static_cast<int>(code), std::memory_order_relaxed);
        std::lock_guard<std::mutex> lock(last_error_mtx_);
        last_error_detail_.assign(detail);
    }

    void clear_last_error() {
        last_error_code_.store(static_cast<int>(TokenErrorCode::None), std::memory_order_relaxed);
        std::lock_guard<std::mutex> lock(last_error_mtx_);
        last_error_detail_.clear();
    }

    std::string api_key_;
    std::string api_secret_;
    std::string rest_url_;

    std::shared_ptr<const std::string> token_{};
    std::atomic<int64_t> token_expire_time_ms_{0};
    std::atomic<bool> refresh_running_{false};
    std::atomic<bool> refresh_stop_{false};
    std::mutex refresh_mtx_;
    std::condition_variable refresh_cv_;
    std::thread refresh_thread_;

    std::atomic<int> last_error_code_{0};
    mutable std::mutex last_error_mtx_;
    std::string last_error_detail_;
};

} // namespace adapter
