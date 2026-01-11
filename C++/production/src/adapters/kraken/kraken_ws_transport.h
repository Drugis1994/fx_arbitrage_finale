#pragma once
/**
 * kraken_ws_transport.h - Thin WebSocket transport wrapper for Kraken WS v2
 */

#include <atomic>
#include <functional>
#include <memory>
#include <string>
#include <string_view>

#include "../../Usocket Adapters/kraken/kraken_ws_client_usocket.h"

namespace adapter {

class KrakenWsTransport {
public:
    using MessageCb = std::function<void(std::string_view)>;
    using ErrorCb = std::function<void(std::string_view)>;
    using ConnectCb = std::function<void()>;

    explicit KrakenWsTransport(std::string ws_url)
        : ws_url_(std::move(ws_url)) {}

    void set_venue_id(int id) { venue_id_ = id; }
    void set_ping_interval(int sec) { ping_interval_sec_ = sec; }
    void set_max_retries(int retries) { max_retries_ = retries; }
    void set_on_connect(ConnectCb cb) { on_connect_cb_ = std::move(cb); }

    void set_callbacks(MessageCb on_msg, ErrorCb on_err) {
        on_msg_ = std::move(on_msg);
        on_err_ = std::move(on_err);
    }

    void connect() {
        if (ws_) return;

        ws_ = std::make_shared<KrakenWsClientUsocket>();
        ws_->set_venue_id(venue_id_);
        ws_->set_ping_interval(ping_interval_sec_);
        ws_->set_max_retries(max_retries_);
        connected_.store(false, std::memory_order_relaxed);
        ws_->connect(
            ws_url_,
            [this]() {
                connected_.store(true, std::memory_order_relaxed);
                if (on_connect_cb_) on_connect_cb_();
            },
            [this](std::string_view msg) {
                if (on_msg_) on_msg_(msg);
            },
            [this](int /*code*/) {
                connected_.store(false, std::memory_order_relaxed);
            },
            [this](std::string_view err) {
                if (on_err_) on_err_(err);
            }
        );
    }

    void disconnect() {
        if (!ws_) return;
        ws_->close();
        ws_->stop();
        ws_.reset();
        connected_.store(false, std::memory_order_relaxed);
    }

    bool is_running() const {
        return ws_ && ws_->is_running();
    }

    bool is_connected() const {
        return connected_.load(std::memory_order_relaxed) && is_running();
    }

    bool send(std::string_view msg, KrakenWsClientUsocket::SendCb cb = nullptr) {
        if (!ws_) return false;
        return ws_->send_text(msg, std::move(cb));
    }

    bool send(std::string msg, KrakenWsClientUsocket::SendCb cb = nullptr) {
        if (!ws_) return false;
        if (!cb) {
            return ws_->send(std::move(msg));
        }
        if (!ws_->is_running()) {
            cb(false);
            return false;
        }
        ws_->send_async(std::move(msg), std::move(cb));
        return true;
    }

    KrakenWsClientUsocket* client() { return ws_.get(); }

private:
    std::string ws_url_;
    std::shared_ptr<KrakenWsClientUsocket> ws_;
    std::atomic<bool> connected_{false};
    int venue_id_{-1};
    int ping_interval_sec_{0};
    int max_retries_{0};

    MessageCb on_msg_;
    ErrorCb on_err_;
    ConnectCb on_connect_cb_;
};

} // namespace adapter
