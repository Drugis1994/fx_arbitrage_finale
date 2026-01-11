#pragma once
/**
 * ws_input_base.h - CRTP Base for Market Data Input Handlers
 *
 * Split from ws_base.h for modularity.
 *
 * Usage:
 *   class BinanceWsInput : public WsInputBase<BinanceWsInput> { ... };
 */

#include "websocket/ws_types.h"
#include <websocket/ws_client_async.h>
#include "symbol_cache.h"
#include "core/config/params.h"

#include <boost/asio/io_context.hpp>
#include <memory>
#include <string>
#include <string_view>
#include <vector>

namespace adapter {

// =============================================================================
// WsInputBase - CRTP Base for Market Data Input Handlers
// =============================================================================
/**
 * Base class for venue-specific market data WebSocket handlers.
 *
 * Derived class must implement:
 *   - void parse_message_impl(std::string_view msg)
 *   - std::string build_ws_url_impl() const
 *   - std::string build_subscribe_payload_impl(const std::vector<std::string>& symbols, int channels) const
 *   - void on_connect_impl() [optional]
 *   - void on_disconnect_impl() [optional]
 */
template <typename Derived>
class WsInputBase {
public:
    explicit WsInputBase(boost::asio::io_context& ioc)
        : ioc_(ioc) {}

    virtual ~WsInputBase() {
        disconnect();
    }

    // Non-copyable
    WsInputBase(const WsInputBase&) = delete;
    WsInputBase& operator=(const WsInputBase&) = delete;

    // ---------------------------------------------------------------------------
    // Configuration (call before connect)
    // ---------------------------------------------------------------------------
    void set_venue_id(int id) { venue_id_ = id; }
    int venue_id() const { return venue_id_; }

    // Enable permessage-deflate compression (reduces bandwidth ~70%, adds CPU cost)
    // Recommended for: Coinbase, OKX
    void set_compression_enabled(bool enabled) { compression_enabled_ = enabled; }

    // ---------------------------------------------------------------------------
    // Callbacks (call before connect)
    // ---------------------------------------------------------------------------
    void on_quote(QuoteCallback cb)   { cb_quote_ = std::move(cb); }
    void on_trade(TradeCallback cb)   { cb_trade_ = std::move(cb); }
    void on_depth(DepthCallback cb)   { cb_depth_ = std::move(cb); }
    void on_error(ErrorCallback cb)   { cb_error_ = std::move(cb); }
    void on_status(StatusCallback cb) { cb_status_ = std::move(cb); }

    // ---------------------------------------------------------------------------
    // Connection lifecycle
    // ---------------------------------------------------------------------------
    bool connect(const std::vector<std::string>& symbols, int channels) {
        if (stats_.connected.load(std::memory_order_relaxed)) {
            return true;
        }

        symbols_ = symbols;
        subscribed_channels_ = channels;

        // Build URL via derived class
        std::string url = static_cast<Derived*>(this)->build_ws_url_impl();

        // Create WebSocket client with message/error handlers in constructor
        ws_ = std::make_shared<WsClientAsync>(
            ioc_,
            url,
            [this](std::string_view msg) { handle_message(msg); },
            [this](std::string_view err) { handle_error(err); }
        );
        ws_->set_venue_id(venue_id_);

        // Enable compression if configured (reduces bandwidth ~70%, recommended for Coinbase/OKX)
        if (compression_enabled_) {
            ws_->set_compression_enabled(true);
        }

        // Set connect callback
        ws_->set_on_connect([this]() {
            handle_connect();
        });

        // Start connection
        ws_->start();

        return true;
    }

    void disconnect() {
        if (ws_) {
            ws_->stop();
            ws_.reset();
        }
        handle_disconnect();
    }

    bool is_connected() const {
        return stats_.connected.load(std::memory_order_relaxed);
    }

    // ---------------------------------------------------------------------------
    // Statistics
    // ---------------------------------------------------------------------------
    const WsStats& stats() const { return stats_; }
    uint64_t message_count() const { return stats_.msg_count.load(std::memory_order_relaxed); }
    uint64_t last_activity_ns() const { return stats_.last_activity_ns.load(std::memory_order_relaxed); }
    double messages_per_sec() const { return stats_.messages_per_sec(); }

    // ---------------------------------------------------------------------------
    // Symbol cache access
    // ---------------------------------------------------------------------------
    FastSymbolCache<params::buffers::WS_INPUT_SYMBOL_CACHE>& symbol_cache() { return sym_cache_; }
    const FastSymbolCache<params::buffers::WS_INPUT_SYMBOL_CACHE>& symbol_cache() const { return sym_cache_; }

protected:
    // ---------------------------------------------------------------------------
    // For derived classes to invoke callbacks
    // ---------------------------------------------------------------------------
    void emit_quote(const venue_quote_t& q) {
        if (cb_quote_) cb_quote_(q);
    }

    void emit_trade(const venue_trade_t& t) {
        if (cb_trade_) cb_trade_(t);
    }

    void emit_depth(const venue_depth_t& d) {
        if (cb_depth_) cb_depth_(d);
    }

    void emit_error(const char* msg) {
        stats_.on_error();
        if (cb_error_) cb_error_(venue_id_, msg);
    }

    // Zero-copy overload: stack buffer for null-termination
    void emit_error(std::string_view msg) {
        char buf[params::buffers::ERROR_BUFFER_SIZE];
        size_t len = std::min(msg.size(), sizeof(buf) - 1);
        std::memcpy(buf, msg.data(), len);
        buf[len] = '\0';
        emit_error(buf);
    }

    void emit_status(venue_conn_status_t status) {
        if (cb_status_) cb_status_(venue_id_, status);
    }

    // Access to WebSocket client
    WsClientAsync* ws() { return ws_.get(); }
    boost::asio::io_context& ioc() { return ioc_; }

    // Access to subscribed data
    const std::vector<std::string>& symbols() const { return symbols_; }
    int subscribed_channels() const { return subscribed_channels_; }

private:
    void handle_message(std::string_view msg) {
        stats_.on_message();
        // Dispatch to derived class
        static_cast<Derived*>(this)->parse_message_impl(msg);
    }

    void handle_error(std::string_view err) {
        emit_error(err);  // Zero-copy: uses string_view overload
    }

    void handle_connect() {
        stats_.on_connect();
        emit_status(VENUE_CONNECTED);

        // Send subscription message
        std::string payload = static_cast<Derived*>(this)->build_subscribe_payload_impl(symbols_, subscribed_channels_);
        if (!payload.empty()) {
            ws_->send(payload);
        }

        // Let derived class do additional setup
        if constexpr (requires { static_cast<Derived*>(this)->on_connect_impl(); }) {
            static_cast<Derived*>(this)->on_connect_impl();
        }
    }

    void handle_disconnect() {
        stats_.on_disconnect();
        emit_status(VENUE_DISCONNECTED);

        if constexpr (requires { static_cast<Derived*>(this)->on_disconnect_impl(); }) {
            static_cast<Derived*>(this)->on_disconnect_impl();
        }
    }

    // State
    boost::asio::io_context& ioc_;
    std::shared_ptr<WsClientAsync> ws_;
    int venue_id_{0};
    WsStats stats_;
    FastSymbolCache<params::buffers::WS_INPUT_SYMBOL_CACHE> sym_cache_;
    bool compression_enabled_{false};  // permessage-deflate

    // Callbacks
    QuoteCallback cb_quote_;
    TradeCallback cb_trade_;
    DepthCallback cb_depth_;
    ErrorCallback cb_error_;
    StatusCallback cb_status_;

    // Subscription state
    std::vector<std::string> symbols_;
    int subscribed_channels_{0};
};

} // namespace adapter
