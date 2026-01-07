#include "websocket/ws_client_async.h"
#include "utils/timer.h"
#include "utils/logger.h"
#include "core/config/params.h"
#include <regex>
#include <random>
#include <thread>

static int bounded_backoff_ms(int attempt, int min_ms, int max_ms) {
    int base = min_ms * (1 << std::min(attempt, params::network::BACKOFF_EXPONENT_MAX));
    if (base > max_ms) base = max_ms;
    static thread_local std::mt19937 rng(std::random_device{}());
    std::uniform_real_distribution<double> dist(params::network::BACKOFF_JITTER_MIN,
                                                 params::network::BACKOFF_JITTER_MAX);
    return (int)(base * dist(rng));
}

WsClientAsync::WsClientAsync(boost::asio::io_context& ioc,
                             const std::string& url,
                             MessageCb on_msg,
                             ErrorCb on_err)
    : ioc_(ioc)
    , strand_(boost::asio::make_strand(ioc))
    , resolver_(strand_)
    , ssl_ctx_(boost::asio::ssl::context::tlsv12_client)
    , ping_timer_(strand_)
    , reconnect_timer_(strand_)
    , sub_delay_timer_(strand_)
    , url_(url)
    , on_msg_(on_msg)
    , on_err_(on_err)
{
    // Parse URL: wss?://host:port/path (path is optional)
    std::regex re(R"(wss?://([^/:]+)(?::([0-9]+))?(/.*)?)");  // Path is optional
    std::smatch m;
    if (std::regex_match(url_, m, re)) {
        host_ = m[1];
        port_ = m[2].matched ? std::string(m[2]) : std::string("443");
        target_ = m[3].matched ? std::string(m[3]) : std::string("/");
        use_ssl_ = (url_.rfind("wss://", 0) == 0);
    }

    ssl_ctx_.set_default_verify_paths();

    // Force HTTP/1.1 via ALPN - WebSocket requires HTTP/1.1, not HTTP/2
    // ALPN protocol format: length byte + protocol name
    static const unsigned char alpn_protos[] = {8, 'h', 't', 't', 'p', '/', '1', '.', '1'};
    SSL_CTX_set_alpn_protos(ssl_ctx_.native_handle(), alpn_protos, sizeof(alpn_protos));

    // HFT: Pre-allocate read buffer to avoid hot-path reallocation
    buffer_.reserve(params::buffers::WS_READ_BUFFER);
}

WsClientAsync::~WsClientAsync() {
    // Just set flag - io_context should be stopped before destructor
    running_.store(false, std::memory_order_relaxed);
}

void WsClientAsync::start() {
    if (host_.empty()) {
        if (on_err_) on_err_("ws_client_async: invalid URL");
        return;
    }
    running_.store(true, std::memory_order_relaxed);
    retry_count_ = 0;
    do_resolve();
}

void WsClientAsync::stop() {
    running_.store(false, std::memory_order_release);

    // Post cleanup to strand to avoid race with async handlers
    boost::asio::post(strand_, [self = shared_from_this()]() {
        // Cancel timers - now safe on strand
        self->ping_timer_.cancel();
        self->reconnect_timer_.cancel();
        self->sub_delay_timer_.cancel();

        // Close connections - safe on strand, no race with handlers
        boost::beast::error_code ec;
        if (self->ws_ssl_) {
            boost::beast::get_lowest_layer(*self->ws_ssl_).cancel();
            self->ws_ssl_->close(boost::beast::websocket::close_code::normal, ec);
        }
        if (self->ws_plain_) {
            self->ws_plain_->next_layer().cancel();
            self->ws_plain_->close(boost::beast::websocket::close_code::normal, ec);
        }

        // Clear write state on strand
        self->write_queue_.clear();
        self->write_in_flight_ = false;
    });
}

void WsClientAsync::do_resolve() {
    resolver_.async_resolve(
        host_, port_,
        boost::beast::bind_front_handler(
            &WsClientAsync::on_resolve,
            shared_from_this()));
}

void WsClientAsync::on_resolve(boost::beast::error_code ec,
                                boost::asio::ip::tcp::resolver::results_type results) {
    if (ec) [[unlikely]] {
        handle_error("resolve", ec);
        return;
    }
    do_connect(results);
}

void WsClientAsync::do_connect(boost::asio::ip::tcp::resolver::results_type results) {
    if (use_ssl_) {
        ws_ssl_ = std::make_unique<boost::beast::websocket::stream<
            boost::beast::ssl_stream<boost::beast::tcp_stream>>>(strand_, ssl_ctx_);

        // Set timeout
        boost::beast::get_lowest_layer(*ws_ssl_).expires_after(std::chrono::seconds(params::network::WS_CONNECT_TIMEOUT_SEC));

        boost::beast::get_lowest_layer(*ws_ssl_).async_connect(
            results,
            boost::beast::bind_front_handler(
                &WsClientAsync::on_connect,
                shared_from_this()));
    } else {
        ws_plain_ = std::make_unique<boost::beast::websocket::stream<
            boost::beast::tcp_stream>>(strand_);

        ws_plain_->next_layer().expires_after(std::chrono::seconds(params::network::WS_CONNECT_TIMEOUT_SEC));

        ws_plain_->next_layer().async_connect(
            results,
            boost::beast::bind_front_handler(
                &WsClientAsync::on_connect,
                shared_from_this()));
    }
}

void WsClientAsync::on_connect(boost::beast::error_code ec,
                                boost::asio::ip::tcp::resolver::results_type::endpoint_type ep) {
    (void)ep;
    if (ec) [[unlikely]] {
        handle_error("connect", ec);
        return;
    }

    // ==========================================================================
    // HFT Socket Optimizations (based on best practices)
    // ==========================================================================
    // Sources: Boost.Asio docs, Stack Overflow HFT threads, kernel tuning guides
    boost::system::error_code opt_ec;

    if (use_ssl_) {
        auto& socket = boost::beast::get_lowest_layer(*ws_ssl_).socket();

        // 1. TCP_NODELAY - Disable Nagle's algorithm (critical for low latency)
        socket.set_option(boost::asio::ip::tcp::no_delay(true), opt_ec);

        // 2. SO_RCVBUF - Increase receive buffer for burst handling
        socket.set_option(boost::asio::socket_base::receive_buffer_size(params::buffers::SO_RCVBUF_SIZE), opt_ec);

        // 3. SO_SNDBUF - Increase send buffer for order batching
        socket.set_option(boost::asio::socket_base::send_buffer_size(params::buffers::SO_SNDBUF_SIZE), opt_ec);

        // 4. SO_KEEPALIVE - Detect dead connections faster
        socket.set_option(boost::asio::socket_base::keep_alive(true), opt_ec);

        // 5. TCP_QUICKACK - Disable delayed ACKs for lower latency (Linux only)
        //    Saves 20-40ms per message by sending ACKs immediately
#ifdef __linux__
        int quickack = 1;
        setsockopt(socket.native_handle(), IPPROTO_TCP, TCP_QUICKACK, &quickack, sizeof(quickack));
#endif
    } else {
        auto& socket = ws_plain_->next_layer().socket();
        socket.set_option(boost::asio::ip::tcp::no_delay(true), opt_ec);
        socket.set_option(boost::asio::socket_base::receive_buffer_size(params::buffers::SO_RCVBUF_SIZE), opt_ec);
        socket.set_option(boost::asio::socket_base::send_buffer_size(params::buffers::SO_SNDBUF_SIZE), opt_ec);
        socket.set_option(boost::asio::socket_base::keep_alive(true), opt_ec);

        // TCP_QUICKACK for plain socket (Linux only)
#ifdef __linux__
        int quickack = 1;
        setsockopt(socket.native_handle(), IPPROTO_TCP, TCP_QUICKACK, &quickack, sizeof(quickack));
#endif
    }

    if (use_ssl_) {
        do_ssl_handshake();
    } else {
        do_ws_handshake();
    }
}

void WsClientAsync::do_ssl_handshake() {
    // Set SNI
    if (!SSL_set_tlsext_host_name(ws_ssl_->next_layer().native_handle(), host_.c_str())) [[unlikely]] {
        handle_error("ssl_sni", boost::beast::error_code(
            static_cast<int>(::ERR_get_error()),
            boost::asio::error::get_ssl_category()));
        return;
    }

    boost::beast::get_lowest_layer(*ws_ssl_).expires_after(std::chrono::seconds(params::network::WS_CONNECT_TIMEOUT_SEC));

    ws_ssl_->next_layer().async_handshake(
        boost::asio::ssl::stream_base::client,
        boost::beast::bind_front_handler(
            &WsClientAsync::on_ssl_handshake,
            shared_from_this()));
}

void WsClientAsync::on_ssl_handshake(boost::beast::error_code ec) {
    if (ec) [[unlikely]] {
        handle_error("ssl_handshake", ec);
        return;
    }
    do_ws_handshake();
}

void WsClientAsync::do_ws_handshake() {
    // Set WebSocket options - use infinite idle timeout for HFT
    boost::beast::websocket::stream_base::timeout ws_timeout;
    ws_timeout.handshake_timeout = std::chrono::seconds(params::network::WS_CONNECT_TIMEOUT_SEC);
    ws_timeout.idle_timeout = boost::beast::websocket::stream_base::none();  // No idle timeout!
    ws_timeout.keep_alive_pings = true;

    // Optional: Enable permessage-deflate compression (negotiated at handshake)
    // Reduces bandwidth for JSON but adds CPU overhead
    boost::beast::websocket::permessage_deflate pmd;
    pmd.client_enable = compression_enabled_;
    pmd.server_enable = compression_enabled_;
    if (compression_enabled_) {
        pmd.compLevel = params::tuning::ZLIB_LEVEL;     // Fastest compression (minimize CPU latency)
        pmd.memLevel = params::tuning::ZLIB_MEM_LEVEL;  // Lower memory usage
    }

    if (use_ssl_) {
        ws_ssl_->set_option(pmd);
        ws_ssl_->set_option(ws_timeout);
        ws_ssl_->set_option(boost::beast::websocket::stream_base::decorator(
            [](boost::beast::websocket::request_type& req) {
                req.set(boost::beast::http::field::user_agent, "ws_client_async");
            }));

        // Pong callback for RTT measurement
        ws_ssl_->control_callback([this](boost::beast::websocket::frame_type kind,
                                          boost::beast::string_view) {
            if (kind == boost::beast::websocket::frame_type::pong) {
                uint64_t t = timer::mono_ms();
                uint64_t lp = last_ping_ms_.load(std::memory_order_relaxed);
                if (lp != 0 && t >= lp)
                    last_pong_rtt_ms_.store(t - lp, std::memory_order_relaxed);
            }
        });

        auto ep = boost::beast::get_lowest_layer(*ws_ssl_).socket().remote_endpoint();
        std::string host_header = host_ + ':' + std::to_string(ep.port());

        ws_ssl_->async_handshake(
            host_header, target_,
            boost::beast::bind_front_handler(
                &WsClientAsync::on_ws_handshake,
                shared_from_this()));
    } else {
        ws_plain_->set_option(pmd);
        ws_plain_->set_option(ws_timeout);
        ws_plain_->set_option(boost::beast::websocket::stream_base::decorator(
            [](boost::beast::websocket::request_type& req) {
                req.set(boost::beast::http::field::user_agent, "ws_client_async");
            }));

        ws_plain_->control_callback([this](boost::beast::websocket::frame_type kind,
                                            boost::beast::string_view) {
            if (kind == boost::beast::websocket::frame_type::pong) {
                uint64_t t = timer::mono_ms();
                uint64_t lp = last_ping_ms_.load(std::memory_order_relaxed);
                if (lp != 0 && t >= lp)
                    last_pong_rtt_ms_.store(t - lp, std::memory_order_relaxed);
            }
        });

        auto ep = ws_plain_->next_layer().socket().remote_endpoint();
        std::string host_header = host_ + ':' + std::to_string(ep.port());

        ws_plain_->async_handshake(
            host_header, target_,
            boost::beast::bind_front_handler(
                &WsClientAsync::on_ws_handshake,
                shared_from_this()));
    }
}

void WsClientAsync::on_ws_handshake(boost::beast::error_code ec) {
    if (ec) [[unlikely]] {
        handle_error("ws_handshake", ec);
        return;
    }

    // Reset retry count on successful connection
    retry_count_ = 0;

    // Invoke on_connect callback if set
    if (on_connect_cb_) {
        on_connect_cb_();
    }

    // Start ping timer if enabled
    if (ping_interval_sec_ > 0) {
        start_ping_timer();
    }

    // Start reading immediately, then send subscriptions with async delays
    // This keeps the read loop alive during subscription phase
    do_read();

    // Send subscriptions (async delay per message, no io_context blocking)
    send_subscriptions();
}

void WsClientAsync::send_subscriptions() {
    // Copy payloads for async sending (we can't hold the lock during async ops)
    {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        pending_subs_ = write_payloads_;
    }
    sub_send_idx_ = 0;

    if (pending_subs_.empty()) {
        return;
    }

    // Start sending first subscription
    send_next_subscription();
}

void WsClientAsync::send_next_subscription() {
    if (!running_.load(std::memory_order_relaxed) || sub_send_idx_ >= pending_subs_.size()) {
        // All subscriptions sent (do_read already running)
        pending_subs_.clear();
        sub_send_idx_ = 0;
        return;
    }

    // No logging here - fprintf blocks io_context
    const std::string& msg = pending_subs_[sub_send_idx_];
    enqueue_write(msg, [self = shared_from_this()](boost::beast::error_code ec) {
        self->on_subscription_sent(ec);
    });
}

void WsClientAsync::on_subscription_sent(boost::beast::error_code ec) {
    if (ec) [[unlikely]] {
        pending_subs_.clear();
        sub_send_idx_ = 0;
        return;
    }

    ++sub_send_idx_;

    // Check if more subscriptions to send
    if (sub_send_idx_ < pending_subs_.size()) {
        if (sub_delay_ms_ > 0) {
            sub_delay_timer_.expires_after(std::chrono::milliseconds(sub_delay_ms_));
            sub_delay_timer_.async_wait(
                boost::beast::bind_front_handler(
                    &WsClientAsync::on_sub_delay,
                    shared_from_this()));
            return;
        }
        // Send next subscription (with or without delay)
        send_next_subscription();
    } else {
        pending_subs_.clear();
        sub_send_idx_ = 0;
    }
}

void WsClientAsync::on_sub_delay(boost::beast::error_code ec) {
    if (ec == boost::asio::error::operation_aborted)
        return;
    send_next_subscription();
}

void WsClientAsync::do_read() {
    // Per-connection read counter (thread-safe instance tracking)
    ++read_count_;

    if (!running_.load(std::memory_order_relaxed)) {
        return;
    }

    if (use_ssl_) {
        // No timeout on async read - let it wait indefinitely
        boost::beast::get_lowest_layer(*ws_ssl_).expires_never();

        ws_ssl_->async_read(
            buffer_,
            boost::beast::bind_front_handler(
                &WsClientAsync::on_read,
                shared_from_this()));
    } else {
        ws_plain_->next_layer().expires_never();

        ws_plain_->async_read(
            buffer_,
            boost::beast::bind_front_handler(
                &WsClientAsync::on_read,
                shared_from_this()));
    }
}

void WsClientAsync::on_read(boost::beast::error_code ec, std::size_t bytes_transferred) {
    if (bytes_transferred == 0) [[unlikely]] {
        buffer_.consume(buffer_.size());
        do_read();
        return;
    }
    if (ec == boost::beast::websocket::error::closed) [[unlikely]] {
        if (running_.load(std::memory_order_relaxed)) {
            schedule_reconnect();
        }
        return;
    }

    if (ec) [[unlikely]] {
        handle_error("read", ec);
        return;
    }

    // Check message size limit
    if (max_message_bytes_ > 0 && buffer_.size() > max_message_bytes_) [[unlikely]] {
        if (on_err_) {
            char buf[params::buffers::WS_TEMP_BUFFER_SMALL];
            snprintf(buf, sizeof(buf), "ws_client_async: drop message size=%zu limit=%zu",
                     (size_t)buffer_.size(), max_message_bytes_);
            on_err_(buf);
        }
        buffer_.consume(buffer_.size());
        do_read();
        return;
    }

    if (buffer_.size() == 0) { do_read(); return; }

    bool got_text = true;
    bool msg_done = true;
    if (use_ssl_ && ws_ssl_) {
        got_text = ws_ssl_->got_text();
        msg_done = ws_ssl_->is_message_done();
    } else if (ws_plain_) {
        got_text = ws_plain_->got_text();
        msg_done = ws_plain_->is_message_done();
    }
    if (!got_text || !msg_done) [[unlikely]] {
        buffer_.consume(buffer_.size());
        do_read();
        return;
    }

    // ZERO-COPY: Pass string_view directly into buffer
    // WARNING: Only valid during this callback!
    if (on_msg_) {
        try {
            auto data = buffer_.data();
            std::string_view sv(static_cast<const char*>(data.data()), data.size());
            on_msg_(sv);
        } catch (...) {
            if (on_err_) on_err_("ws_client_async: on_msg exception");
        }
    }

    buffer_.consume(buffer_.size());

    // Continue reading
    do_read();
}

void WsClientAsync::start_ping_timer() {
    ping_timer_.expires_after(std::chrono::seconds(ping_interval_sec_));
    ping_timer_.async_wait(
        boost::beast::bind_front_handler(
            &WsClientAsync::on_ping_timer,
            shared_from_this()));
}

void WsClientAsync::on_ping_timer(boost::beast::error_code ec) {
    if (ec == boost::asio::error::operation_aborted)
        return;

    if (!running_.load(std::memory_order_relaxed))
        return;

    // Send ping
    last_ping_ms_.store(timer::mono_ms(), std::memory_order_relaxed);
    boost::beast::websocket::ping_data pd;

    if (use_ssl_ && ws_ssl_) {
        ws_ssl_->async_ping(pd, [](boost::beast::error_code) {});
    } else if (ws_plain_) {
        ws_plain_->async_ping(pd, [](boost::beast::error_code) {});
    }

    // Optional app-level ping (text/JSON)
    AppPingCb app_cb;
    std::string app_msg;
    {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        app_cb = app_ping_cb_;
        app_msg = app_ping_payload_;
    }
    if (app_cb) {
        app_msg = app_cb();
    }
    if (!app_msg.empty()) {
        enqueue_write(app_msg, nullptr);
    }

    // Schedule next ping
    start_ping_timer();
}

void WsClientAsync::handle_error(const std::string& context, boost::beast::error_code ec) {
    if (!running_.load(std::memory_order_relaxed))
        return;

    if (on_err_) {
        // HFT: Stack-allocated buffer instead of std::string concatenation
        char buf[params::buffers::ERROR_BUFFER_SIZE];
        snprintf(buf, sizeof(buf), "ws_client_async %s: %s",
                 context.c_str(), ec.message().c_str());
        on_err_(buf);
    }

    schedule_reconnect();
}

void WsClientAsync::schedule_reconnect() {
    if (!running_.load(std::memory_order_relaxed))
        return;

    // Ensure all teardown and reconnect scheduling happens on the strand.
    boost::asio::post(strand_, [self = shared_from_this()]() {
        if (!self->running_.load(std::memory_order_relaxed))
            return;

        if (self->max_retries_ > 0 && self->retry_count_ >= self->max_retries_) {
            if (self->on_err_) self->on_err_("ws_client_async: max retries reached");
            return;
        }

        self->ping_timer_.cancel();
        self->sub_delay_timer_.cancel();
        self->reconnect_timer_.cancel();

        int sleep_ms = bounded_backoff_ms(self->retry_count_++, self->backoff_min_ms_, self->backoff_max_ms_);

        if (self->on_err_) {
            char buf[params::buffers::WS_TEMP_BUFFER_SMALL];
            snprintf(buf, sizeof(buf), "ws_client_async: reconnect in %dms (attempt %d)",
                     sleep_ms, self->retry_count_);
            self->on_err_(buf);
        }

        auto schedule_timer = [self, sleep_ms]() {
            self->reconnect_timer_.expires_after(std::chrono::milliseconds(sleep_ms));
            self->reconnect_timer_.async_wait([self](boost::beast::error_code ec) {
                if (ec == boost::asio::error::operation_aborted)
                    return;
                if (self->running_.load(std::memory_order_relaxed)) {
                    self->do_resolve();
                }
            });
        };

        auto finalize = [self, schedule_timer]() mutable {
            self->buffer_.consume(self->buffer_.size());
            self->write_queue_.clear();
            self->write_in_flight_ = false;
            schedule_timer();
        };

        if (self->use_ssl_ && self->ws_ssl_) {
            auto ws = std::move(self->ws_ssl_);
            boost::beast::get_lowest_layer(*ws).cancel();
            ws->async_close(
                boost::beast::websocket::close_code::normal,
                [self, ws = std::move(ws), finalize](boost::beast::error_code) mutable {
                    finalize();
                });
            return;
        }

        if (self->ws_plain_) {
            auto ws = std::move(self->ws_plain_);
            ws->next_layer().cancel();
            ws->async_close(
                boost::beast::websocket::close_code::normal,
                [self, ws = std::move(ws), finalize](boost::beast::error_code) mutable {
                    finalize();
                });
            return;
        }

        finalize();
    });
}

void WsClientAsync::do_close() {
    if (use_ssl_ && ws_ssl_) {
        ws_ssl_->async_close(
            boost::beast::websocket::close_code::normal,
            [](boost::beast::error_code) {});
    } else if (ws_plain_) {
        ws_plain_->async_close(
            boost::beast::websocket::close_code::normal,
            [](boost::beast::error_code) {});
    }
}

bool WsClientAsync::send(std::string msg) {
    // Only check atomic flag outside strand - pointer check moved inside strand
    // to avoid race condition where pointers are reset between check and post
    if (!running_.load(std::memory_order_relaxed)) return false;

    // Post to strand to ensure thread safety
    // Pointer validity is checked inside do_send() on the strand
    // Move msg into lambda to avoid copy (callers passing rvalues get zero-copy)
    boost::asio::post(strand_, [self = shared_from_this(), msg = std::move(msg)]() {
        self->do_send(msg, nullptr);
    });
    return true;  // Message queued, actual send status unknown until callback
}

void WsClientAsync::send_async(std::string msg, SendCb on_done) {
    // Only check atomic flag outside strand - pointer check moved inside strand
    // to avoid race condition where pointers are reset between check and post
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return;
    }

    // Post to strand to ensure thread safety
    // Pointer validity is checked inside do_send() on the strand
    // Move msg into lambda to avoid copy (callers passing rvalues get zero-copy)
    boost::asio::post(strand_, [self = shared_from_this(), msg = std::move(msg), on_done]() {
        self->do_send(msg, on_done);
    });
}

void WsClientAsync::do_send(const std::string& msg, SendCb on_done) {
    WriteCb cb;
    if (on_done) {
        cb = [on_done](boost::beast::error_code ec) {
            on_done(!ec);
        };
    }
    enqueue_write(msg, cb);
}

void WsClientAsync::enqueue_write(const std::string& msg, WriteCb cb) {
    if (msg.empty()) {
        if (cb) cb(boost::asio::error::operation_aborted);
        return;
    }
    write_queue_.push_back(WriteReq{msg, cb});
    start_next_write();
}

void WsClientAsync::start_next_write() {
    if (write_in_flight_ || write_queue_.empty())
        return;

    write_in_flight_ = true;
    const auto& req = write_queue_.front();
    auto cb = req.cb;

    auto handler = [self = shared_from_this(), cb](boost::beast::error_code ec, std::size_t) {
        if (cb) cb(ec);
        self->on_write_complete(ec);
    };

    if (use_ssl_ && ws_ssl_) {
        ws_ssl_->async_write(boost::asio::buffer(req.msg), handler);
    } else if (ws_plain_) {
        ws_plain_->async_write(boost::asio::buffer(req.msg), handler);
    } else {
        handler(boost::asio::error::operation_aborted, 0);
    }
}

void WsClientAsync::on_write_complete(boost::beast::error_code ec) {
    write_in_flight_ = false;
    if (!write_queue_.empty())
        write_queue_.pop_front();

    if (ec) [[unlikely]] {
        write_queue_.clear();
        handle_error("write", ec);
        return;
    }

    if (!write_queue_.empty())
        start_next_write();
}
