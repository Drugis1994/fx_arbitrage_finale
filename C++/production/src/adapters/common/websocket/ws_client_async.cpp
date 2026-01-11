#include "websocket/ws_client_async.h"
#include "utils/timer.h"
#include "utils/logger.h"
#include "core/config/params.h"
#include "core/utils/ws_message_context.h"
#include <regex>
#include <random>
#include <thread>
#include <cstdlib>
#include <cstring>

static int bounded_backoff_ms(int attempt, int min_ms, int max_ms) {
    int base = min_ms * (1 << std::min(attempt, params::network::BACKOFF_EXPONENT_MAX));
    if (base > max_ms) base = max_ms;
    static thread_local std::mt19937 rng(std::random_device{}());
    std::uniform_real_distribution<double> dist(params::network::BACKOFF_JITTER_MIN,
                                                 params::network::BACKOFF_JITTER_MAX);
    return (int)(base * dist(rng));
}

static bool ws_verbose_enabled() {
    static int enabled = []() {
        const char* env = std::getenv("VERBOSE_WS");
        return (env && *env && *env != '0') ? 1 : 0;
    }();
    return enabled != 0;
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

    uint64_t mask = (kSendPoolSlots == 64)
        ? ~0ULL
        : ((1ULL << kSendPoolSlots) - 1ULL);
    send_pool_free_mask_.store(mask, std::memory_order_relaxed);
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
        self->clear_write_queue();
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

    // Optional: Enable permessage-deflate compression
    // Reduces bandwidth ~70% for JSON but adds CPU overhead
    // Recommended for: Coinbase, OKX (per their documentation)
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

    log_debug("ws_async", "send_subs", "host=%s pending=%zu", host_.c_str(), pending_subs_.size());

    if (pending_subs_.empty()) {
        // No subscriptions (do_read already started)
        log_debug("ws_async", "no_subs", "host=%s", host_.c_str());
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
        log_warn("ws_async", "sub_error", "at %zu/%zu: %s",
                 sub_send_idx_, pending_subs_.size(), ec.message().c_str());
        pending_subs_.clear();
        sub_send_idx_ = 0;
        return;
    }

    ++sub_send_idx_;
    // DIAGNOSTIC: Log subscription progress every 5 messages
    if (sub_send_idx_ % params::tuning::WS_SUB_PROGRESS_LOG_EVERY == 0 ||
        sub_send_idx_ == pending_subs_.size()) {
        log_debug("ws_async", "sub_sent", "%zu/%zu", sub_send_idx_, pending_subs_.size());
    }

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
        // All subscriptions sent - clean up (do_read already running)
        log_debug("ws_async", "subs_complete", NULL);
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
    uint64_t count = ++read_count_;

    // DIAGNOSTIC: Log every Nth read to track read loop progress (N = params::tuning::WS_MESSAGE_LOG_THRESHOLD)
    if (count % params::tuning::WS_MESSAGE_LOG_THRESHOLD == 0 ||
        count <= params::tuning::WS_MESSAGE_LOG_FIRST_N) {
        log_debug("ws_async", "do_read", "count=%llu", (unsigned long long)count);
    }

    // HOT PATH: No logging here - fprintf blocks io_context
    // Debug with VERBOSE_WS=1 environment variable only

    if (!running_.load(std::memory_order_relaxed)) {
        return;
    }

    const bool is_ssl = use_ssl_;
    bool ws_open = false;
    bool sock_open = false;
    if (is_ssl) {
        if (ws_ssl_) {
            ws_open = ws_ssl_->is_open();
            sock_open = boost::beast::get_lowest_layer(*ws_ssl_).socket().is_open();
        }
    } else {
        if (ws_plain_) {
            ws_open = ws_plain_->is_open();
            sock_open = boost::beast::get_lowest_layer(*ws_plain_).socket().is_open();
        }
    }
    if (ws_verbose_enabled()) {
        fprintf(stderr,
                "ws_async pre_read venue=%d ssl=%d ws_open=%d sock_open=%d running=%d\n",
                venue_id_, (int)is_ssl, (int)ws_open, (int)sock_open,
                (int)running_.load(std::memory_order_relaxed));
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
    const bool is_ssl = use_ssl_;
    bool have_ws = false;
    bool got_text = false;
    int fin = -1;
    int close_code = -1;
    if (is_ssl) {
        if (ws_ssl_) {
            have_ws = true;
            got_text = ws_ssl_->got_text();
            fin = ws_ssl_->is_message_done() ? 1 : 0;
            close_code = static_cast<int>(ws_ssl_->reason().code);
        }
    } else {
        if (ws_plain_) {
            have_ws = true;
            got_text = ws_plain_->got_text();
            fin = ws_plain_->is_message_done() ? 1 : 0;
            close_code = static_cast<int>(ws_plain_->reason().code);
        }
    }
    const char* opcode = have_ws ? (got_text ? "text" : "binary") : "unknown";
    if (ws_verbose_enabled()) {
        fprintf(stderr,
                "ws_async read_meta venue=%d opcode=%s fin=%d payload_size=%zu close_code=%d\n",
                venue_id_, opcode, fin, bytes_transferred, close_code);
    }

    // DIAGNOSTIC: Log WebSocket errors (temporary for debugging)
    if (ec == boost::beast::websocket::error::closed) [[unlikely]] {
        log_debug("ws_async", "closed", "by peer after %llu reads",
                  (unsigned long long)read_count_.load());
        if (running_.load(std::memory_order_relaxed)) {
            schedule_reconnect();
        }
        return;
    }

    if (ec) [[unlikely]] {
        log_warn("ws_async", "read_error", "after %llu reads: %s",
                 (unsigned long long)read_count_.load(), ec.message().c_str());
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

    // ZERO-COPY: Pass string_view directly into buffer
    // WARNING: Only valid during this callback!
    if (on_msg_) {
        try {
            const uint8_t ws_opcode = got_text ? 0x1 : 0x2;
            // Earliest user-space receive timestamp for this message (TSC cycles).
            ws_context::set_message_context(tsc_cycles(), ws_opcode);
            auto data = buffer_.data();
            std::string_view sv(static_cast<const char*>(data.data()), data.size());
            on_msg_(sv);
            ws_context::clear_message_context();
        } catch (const std::exception& e) {
            log_warn("ws_async", "on_msg_exception", "venue=%d host=%s err=%s",
                     venue_id_, host_.c_str(), e.what());
            ws_context::clear_message_context();
        } catch (...) {
            log_warn("ws_async", "on_msg_exception", "venue=%d host=%s err=unknown",
                     venue_id_, host_.c_str());
            ws_context::clear_message_context();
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

    if (max_retries_ > 0 && retry_count_ >= max_retries_) {
        if (on_err_) on_err_("ws_client_async: max retries reached");
        return;
    }

    // Clean up old connections
    ws_ssl_.reset();
    ws_plain_.reset();
    buffer_.consume(buffer_.size());
    sub_delay_timer_.cancel();
    clear_write_queue();
    write_in_flight_ = false;

    int sleep_ms = bounded_backoff_ms(retry_count_++, backoff_min_ms_, backoff_max_ms_);

    if (on_err_) {
        char buf[params::buffers::WS_TEMP_BUFFER_SMALL];
        snprintf(buf, sizeof(buf), "ws_client_async: reconnect in %dms (attempt %d)",
                 sleep_ms, retry_count_);
        on_err_(buf);
    }

    reconnect_timer_.expires_after(std::chrono::milliseconds(sleep_ms));
    reconnect_timer_.async_wait([self = shared_from_this()](boost::beast::error_code ec) {
        if (ec == boost::asio::error::operation_aborted)
            return;
        if (self->running_.load(std::memory_order_relaxed)) {
            self->do_resolve();
        }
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

bool WsClientAsync::send_view(std::string_view msg, SendCb on_done) {
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return false;
    }
    if (msg.empty()) {
        if (on_done) on_done(false);
        return false;
    }

    if (msg.size() > kSendPoolBufSize) {
        if (on_done) {
            send_async(std::string(msg), std::move(on_done));
            return true;
        }
        return send(std::string(msg));
    }

    int slot = acquire_pool_slot();
    if (slot < 0) {
        if (on_done) {
            send_async(std::string(msg), std::move(on_done));
            return true;
        }
        return send(std::string(msg));
    }

    std::memcpy(send_pool_[static_cast<size_t>(slot)].data, msg.data(), msg.size());
    const uint16_t len = static_cast<uint16_t>(msg.size());

    boost::asio::post(strand_, [self = shared_from_this(),
                                slot = static_cast<uint16_t>(slot),
                                len,
                                on_done = std::move(on_done)]() mutable {
        WriteCb cb;
        if (on_done) {
            cb = [on_done](boost::beast::error_code ec) {
                on_done(!ec);
            };
        }
        self->enqueue_write_pool(slot, len, std::move(cb));
    });
    return true;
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
    WriteReq req;
    req.cb = std::move(cb);
    req.msg = msg;
    write_queue_.push_back(std::move(req));
    start_next_write();
}

void WsClientAsync::enqueue_write_pool(uint16_t slot, uint16_t len, WriteCb cb) {
    if (len == 0) {
        release_pool_slot(slot);
        if (cb) cb(boost::asio::error::operation_aborted);
        return;
    }
    WriteReq req;
    req.cb = std::move(cb);
    req.pool_slot = slot;
    req.pool_len = len;
    req.from_pool = true;
    write_queue_.push_back(std::move(req));
    start_next_write();
}

void WsClientAsync::start_next_write() {
    if (write_in_flight_ || write_queue_.empty())
        return;

    write_in_flight_ = true;
    const auto& req = write_queue_.front();
    in_flight_from_pool_ = req.from_pool;
    if (req.from_pool) {
        in_flight_pool_slot_ = req.pool_slot;
    }
    auto cb = req.cb;

    auto handler = [self = shared_from_this(), cb](boost::beast::error_code ec, std::size_t) {
        if (cb) cb(ec);
        self->on_write_complete(ec);
    };

    if (use_ssl_ && ws_ssl_) {
        if (req.from_pool) {
            ws_ssl_->async_write(
                boost::asio::buffer(send_pool_[req.pool_slot].data, req.pool_len), handler);
        } else {
            ws_ssl_->async_write(boost::asio::buffer(req.msg), handler);
        }
    } else if (ws_plain_) {
        if (req.from_pool) {
            ws_plain_->async_write(
                boost::asio::buffer(send_pool_[req.pool_slot].data, req.pool_len), handler);
        } else {
            ws_plain_->async_write(boost::asio::buffer(req.msg), handler);
        }
    } else {
        handler(boost::asio::error::operation_aborted, 0);
    }
}

void WsClientAsync::on_write_complete(boost::beast::error_code ec) {
    write_in_flight_ = false;
    if (in_flight_from_pool_) {
        release_pool_slot(in_flight_pool_slot_);
        in_flight_from_pool_ = false;
    }
    if (!write_queue_.empty()) {
        write_queue_.pop_front();
    }

    if (ec) [[unlikely]] {
        clear_write_queue();
        handle_error("write", ec);
        return;
    }

    if (!write_queue_.empty())
        start_next_write();
}

void WsClientAsync::clear_write_queue() {
    bool skip_first = write_in_flight_;
    for (auto& req : write_queue_) {
        if (skip_first) {
            skip_first = false;
            continue;
        }
        if (req.from_pool) {
            release_pool_slot(req.pool_slot);
        }
    }
    write_queue_.clear();
}

int WsClientAsync::acquire_pool_slot() noexcept {
    uint64_t mask = send_pool_free_mask_.load(std::memory_order_acquire);
    while (mask != 0) {
        int slot = __builtin_ctzll(mask);
        uint64_t bit = 1ULL << static_cast<uint64_t>(slot);
        uint64_t new_mask = mask & ~bit;
        if (send_pool_free_mask_.compare_exchange_weak(mask, new_mask,
                                                       std::memory_order_acquire,
                                                       std::memory_order_relaxed)) {
            return slot;
        }
    }
    return -1;
}

void WsClientAsync::release_pool_slot(uint16_t slot) noexcept {
    send_pool_free_mask_.fetch_or(1ULL << slot, std::memory_order_release);
}
