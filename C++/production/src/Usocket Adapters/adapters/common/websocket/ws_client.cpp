#include "websocket/ws_client.h"
#include "utils/timer.h"
#include "core/config/params.h"
#include <regex>
#include <random>
#include <thread>
#include <boost/beast/http.hpp>

// Platform-specific socket tuning
#ifdef __linux__
#include <netinet/tcp.h>  // TCP_QUICKACK
#endif

WsClient::WsClient(const std::string &url, MessageCb on_msg, ErrorCb on_err)
    : url_(url), on_msg_(on_msg), on_err_(on_err)
{
    // Parse: ws[s]://host[:port][/path]
    std::regex re(R"(wss?://([^/:]+)(?::([0-9]+))?(/.*)?)");
    std::smatch m;
    if (std::regex_match(url_, m, re))
    {
        host_ = m[1];
        use_ssl_ = (url_.rfind("wss://", 0) == 0);
        port_ = m[2].matched ? std::string(m[2]) : (use_ssl_ ? "443" : "80");
        target_ = m[3].matched && !m[3].str().empty() ? std::string(m[3]) : "/";
    }
}

WsClient::~WsClient()
{
    stop();
}

static int bounded_backoff_ms(int attempt, int min_ms, int max_ms)
{
    int base = min_ms * (1 << std::min(attempt, params::network::BACKOFF_EXPONENT_MAX));
    if (base > max_ms)
        base = max_ms;
    // jitter 0.5x–1.0x
    static thread_local std::mt19937 rng(std::random_device{}());
    std::uniform_real_distribution<double> dist(params::network::BACKOFF_JITTER_MIN,
                                                 params::network::BACKOFF_JITTER_MAX);
    return (int)(base * dist(rng));
}

int WsClient::run()
{
    if (host_.empty())
    {
        if (on_err_)
            on_err_("ws_client: invalid URL");
        return -1;
    }
    running_.store(true, std::memory_order_relaxed);

    int attempt = 0;
    while (running_.load(std::memory_order_relaxed) &&
           (max_retries_ == 0 || attempt < max_retries_))
    {
        try
        {
            boost::asio::io_context ioc;

            // DNS caching: resolve once, reuse on reconnects (saves 1-100ms per reconnect)
            if (!endpoints_resolved_) {
                boost::asio::ip::tcp::resolver resolver{ioc};
                auto const results = resolver.resolve(host_, port_);
                cached_endpoints_.clear();
                for (const auto& r : results) {
                    cached_endpoints_.push_back(r.endpoint());
                }
                endpoints_resolved_ = true;
            }

            if (use_ssl_)
            {
                boost::asio::ssl::context ssl_ctx(boost::asio::ssl::context::tlsv12_client);
                ssl_ctx.set_default_verify_paths();
                ssl_ctx.set_verify_mode(boost::asio::ssl::verify_peer);
                auto ws = std::make_shared<boost::beast::websocket::stream<boost::beast::ssl_stream<boost::beast::tcp_stream>>>(ioc, ssl_ctx);
                // Use cached endpoints instead of resolving again
                boost::asio::connect(boost::beast::get_lowest_layer(*ws).socket(), cached_endpoints_);

                // HFT Socket Tuning (matches ws_client_async.cpp settings)
                auto& ssl_sock = boost::beast::get_lowest_layer(*ws).socket();
                // 1. TCP_NODELAY - Disable Nagle's algorithm (critical for low latency)
                ssl_sock.set_option(boost::asio::ip::tcp::no_delay(true));
                // 2. SO_RCVBUF - Increase receive buffer for market data bursts
                ssl_sock.set_option(boost::asio::socket_base::receive_buffer_size(params::buffers::SO_RCVBUF_SIZE));
                // 3. SO_SNDBUF - Increase send buffer for order batching
                ssl_sock.set_option(boost::asio::socket_base::send_buffer_size(params::buffers::SO_SNDBUF_SIZE));
                // 4. SO_KEEPALIVE - Detect dead connections faster
                ssl_sock.set_option(boost::asio::socket_base::keep_alive(true));
#ifdef __linux__
                // 5. TCP_QUICKACK - Disable delayed ACKs (Linux-only, saves 20-40ms)
                int quickack = 1;
                setsockopt(ssl_sock.native_handle(), IPPROTO_TCP, TCP_QUICKACK, &quickack, sizeof(quickack));
#endif
                auto ep = boost::beast::get_lowest_layer(*ws).socket().remote_endpoint();
                if (!SSL_set_tlsext_host_name(ws->next_layer().native_handle(), host_.c_str()))
                    throw boost::beast::system_error(
                        boost::system::error_code(
                            static_cast<int>(::ERR_get_error()),
                            boost::asio::error::get_ssl_category()),
                        "Failed to set SNI");
                ws->next_layer().handshake(boost::asio::ssl::stream_base::client);

                ws->set_option(boost::beast::websocket::stream_base::timeout::suggested(boost::beast::role_type::client));
                ws->set_option(boost::beast::websocket::stream_base::decorator(
                    [](boost::beast::websocket::request_type &req)
                    { req.set(boost::beast::http::field::user_agent, std::string("ws_client")); }));
                ws->control_callback([this](boost::beast::websocket::frame_type kind, boost::beast::string_view) {
                    if (kind == boost::beast::websocket::frame_type::pong)
                    {
                        uint64_t t = timer::mono_ms();
                        uint64_t lp = last_ping_ms_.load(std::memory_order_relaxed);
                        if (lp != 0 && t >= lp)
                            last_pong_rtt_ms_.store(t - lp, std::memory_order_relaxed);
                    }
                });
                ws->handshake(host_ + ':' + std::to_string(ep.port()), target_);
                for (const auto &msg : write_payloads_)
                    ws->write(boost::asio::buffer(msg));

                {
                    std::lock_guard<std::mutex> lock(cancel_mtx_);
                    // Use weak_ptr to avoid preventing destruction
                    std::weak_ptr<boost::beast::websocket::stream<boost::beast::ssl_stream<boost::beast::tcp_stream>>> ws_weak = ws;
                    cancel_fn_ = [ws_weak]() {
                        if (auto ws_locked = ws_weak.lock()) {
                            boost::beast::get_lowest_layer(*ws_locked).cancel();
                        }
                    };
                }

                uint64_t next_ping = ping_interval_sec_ > 0 ? timer::mono_ms() + (uint64_t)ping_interval_sec_ * params::timing::MS_PER_SEC : 0;
                while (running_.load(std::memory_order_relaxed))
                {
                    boost::beast::flat_buffer buffer;
                    if (ping_interval_sec_ > 0 && timer::mono_ms() >= next_ping)
                    {
                        boost::beast::websocket::ping_data pd;
                        last_ping_ms_.store(timer::mono_ms(), std::memory_order_relaxed);
                        ws->ping(pd);
                        next_ping = timer::mono_ms() + (uint64_t)ping_interval_sec_ * params::timing::MS_PER_SEC;
                    }
                    boost::beast::get_lowest_layer(*ws).expires_after(std::chrono::seconds(params::network::WS_READ_TIMEOUT_SEC));
                    boost::beast::error_code ec;
                    ws->read(buffer, ec);
                    if (ec == boost::beast::websocket::error::closed)
                        break;
                    if (ec == boost::asio::error::timed_out || ec == boost::asio::error::operation_aborted)
                        continue; // check running_ again
                    if (ec)
                        throw boost::beast::system_error(ec);
                    if (max_message_bytes_ > 0 && buffer.size() > max_message_bytes_)
                {
                    if (on_err_)
                    {
                        char buf[params::buffers::WS_TEMP_BUFFER_SMALL];
                        snprintf(buf, sizeof(buf), "ws_client: drop message size=%zu limit=%zu", (size_t)buffer.size(), max_message_bytes_);
                        on_err_(buf);
                    }
                    continue;
                }
                auto data = boost::beast::buffers_to_string(buffer.data());
                if (on_msg_)
                    on_msg_(data);
            }
            boost::beast::error_code ec;
            ws->close(boost::beast::websocket::close_code::normal, ec);
                {
                    std::lock_guard<std::mutex> lock(cancel_mtx_);
                    cancel_fn_ = nullptr;
                }
                return 0;
            }
            else
            {
                auto ws = std::make_shared<boost::beast::websocket::stream<boost::beast::tcp_stream>>(ioc);

                // Use cached endpoints (already resolved above)
                boost::asio::connect(ws->next_layer().socket(), cached_endpoints_);

                // HFT Socket Tuning (matches ws_client_async.cpp settings)
                auto& plain_sock = ws->next_layer().socket();
                // 1. TCP_NODELAY - Disable Nagle's algorithm (critical for low latency)
                plain_sock.set_option(boost::asio::ip::tcp::no_delay(true));
                // 2. SO_RCVBUF - Increase receive buffer for market data bursts
                plain_sock.set_option(boost::asio::socket_base::receive_buffer_size(params::buffers::SO_RCVBUF_SIZE));
                // 3. SO_SNDBUF - Increase send buffer for order batching
                plain_sock.set_option(boost::asio::socket_base::send_buffer_size(params::buffers::SO_SNDBUF_SIZE));
                // 4. SO_KEEPALIVE - Detect dead connections faster
                plain_sock.set_option(boost::asio::socket_base::keep_alive(true));
#ifdef __linux__
                // 5. TCP_QUICKACK - Disable delayed ACKs (Linux-only, saves 20-40ms)
                int quickack = 1;
                setsockopt(plain_sock.native_handle(), IPPROTO_TCP, TCP_QUICKACK, &quickack, sizeof(quickack));
#endif
                auto ep = ws->next_layer().socket().remote_endpoint();
                std::string host_header = host_ + ':' + std::to_string(ep.port());
                ws->set_option(boost::beast::websocket::stream_base::timeout::suggested(boost::beast::role_type::client));
                ws->set_option(boost::beast::websocket::stream_base::decorator(
                    [](boost::beast::websocket::request_type &req)
                    { req.set(boost::beast::http::field::user_agent, std::string("ws_client")); }));
                ws->control_callback([this](boost::beast::websocket::frame_type kind, boost::beast::string_view) {
                    if (kind == boost::beast::websocket::frame_type::pong)
                    {
                        uint64_t t = timer::mono_ms();
                        uint64_t lp = last_ping_ms_.load(std::memory_order_relaxed);
                        if (lp != 0 && t >= lp)
                            last_pong_rtt_ms_.store(t - lp, std::memory_order_relaxed);
                    }
                });
                ws->handshake(host_header, target_);

                for (const auto &msg : write_payloads_)
                    ws->write(boost::asio::buffer(msg));

                {
                    std::lock_guard<std::mutex> lock(cancel_mtx_);
                    // Use weak_ptr to avoid preventing destruction
                    std::weak_ptr<boost::beast::websocket::stream<boost::beast::tcp_stream>> ws_weak = ws;
                    cancel_fn_ = [ws_weak]() {
                        if (auto ws_locked = ws_weak.lock()) {
                            ws_locked->next_layer().cancel();
                        }
                    };
                }

                uint64_t next_ping = ping_interval_sec_ > 0 ? timer::mono_ms() + (uint64_t)ping_interval_sec_ * params::timing::MS_PER_SEC : 0;
                while (running_.load(std::memory_order_relaxed))
                {
                    boost::beast::flat_buffer buffer;
                    if (ping_interval_sec_ > 0 && timer::mono_ms() >= next_ping)
                    {
                        boost::beast::websocket::ping_data pd;
                        last_ping_ms_.store(timer::mono_ms(), std::memory_order_relaxed);
                        ws->ping(pd);
                        next_ping = timer::mono_ms() + (uint64_t)ping_interval_sec_ * params::timing::MS_PER_SEC;
                    }
                    ws->next_layer().expires_after(std::chrono::seconds(params::network::WS_READ_TIMEOUT_SEC));
                    boost::beast::error_code ec;
                    ws->read(buffer, ec);
                    if (ec == boost::beast::websocket::error::closed)
                        break;
                    if (ec == boost::asio::error::timed_out || ec == boost::asio::error::operation_aborted)
                        continue; // check running_
                    if (ec)
                        throw boost::beast::system_error(ec);
                    if (max_message_bytes_ > 0 && buffer.size() > max_message_bytes_)
                    {
                        if (on_err_)
                        {
                            char buf[params::buffers::WS_TEMP_BUFFER_SMALL];
                            snprintf(buf, sizeof(buf), "ws_client: drop message size=%zu limit=%zu", (size_t)buffer.size(), max_message_bytes_);
                            on_err_(buf);
                        }
                        continue;
                    }
                    auto data = boost::beast::buffers_to_string(buffer.data());
                    if (on_msg_)
                        on_msg_(data);
                }

                boost::beast::error_code ec;
                ws->close(boost::beast::websocket::close_code::normal, ec);
                {
                    std::lock_guard<std::mutex> lock(cancel_mtx_);
                    cancel_fn_ = nullptr;
                }
                return 0;
            }
        }
        catch (const std::exception &e)
        {
            // If stop() was requested, exit quickly without backoff.
            if (!running_.load(std::memory_order_relaxed))
            {
                {
                    std::lock_guard<std::mutex> lock(cancel_mtx_);
                    cancel_fn_ = nullptr;
                }
                break;
            }
            if (on_err_)
                on_err_(e.what());
            attempt++;
            int sleep_ms = bounded_backoff_ms(attempt, backoff_min_ms_, backoff_max_ms_);
            if (on_err_)
            {
                char buf[params::buffers::WS_TEMP_BUFFER_SMALL];
                snprintf(buf, sizeof(buf), "ws_client retry %d sleep=%dms", attempt, sleep_ms);
                on_err_(buf);
            }
            // If stop() was called while handling the error, exit without sleeping.
            if (!running_.load(std::memory_order_relaxed))
                break;
            std::this_thread::sleep_for(std::chrono::milliseconds(sleep_ms));
        }
    }
    return 0;
}

void WsClient::stop()
{
    // Set running flag first - the read loop will check this on timeout
    running_.store(false, std::memory_order_release);

    // Try to cancel the socket to wake up the read loop faster
    // Use a local copy to avoid holding the lock while calling cancel
    std::function<void()> fn;
    {
        std::lock_guard<std::mutex> lock(cancel_mtx_);
        fn = std::move(cancel_fn_);
        cancel_fn_ = nullptr;  // Clear to prevent double-call
    }

    // Call cancel if set - this should wake up the blocked read
    if (fn) {
        try {
            fn();
        } catch (...) {
            // Ignore exceptions during cancel - socket may already be closed
        }
    }
}
