#include "websocket/ws_client_async.h"

#include "auth/fast_base64.h"
#include "utils/timer.h"
#include "core/utils/ws_message_context.h"
#include "core/config/params.h"
#include "ws_constants.h"

#include "libusockets.h"
#include "internal/networking/bsd.h"

#include <openssl/sha.h>
#include <openssl/ssl.h>
#include <zlib.h>

#include <algorithm>
#include <chrono>
#include <cctype>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <thread>

namespace {

constexpr size_t kMaxWriteQueue = 1024;
constexpr size_t kMaxHandshakeLogLines = 6;
constexpr size_t kMaxHandshakeLogBytes = 200;

struct RandState {
    uint64_t s{0};
};

inline uint64_t splitmix64(uint64_t& x) {
    uint64_t z = (x += 0x9e3779b97f4a7c15ULL);
    z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9ULL;
    z = (z ^ (z >> 27)) * 0x94d049bb133111ebULL;
    return z ^ (z >> 31);
}

inline uint64_t fast_rand_u64() {
    thread_local RandState st{
        static_cast<uint64_t>(
            std::chrono::high_resolution_clock::now().time_since_epoch().count()) ^
        reinterpret_cast<uintptr_t>(&st)
    };
    return splitmix64(st.s);
}

inline uint32_t fast_rand_u32() {
    return static_cast<uint32_t>(fast_rand_u64());
}

int bounded_backoff_ms(int attempt, int min_ms, int max_ms) {
    int base = min_ms * (1 << std::min(attempt, params::network::BACKOFF_EXPONENT_MAX));
    if (base > max_ms) base = max_ms;
    double jitter = params::network::BACKOFF_JITTER_MIN +
        (params::network::BACKOFF_JITTER_MAX - params::network::BACKOFF_JITTER_MIN) *
        (static_cast<double>(fast_rand_u32()) / static_cast<double>(UINT32_MAX));
    return static_cast<int>(base * jitter);
}

struct ParsedUrl {
    std::string host;
    std::string port;
    std::string target;
    bool use_ssl{false};
};

bool parse_url(const std::string& url, ParsedUrl& out) {
    const std::string_view sv(url);
    const size_t scheme_end = sv.find("://");
    if (scheme_end == std::string_view::npos) return false;
    const std::string_view scheme = sv.substr(0, scheme_end);
    const std::string_view rest = sv.substr(scheme_end + 3);

    out.use_ssl = (scheme == "wss");
    if (!(scheme == "wss" || scheme == "ws")) return false;

    const size_t path_pos = rest.find('/');
    std::string_view hostport = (path_pos == std::string_view::npos) ? rest : rest.substr(0, path_pos);
    out.target = (path_pos == std::string_view::npos) ? "/" : std::string(rest.substr(path_pos));

    const size_t colon = hostport.find(':');
    if (colon == std::string_view::npos) {
        out.host.assign(hostport.data(), hostport.size());
        out.port = out.use_ssl ? "443" : "80";
    } else {
        out.host.assign(hostport.substr(0, colon).data(), colon);
        out.port.assign(hostport.substr(colon + 1).data(), hostport.size() - colon - 1);
    }
    return !out.host.empty();
}

std::string make_ws_key() {
    unsigned char key_bytes[16];
    uint64_t r1 = fast_rand_u64();
    uint64_t r2 = fast_rand_u64();
    std::memcpy(key_bytes, &r1, sizeof(r1));
    std::memcpy(key_bytes + sizeof(r1), &r2, sizeof(r2));
    std::string_view b64 = auth::base64_encode_fast(key_bytes, sizeof(key_bytes));
    return std::string(b64);
}

std::string compute_accept(const std::string& key) {
    static constexpr std::string_view kGuid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11";
    std::string input = key;
    input.append(kGuid.data(), kGuid.size());
    unsigned char sha1[SHA_DIGEST_LENGTH];
    SHA1(reinterpret_cast<const unsigned char*>(input.data()), input.size(), sha1);
    std::string_view b64 = auth::base64_encode_fast(sha1, sizeof(sha1));
    return std::string(b64);
}

inline bool iequals(std::string_view a, std::string_view b) {
    if (a.size() != b.size()) return false;
    for (size_t i = 0; i < a.size(); ++i) {
        char ca = static_cast<char>(std::tolower(a[i]));
        char cb = static_cast<char>(std::tolower(b[i]));
        if (ca != cb) return false;
    }
    return true;
}

std::string sanitize_log_text(std::string_view input, size_t max_bytes) {
    std::string out;
    out.reserve(std::min(max_bytes, input.size()));
    for (size_t i = 0; i < input.size() && out.size() < max_bytes; ++i) {
        unsigned char c = static_cast<unsigned char>(input[i]);
        if (c == '\r' || c == '\n') {
            out.push_back(' ');
        } else if (c >= 0x20 && c <= 0x7e) {
            out.push_back(static_cast<char>(c));
        } else {
            out.push_back('.');
        }
    }
    return out;
}

inline std::string_view trim(std::string_view sv) {
    size_t start = 0;
    while (start < sv.size() && (sv[start] == ' ' || sv[start] == '\t')) start++;
    size_t end = sv.size();
    while (end > start && (sv[end - 1] == ' ' || sv[end - 1] == '\t' || sv[end - 1] == '\r')) end--;
    return sv.substr(start, end - start);
}

} // namespace

struct TimerData {
    WsClientAsync* self{nullptr};
};

static WsClientAsync* self_from_socket(us_socket_t* s, int ssl) {
    auto* ctx = us_socket_context(ssl, s);
    if (!ctx) return nullptr;
    return *reinterpret_cast<WsClientAsync**>(us_socket_context_ext(ssl, ctx));
}

static void set_tcp_nodelay(us_socket_t* s, int ssl) {
    if (!s) return;
    if (ssl) {
        auto* ssl_handle = reinterpret_cast<SSL*>(us_socket_get_native_handle(1, s));
        if (ssl_handle) {
            int fd = SSL_get_fd(ssl_handle);
            if (fd >= 0) {
                bsd_socket_nodelay(fd, 1);
            }
        }
        return;
    }
    auto fd = static_cast<LIBUS_SOCKET_DESCRIPTOR>(
        reinterpret_cast<intptr_t>(us_socket_get_native_handle(0, s)));
    if (fd != LIBUS_SOCKET_ERROR) {
        bsd_socket_nodelay(fd, 1);
    }
}

us_socket_t* WsClientAsync::on_open_plain(us_socket_t* s, int /*is_client*/, char* /*ip*/, int /*ip_length*/) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->socket_ = s;
    set_tcp_nodelay(s, 0);
    self->handle_connected();
    return s;
}

us_socket_t* WsClientAsync::on_open_ssl(us_socket_t* s, int /*is_client*/, char* /*ip*/, int /*ip_length*/) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->socket_ = s;
    SSL* ssl_handle = reinterpret_cast<SSL*>(us_socket_get_native_handle(1, s));
    if (ssl_handle) {
        SSL_set_tlsext_host_name(ssl_handle, self->host_.c_str());
        SSL_set1_host(ssl_handle, self->host_.c_str());
    }
    set_tcp_nodelay(s, 1);
    self->handle_connected();
    return s;
}

us_socket_t* WsClientAsync::on_data_plain(us_socket_t* s, char* data, int length) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->on_data(data, static_cast<size_t>(length));
    return s;
}

us_socket_t* WsClientAsync::on_data_ssl(us_socket_t* s, char* data, int length) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->on_data(data, static_cast<size_t>(length));
    return s;
}

us_socket_t* WsClientAsync::on_writable_plain(us_socket_t* s) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->on_writable();
    return s;
}

us_socket_t* WsClientAsync::on_writable_ssl(us_socket_t* s) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->on_writable();
    return s;
}

us_socket_t* WsClientAsync::on_close_plain(us_socket_t* s, int /*code*/, void* /*reason*/) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->handle_closed();
    return s;
}

us_socket_t* WsClientAsync::on_close_ssl(us_socket_t* s, int /*code*/, void* /*reason*/) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->handle_closed();
    return s;
}

us_socket_t* WsClientAsync::on_connect_error_plain(us_socket_t* s, int code) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->handle_error("connect", code);
    self->schedule_reconnect();
    return s;
}

us_socket_t* WsClientAsync::on_connect_error_ssl(us_socket_t* s, int code) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->handle_error("connect", code);
    self->schedule_reconnect();
    return s;
}

WsClientAsync::WsClientAsync(boost::asio::io_context& ioc,
                             const std::string& url,
                             MessageCb on_msg,
                             ErrorCb on_err)
    : ioc_(ioc)
    , url_(url)
    , on_msg_(std::move(on_msg))
    , on_err_(std::move(on_err)) {
    ParsedUrl parsed;
    if (!parse_url(url_, parsed)) {
        if (on_err_) on_err_("ws_client_async: invalid url");
        return;
    }
    host_ = std::move(parsed.host);
    port_ = std::move(parsed.port);
    target_ = std::move(parsed.target);
    use_ssl_ = parsed.use_ssl;

    ping_interval_sec_ = ws::DEFAULT_PING_INTERVAL_SEC;
    backoff_min_ms_ = ws::INITIAL_BACKOFF_MS;
    backoff_max_ms_ = ws::MAX_BACKOFF_MS;
    max_message_bytes_ = ws::DEFAULT_MAX_MESSAGE_BYTES;
}

WsClientAsync::~WsClientAsync() {
    stop();
    if (inflate_state_) {
        auto* zs = static_cast<z_stream*>(inflate_state_);
        inflateEnd(zs);
        delete zs;
        inflate_state_ = nullptr;
    }
    if (deflate_state_) {
        auto* zs = static_cast<z_stream*>(deflate_state_);
        deflateEnd(zs);
        delete zs;
        deflate_state_ = nullptr;
    }
}

void WsClientAsync::start() {
    bool expected = false;
    if (!running_.compare_exchange_strong(expected, true, std::memory_order_acq_rel)) {
        return;
    }
    loop_thread_ = std::thread([self = shared_from_this()]() { self->run_loop(); });
}

void WsClientAsync::stop() {
    if (!running_.exchange(false, std::memory_order_acq_rel)) {
        return;
    }
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
    if (loop_thread_.joinable()) {
        loop_thread_.join();
    }
}

bool WsClientAsync::send(std::string msg) {
    if (!running_.load(std::memory_order_relaxed)) {
        return false;
    }
    enqueue_send(std::move(msg), nullptr, 0x1);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
    return true;
}

void WsClientAsync::send_async(std::string msg, SendCb on_done) {
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return;
    }
    enqueue_send(std::move(msg), std::move(on_done), 0x1);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
}

bool WsClientAsync::send_view(std::string_view msg, SendCb on_done) {
    return send_text(msg.data(), msg.size(), std::move(on_done));
}

bool WsClientAsync::send_text(const char* data, size_t len, SendCb on_done) {
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return false;
    }
    enqueue_send_data(data, len, std::move(on_done), 0x1);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
    return true;
}

bool WsClientAsync::send_binary(std::string msg) {
    if (!running_.load(std::memory_order_relaxed)) {
        return false;
    }
    enqueue_send(std::move(msg), nullptr, 0x2);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
    return true;
}

void WsClientAsync::send_binary_async(std::string msg, SendCb on_done) {
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return;
    }
    enqueue_send(std::move(msg), std::move(on_done), 0x2);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
}

bool WsClientAsync::send_binary_view(std::string_view msg, SendCb on_done) {
    return send_binary(msg.data(), msg.size(), std::move(on_done));
}

bool WsClientAsync::send_binary(const char* data, size_t len, SendCb on_done) {
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return false;
    }
    enqueue_send_data(data, len, std::move(on_done), 0x2);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
    return true;
}

void WsClientAsync::enqueue_send(std::string msg, SendCb cb, uint8_t opcode) {
    std::lock_guard<std::mutex> lock(write_mutex_);
    if (write_queue_.size() >= kMaxWriteQueue) {
        if (cb) cb(false);
        if (on_err_) on_err_("ws_client_async send_queue_overflow");
        return;
    }
    WriteReq req;
    req.set_payload(std::move(msg));
    const size_t msg_size = req.size();
    if (max_write_queue_bytes_ > 0 && (queued_bytes_ + msg_size) > max_write_queue_bytes_) {
        if (cb) cb(false);
        if (on_err_) {
            char buf[params::buffers::ERROR_BUFFER_SIZE];
            snprintf(buf, sizeof(buf),
                     "ws_client_async send_queue_overflow_bytes: queued=%zu limit=%zu",
                     queued_bytes_, max_write_queue_bytes_);
            on_err_(buf);
        }
        return;
    }
    req.cb = std::move(cb);
    req.opcode = opcode;
    queued_bytes_ += msg_size;
    write_queue_.push_back(std::move(req));
}

void WsClientAsync::enqueue_send_data(const char* data, size_t len, SendCb cb, uint8_t opcode) {
    std::lock_guard<std::mutex> lock(write_mutex_);
    if (write_queue_.size() >= kMaxWriteQueue) {
        if (cb) cb(false);
        if (on_err_) on_err_("ws_client_async send_queue_overflow");
        return;
    }
    if (max_write_queue_bytes_ > 0 && (queued_bytes_ + len) > max_write_queue_bytes_) {
        if (cb) cb(false);
        if (on_err_) {
            char buf[params::buffers::ERROR_BUFFER_SIZE];
            snprintf(buf, sizeof(buf),
                     "ws_client_async send_queue_overflow_bytes: queued=%zu limit=%zu",
                     queued_bytes_, max_write_queue_bytes_);
            on_err_(buf);
        }
        return;
    }
    WriteReq req;
    req.set_payload(data, len);
    req.cb = std::move(cb);
    req.opcode = opcode;
    queued_bytes_ += req.size();
    write_queue_.push_back(std::move(req));
}

void WsClientAsync::run_loop() {
    auto noop = [](us_loop_t*) {};
    us_loop_t* loop = us_create_loop(nullptr, [](us_loop_t* loop) {
        auto* self = *reinterpret_cast<WsClientAsync**>(us_loop_ext(loop));
        if (!self) return;
        if (!self->running_.load(std::memory_order_relaxed)) {
            if (self->ping_timer_) {
                us_timer_close(static_cast<us_timer_t*>(self->ping_timer_));
                self->ping_timer_ = nullptr;
            }
            if (self->reconnect_timer_) {
                us_timer_close(static_cast<us_timer_t*>(self->reconnect_timer_));
                self->reconnect_timer_ = nullptr;
            }
            if (self->sub_delay_timer_) {
                us_timer_close(static_cast<us_timer_t*>(self->sub_delay_timer_));
                self->sub_delay_timer_ = nullptr;
            }
            if (self->rotation_timer_) {
                us_timer_close(static_cast<us_timer_t*>(self->rotation_timer_));
                self->rotation_timer_ = nullptr;
            }
            if (self->heartbeat_timer_) {
                us_timer_close(static_cast<us_timer_t*>(self->heartbeat_timer_));
                self->heartbeat_timer_ = nullptr;
            }
            if (self->socket_) {
                us_socket_shutdown(self->use_ssl_ ? 1 : 0,
                                   static_cast<us_socket_t*>(self->socket_));
                self->socket_ = nullptr;
            }
            if (self->context_) {
                us_socket_context_close(self->use_ssl_ ? 1 : 0,
                                        static_cast<us_socket_context_t*>(self->context_));
            }
            return;
        }
        self->flush_send_queue();
    }, noop, noop, sizeof(WsClientAsync*));

    *reinterpret_cast<WsClientAsync**>(us_loop_ext(loop)) = this;
    us_loop_integrate(loop);
    loop_ = loop;

    const int ssl = use_ssl_ ? 1 : 0;
    us_socket_context_options_t opts{};
    us_socket_context_t* ctx = us_create_socket_context(ssl, loop, sizeof(WsClientAsync*), opts);
    context_ = ctx;
    *reinterpret_cast<WsClientAsync**>(us_socket_context_ext(ssl, ctx)) = this;

    if (use_ssl_) {
        auto* ssl_ctx = reinterpret_cast<SSL_CTX*>(us_socket_context_get_native_handle(ssl, ctx));
        if (ssl_ctx) {
            static const unsigned char kAlpnHttp11[] = {8, 'h', 't', 't', 'p', '/', '1', '.', '1'};
            SSL_CTX_set_alpn_protos(ssl_ctx, kAlpnHttp11, sizeof(kAlpnHttp11));
            SSL_CTX_set_verify(ssl_ctx, SSL_VERIFY_PEER, nullptr);
            SSL_CTX_set_default_verify_paths(ssl_ctx);
        }
    }

    if (ssl) {
        us_socket_context_on_open(1, ctx, WsClientAsync::on_open_ssl);
        us_socket_context_on_data(1, ctx, WsClientAsync::on_data_ssl);
        us_socket_context_on_writable(1, ctx, WsClientAsync::on_writable_ssl);
        us_socket_context_on_close(1, ctx, WsClientAsync::on_close_ssl);
        us_socket_context_on_connect_error(1, ctx, WsClientAsync::on_connect_error_ssl);
    } else {
        us_socket_context_on_open(0, ctx, WsClientAsync::on_open_plain);
        us_socket_context_on_data(0, ctx, WsClientAsync::on_data_plain);
        us_socket_context_on_writable(0, ctx, WsClientAsync::on_writable_plain);
        us_socket_context_on_close(0, ctx, WsClientAsync::on_close_plain);
        us_socket_context_on_connect_error(0, ctx, WsClientAsync::on_connect_error_plain);
    }

    ping_timer_ = us_create_timer(loop, 0, sizeof(TimerData));
    reconnect_timer_ = us_create_timer(loop, 0, sizeof(TimerData));
    sub_delay_timer_ = us_create_timer(loop, 0, sizeof(TimerData));
    rotation_timer_ = us_create_timer(loop, 0, sizeof(TimerData));
    heartbeat_timer_ = us_create_timer(loop, 0, sizeof(TimerData));

    if (ping_timer_) {
        auto* td = static_cast<TimerData*>(us_timer_ext(static_cast<us_timer_t*>(ping_timer_)));
        td->self = this;
    }
    if (reconnect_timer_) {
        auto* td = static_cast<TimerData*>(us_timer_ext(static_cast<us_timer_t*>(reconnect_timer_)));
        td->self = this;
    }
    if (sub_delay_timer_) {
        auto* td = static_cast<TimerData*>(us_timer_ext(static_cast<us_timer_t*>(sub_delay_timer_)));
        td->self = this;
    }
    if (rotation_timer_) {
        auto* td = static_cast<TimerData*>(us_timer_ext(static_cast<us_timer_t*>(rotation_timer_)));
        td->self = this;
    }
    if (heartbeat_timer_) {
        auto* td = static_cast<TimerData*>(us_timer_ext(static_cast<us_timer_t*>(heartbeat_timer_)));
        td->self = this;
    }

    connect_now();
    start_heartbeat_timer();
    us_loop_run(loop);

    if (ping_timer_) us_timer_close(static_cast<us_timer_t*>(ping_timer_));
    if (reconnect_timer_) us_timer_close(static_cast<us_timer_t*>(reconnect_timer_));
    if (sub_delay_timer_) us_timer_close(static_cast<us_timer_t*>(sub_delay_timer_));
    if (rotation_timer_) us_timer_close(static_cast<us_timer_t*>(rotation_timer_));
    if (heartbeat_timer_) us_timer_close(static_cast<us_timer_t*>(heartbeat_timer_));
    if (context_) us_socket_context_free(use_ssl_ ? 1 : 0, static_cast<us_socket_context_t*>(context_));
    us_loop_free(loop);

    loop_ = nullptr;
    context_ = nullptr;
}

void WsClientAsync::connect_now() {
    if (!running_.load(std::memory_order_relaxed)) return;
    const int ssl = use_ssl_ ? 1 : 0;
    int port_num = std::atoi(port_.c_str());
    socket_ = us_socket_context_connect(ssl, static_cast<us_socket_context_t*>(context_),
                                        host_.c_str(), port_num, nullptr, 0, sizeof(WsClientAsync*));
    if (!socket_) {
        handle_error("connect", -1);
        schedule_reconnect();
    }
}

void WsClientAsync::handle_connected() {
    if (!socket_) return;
    connected_ = true;
    handshake_done_ = false;
    reset_parser_state();
    if (rx_buf_.empty()) {
        size_t initial = max_message_bytes_ > 0 ? (max_message_bytes_ + 256) : (256 * 1024);
        rx_buf_.resize(initial);
    }

    sec_ws_key_ = make_ws_key();
    expected_accept_ = compute_accept(sec_ws_key_);

    handshake_out_.clear();
    handshake_out_.reserve(256);
    handshake_out_.append("GET ").append(target_).append(" HTTP/1.1\r\n");
    handshake_out_.append("Host: ").append(host_);
    if (!port_.empty()) {
        handshake_out_.append(":").append(port_);
    }
    handshake_out_.append("\r\n");
    handshake_out_.append("Upgrade: websocket\r\n");
    handshake_out_.append("Connection: Upgrade\r\n");
    handshake_out_.append("Sec-WebSocket-Key: ").append(sec_ws_key_).append("\r\n");
    handshake_out_.append("Sec-WebSocket-Version: 13\r\n");
    if (compression_enabled_) {
        handshake_out_.append("Sec-WebSocket-Extensions: permessage-deflate; client_no_context_takeover; server_no_context_takeover\r\n");
    }
    handshake_out_.append("User-Agent: ws_client_async\r\n");
    {
        std::lock_guard<std::mutex> lock(handshake_mutex_);
        for (const auto& h : handshake_headers_) {
            if (h.empty()) continue;
            handshake_out_.append(h).append("\r\n");
        }
    }
    handshake_out_.append("\r\n");

    handshake_out_offset_ = 0;
    handshake_out_pending_ = true;
    write_handshake();
}

void WsClientAsync::handle_closed() {
    connected_ = false;
    socket_ = nullptr;
    handshake_out_.clear();
    handshake_out_offset_ = 0;
    handshake_out_pending_ = false;
    {
        std::lock_guard<std::mutex> lock(write_mutex_);
        write_queue_.clear();
        queued_bytes_ = 0;
        write_in_flight_ = false;
        in_flight_offset_ = 0;
        in_flight_ = WriteReq{};
    }
    schedule_reconnect();
}

void WsClientAsync::handle_error(const std::string& context, int code) {
    if (!on_err_) return;
    char buf[params::buffers::ERROR_BUFFER_SIZE];
    snprintf(buf, sizeof(buf), "ws_client_async %s: code=%d", context.c_str(), code);
    on_err_(buf);
}

void WsClientAsync::schedule_reconnect() {
    if (!running_.load(std::memory_order_relaxed)) return;
    if (max_retries_ > 0 && retry_count_ >= max_retries_) {
        if (on_err_) on_err_("ws_client_async: max retries reached");
        return;
    }
    int sleep_ms = bounded_backoff_ms(retry_count_++, backoff_min_ms_, backoff_max_ms_);
    if (reconnect_timer_) {
        us_timer_set(static_cast<us_timer_t*>(reconnect_timer_), [](us_timer_t* t) {
            auto* td = static_cast<TimerData*>(us_timer_ext(t));
            if (td && td->self) {
                td->self->connect_now();
            }
        }, sleep_ms, 0);
    }
}

void WsClientAsync::start_ping_timer() {
    if (ping_interval_sec_ <= 0 || !ping_timer_) return;
    us_timer_set(static_cast<us_timer_t*>(ping_timer_), [](us_timer_t* t) {
        auto* td = static_cast<TimerData*>(us_timer_ext(t));
        if (td && td->self) {
            td->self->send_ping();
        }
    }, ping_interval_sec_ * 1000, ping_interval_sec_ * 1000);
}

void WsClientAsync::start_rotation_timer() {
    if (rotation_interval_ms_ <= 0 || !rotation_timer_) return;
    us_timer_set(static_cast<us_timer_t*>(rotation_timer_), [](us_timer_t* t) {
        auto* td = static_cast<TimerData*>(us_timer_ext(t));
        if (!td || !td->self) return;
        auto* self = td->self;
        if (!self->running_.load(std::memory_order_relaxed)) return;
        if (!self->connected_ || !self->handshake_done_) return;
        if (self->on_rotate_cb_) {
            self->on_rotate_cb_();
        }
    }, static_cast<int>(rotation_interval_ms_), 0);
}

void WsClientAsync::start_heartbeat_timer() {
    if (heartbeat_interval_ms_ <= 0 || !heartbeat_timer_) return;
    if (!on_heartbeat_cb_) return;
    us_timer_set(static_cast<us_timer_t*>(heartbeat_timer_), [](us_timer_t* t) {
        auto* td = static_cast<TimerData*>(us_timer_ext(t));
        if (!td || !td->self) return;
        auto* self = td->self;
        if (!self->running_.load(std::memory_order_relaxed)) return;
        if (self->on_heartbeat_cb_) {
            self->on_heartbeat_cb_(timer::mono_ns());
        }
    }, heartbeat_interval_ms_, heartbeat_interval_ms_);
}

void WsClientAsync::send_ping() {
    if (!socket_) return;
    last_ping_ms_.store(timer::mono_ms(), std::memory_order_relaxed);
    write_frame("", 0, 0x9, false);
    send_app_ping();
}

void WsClientAsync::send_app_ping() {
    AppPingCb cb;
    std::string payload;
    {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        cb = app_ping_cb_;
        payload = app_ping_payload_;
    }
    if (cb) {
        payload = cb();
    }
    if (!payload.empty()) {
        enqueue_send(payload, nullptr, 0x1);
        flush_send_queue();
    }
}

void WsClientAsync::send_subscriptions() {
    {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        pending_subs_ = write_payloads_;
        sub_send_idx_ = 0;
    }
    send_next_subscription();
}

void WsClientAsync::send_next_subscription() {
    if (sub_send_idx_ >= pending_subs_.size()) return;
    enqueue_send(pending_subs_[sub_send_idx_++], nullptr, 0x1);
    flush_send_queue();
    if (sub_delay_ms_ > 0 && sub_send_idx_ < pending_subs_.size() && sub_delay_timer_) {
        us_timer_set(static_cast<us_timer_t*>(sub_delay_timer_), [](us_timer_t* t) {
            auto* td = static_cast<TimerData*>(us_timer_ext(t));
            if (td && td->self) {
                td->self->send_next_subscription();
            }
        }, sub_delay_ms_, 0);
    } else if (sub_send_idx_ < pending_subs_.size()) {
        send_next_subscription();
    }
}

void WsClientAsync::flush_send_queue() {
    if (!socket_ || !handshake_done_) return;
    if (write_in_flight_) return;

    WriteReq req;
    {
        std::lock_guard<std::mutex> lock(write_mutex_);
        if (write_queue_.empty()) return;
        req = std::move(write_queue_.front());
        write_queue_.pop_front();
        const size_t req_size = req.size();
        if (queued_bytes_ >= req_size) {
            queued_bytes_ -= req_size;
        } else {
            queued_bytes_ = 0;
        }
    }

    const bool compress = compression_enabled_ && req.opcode == 0x1;
    const auto payload = req.payload();
    const bool ok = write_frame(payload.data(), payload.size(), req.opcode, compress);
    if (!ok) {
        if (req.cb) req.cb(false);
        handle_error("write_frame", -1);
        return;
    }
    if (!write_in_flight_) {
        if (req.cb) req.cb(true);
    } else {
        in_flight_ = std::move(req);
    }
}

void WsClientAsync::on_writable() {
    if (!socket_) return;
    if (!handshake_done_) {
        if (handshake_out_pending_) {
            write_handshake();
        }
        return;
    }
    if (!write_in_flight_) return;
    const int ssl = use_ssl_ ? 1 : 0;
    const char* data = tx_buf_.data() + in_flight_offset_;
    const size_t remaining = tx_buf_.size() - in_flight_offset_;
    int wrote = us_socket_write(ssl, static_cast<us_socket_t*>(socket_),
                                data, static_cast<int>(remaining), 0);
    if (wrote <= 0) return;
    in_flight_offset_ += static_cast<size_t>(wrote);
    if (in_flight_offset_ >= tx_buf_.size()) {
        write_in_flight_ = false;
        in_flight_offset_ = 0;
        if (in_flight_.cb) in_flight_.cb(true);
        in_flight_ = WriteReq{};
        flush_send_queue();
    }
}

bool WsClientAsync::write_frame(const char* data, size_t len, uint8_t opcode, bool compress) {
    if (!socket_) return false;

    const int ssl = use_ssl_ ? 1 : 0;
    std::string_view payload(data, len);

    if (compress && len > 0) {
        std::string_view out;
        if (!deflate_message(payload.data(), payload.size(), out)) {
            return false;
        }
        payload = out;
    }

    const bool fin = true;
    const uint8_t rsv1 = (compress && len > 0) ? 0x40 : 0x00;
    size_t header_len = 2;
    if (payload.size() >= 126 && payload.size() <= 0xFFFF) {
        header_len += 2;
    } else if (payload.size() > 0xFFFF) {
        header_len += 8;
    }
    header_len += 4; // mask

    tx_buf_.resize(header_len + payload.size());
    size_t idx = 0;
    tx_buf_[idx++] = static_cast<char>((fin ? 0x80 : 0x00) | rsv1 | opcode);

    if (payload.size() <= 125) {
        tx_buf_[idx++] = static_cast<char>(0x80 | payload.size());
    } else if (payload.size() <= 0xFFFF) {
        tx_buf_[idx++] = static_cast<char>(0x80 | 126);
        tx_buf_[idx++] = static_cast<char>((payload.size() >> 8) & 0xFF);
        tx_buf_[idx++] = static_cast<char>(payload.size() & 0xFF);
    } else {
        tx_buf_[idx++] = static_cast<char>(0x80 | 127);
        uint64_t len64 = payload.size();
        for (int i = 7; i >= 0; --i) {
            tx_buf_[idx++] = static_cast<char>((len64 >> (8 * i)) & 0xFF);
        }
    }

    uint32_t mask = fast_rand_u32();
    unsigned char mask_bytes[4] = {
        static_cast<unsigned char>((mask >> 24) & 0xFF),
        static_cast<unsigned char>((mask >> 16) & 0xFF),
        static_cast<unsigned char>((mask >> 8) & 0xFF),
        static_cast<unsigned char>(mask & 0xFF)
    };
    tx_buf_[idx++] = static_cast<char>(mask_bytes[0]);
    tx_buf_[idx++] = static_cast<char>(mask_bytes[1]);
    tx_buf_[idx++] = static_cast<char>(mask_bytes[2]);
    tx_buf_[idx++] = static_cast<char>(mask_bytes[3]);

    for (size_t i = 0; i < payload.size(); ++i) {
        tx_buf_[idx + i] = static_cast<char>(payload[i] ^ mask_bytes[i & 3]);
    }

    int wrote = us_socket_write(ssl, static_cast<us_socket_t*>(socket_),
                                tx_buf_.data(), static_cast<int>(tx_buf_.size()), 0);
    if (wrote < 0) return false;
    if (static_cast<size_t>(wrote) < tx_buf_.size()) {
        write_in_flight_ = true;
        in_flight_offset_ = static_cast<size_t>(wrote);
    }
    return true;
}

bool WsClientAsync::write_handshake() {
    if (!socket_ || !handshake_out_pending_) return false;
    const int ssl = use_ssl_ ? 1 : 0;
    const char* data = handshake_out_.data() + handshake_out_offset_;
    const size_t remaining = handshake_out_.size() - handshake_out_offset_;
    if (remaining == 0) {
        handshake_out_pending_ = false;
        handshake_out_offset_ = 0;
        return true;
    }
    int wrote = us_socket_write(ssl, static_cast<us_socket_t*>(socket_),
                                data, static_cast<int>(remaining), 0);
    if (wrote <= 0) {
        return false;
    }
    handshake_out_offset_ += static_cast<size_t>(wrote);
    if (handshake_out_offset_ >= handshake_out_.size()) {
        handshake_out_pending_ = false;
        handshake_out_offset_ = 0;
        return true;
    }
    return false;
}

void WsClientAsync::on_data(const char* data, size_t len) {
    // Earliest user-space receive timestamp for this data chunk (TSC cycles).
    rx_chunk_tsc_ = tsc_cycles();
    last_rx_ns_.store(timer::mono_ns(), std::memory_order_relaxed);
    if (!handshake_done_) {
        if (handshake_out_pending_) {
            write_handshake();
        }
        handshake_buf_.append(data, len);
        size_t consumed = 0;
        if (!parse_handshake(&consumed)) {
            return;
        }
        handshake_done_ = true;
        retry_count_ = 0;

        if (on_connect_cb_) {
            on_connect_cb_();
        }
        if (ping_interval_sec_ > 0) {
            start_ping_timer();
        }
        start_rotation_timer();
        send_subscriptions();
        flush_send_queue();

        if (handshake_buf_.size() > consumed) {
            const size_t remaining = handshake_buf_.size() - consumed;
            on_data(handshake_buf_.data() + consumed, remaining);
        }
        handshake_buf_.clear();
        return;
    }

    if (rx_buf_.empty()) {
        size_t initial = max_message_bytes_ > 0 ? (max_message_bytes_ + 256) : (256 * 1024);
        rx_buf_.resize(initial);
    }
    if (rx_read_ > 0 && rx_write_ + len > rx_buf_.size()) {
        const size_t remaining = rx_write_ - rx_read_;
        if (remaining > 0) {
            std::memmove(rx_buf_.data(), rx_buf_.data() + rx_read_, remaining);
        }
        rx_read_ = 0;
        rx_write_ = remaining;
    }
    if (rx_buf_.size() < rx_write_ + len) {
        rx_buf_.resize(std::max(rx_write_ + len, rx_buf_.size() * 2 + len));
    }
    std::memcpy(rx_buf_.data() + rx_write_, data, len);
    rx_write_ += len;
    parse_frames();
}

bool WsClientAsync::parse_handshake(size_t* consumed) {
    size_t header_len = 0;
    if (!parse_http_response(handshake_buf_.data(), handshake_buf_.size(), &header_len)) {
        if (handshake_buf_.find("\r\n\r\n") != std::string::npos && socket_) {
            us_socket_shutdown(use_ssl_ ? 1 : 0, static_cast<us_socket_t*>(socket_));
        }
        return false;
    }
    *consumed = header_len;
    return true;
}

bool WsClientAsync::parse_http_response(const char* data, size_t len, size_t* header_len) {
    size_t end_pos = std::string_view::npos;
    for (size_t i = 0; i + 3 < len; ++i) {
        if (data[i] == '\r' && data[i + 1] == '\n' &&
            data[i + 2] == '\r' && data[i + 3] == '\n') {
            end_pos = i;
            break;
        }
    }
    if (end_pos == std::string_view::npos) return false;
    *header_len = end_pos + 4;
    std::string_view header(data, *header_len);
    std::string_view body;
    if (len > *header_len) {
        body = std::string_view(data + *header_len, len - *header_len);
    }
    auto log_handshake_debug = [&](std::string_view header_view, std::string_view body_view) {
        if (handshake_debug_logged_ || !on_err_) return;
        handshake_debug_logged_ = true;

        size_t pos = header_view.find("\r\n");
        if (pos == std::string_view::npos) return;
        pos += 2;
        size_t lines = 0;
        while (pos < header_view.size() && lines < kMaxHandshakeLogLines) {
            size_t next = header_view.find("\r\n", pos);
            if (next == std::string_view::npos || next == pos) break;
            std::string_view line = header_view.substr(pos, next - pos);
            if (!line.empty()) {
                std::string sanitized = sanitize_log_text(line, kMaxHandshakeLogBytes);
                char buf[params::buffers::ERROR_BUFFER_SIZE];
                int written = snprintf(buf, sizeof(buf), "ws_client_async handshake_header: %.*s",
                                       static_cast<int>(sanitized.size()), sanitized.data());
                if (written > 0) on_err_(buf);
            }
            pos = next + 2;
            ++lines;
        }
        if (!body_view.empty()) {
            std::string sanitized = sanitize_log_text(body_view, kMaxHandshakeLogBytes);
            if (!sanitized.empty()) {
                char buf[params::buffers::ERROR_BUFFER_SIZE];
                int written = snprintf(buf, sizeof(buf),
                                       "ws_client_async handshake_body_prefix: %.*s",
                                       static_cast<int>(sanitized.size()), sanitized.data());
                if (written > 0) on_err_(buf);
            }
        }
    };
    size_t line_end = header.find("\r\n");
    if (line_end == std::string_view::npos) return false;
    std::string_view status_line = header.substr(0, line_end);
    if (status_line.find(" 101 ") == std::string_view::npos) {
        log_handshake_debug(header, body);
        if (on_err_) {
            char buf[params::buffers::ERROR_BUFFER_SIZE];
            int len = snprintf(buf, sizeof(buf), "ws_client_async handshake_status_line: %.*s",
                               static_cast<int>(status_line.size()), status_line.data());
            if (len > 0) {
                on_err_(buf);
            }
        }
        handle_error("handshake_status", -1);
        return false;
    }

    bool accept_ok = false;
    permessage_deflate_ = false;
    server_no_context_ = true;
    client_no_context_ = true;

    size_t pos = line_end + 2;
    while (pos < header.size()) {
        size_t next = header.find("\r\n", pos);
        if (next == std::string_view::npos || next == pos) break;
        std::string_view line = header.substr(pos, next - pos);
        const size_t colon = line.find(':');
        if (colon != std::string_view::npos) {
            std::string_view key = trim(line.substr(0, colon));
            std::string_view value = trim(line.substr(colon + 1));
            if (iequals(key, "sec-websocket-accept")) {
                accept_ok = (value == expected_accept_);
            } else if (iequals(key, "sec-websocket-extensions")) {
                std::string lower_val(value);
                std::transform(lower_val.begin(), lower_val.end(), lower_val.begin(),
                               [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
                if (compression_enabled_ && lower_val.find("permessage-deflate") != std::string::npos) {
                    permessage_deflate_ = true;
                    server_no_context_ = (lower_val.find("server_no_context_takeover") != std::string::npos);
                    client_no_context_ = (lower_val.find("client_no_context_takeover") != std::string::npos);
                }
            }
        }
        pos = next + 2;
    }

    if (!accept_ok) {
        log_handshake_debug(header, body);
        handle_error("handshake_accept", -1);
        return false;
    }
    return true;
}

bool WsClientAsync::inflate_message(const char* data, size_t len, std::string_view& out) {
    if (!inflate_state_) {
        inflate_state_ = new z_stream{};
        auto* zs = static_cast<z_stream*>(inflate_state_);
        if (inflateInit2(zs, -15) != Z_OK) {
            return false;
        }
    }
    auto* zs = static_cast<z_stream*>(inflate_state_);
    compress_buf_.resize(len * 4 + 64);
    size_t offset = 0;

    auto feed = [&](const char* in, size_t in_len) -> bool {
        zs->next_in = reinterpret_cast<Bytef*>(const_cast<char*>(in));
        zs->avail_in = static_cast<uInt>(in_len);
        while (true) {
            if (zs->avail_out == 0) {
                const size_t old_size = compress_buf_.size();
                compress_buf_.resize(old_size * 2 + 64);
                zs->next_out = reinterpret_cast<Bytef*>(compress_buf_.data() + offset);
                zs->avail_out = static_cast<uInt>(compress_buf_.size() - offset);
            }
            int ret = inflate(zs, Z_SYNC_FLUSH);
            offset = compress_buf_.size() - zs->avail_out;
            if (ret == Z_OK || ret == Z_STREAM_END) {
                if (zs->avail_in == 0) break;
                continue;
            }
            if (ret == Z_BUF_ERROR && zs->avail_in == 0) {
                break;
            }
            return false;
        }
        return true;
    };

    zs->next_out = reinterpret_cast<Bytef*>(compress_buf_.data());
    zs->avail_out = static_cast<uInt>(compress_buf_.size());
    if (!feed(data, len)) return false;
    const char tail[4] = {0x00, 0x00, static_cast<char>(0xff), static_cast<char>(0xff)};
    if (!feed(tail, sizeof(tail))) return false;

    out = std::string_view(compress_buf_.data(), offset);
    if (server_no_context_) {
        inflateReset(zs);
    }
    return true;
}

bool WsClientAsync::deflate_message(const char* data, size_t len, std::string_view& out) {
    if (!deflate_state_) {
        deflate_state_ = new z_stream{};
        auto* zs = static_cast<z_stream*>(deflate_state_);
        if (deflateInit2(zs, params::tuning::ZLIB_LEVEL, Z_DEFLATED, -15,
                         params::tuning::ZLIB_MEM_LEVEL, Z_DEFAULT_STRATEGY) != Z_OK) {
            return false;
        }
    }
    auto* zs = static_cast<z_stream*>(deflate_state_);
    compress_buf_.resize(len * 2 + 64);
    size_t offset = 0;

    zs->next_in = reinterpret_cast<Bytef*>(const_cast<char*>(data));
    zs->avail_in = static_cast<uInt>(len);
    zs->next_out = reinterpret_cast<Bytef*>(compress_buf_.data());
    zs->avail_out = static_cast<uInt>(compress_buf_.size());

    while (true) {
        int ret = deflate(zs, Z_SYNC_FLUSH);
        offset = compress_buf_.size() - zs->avail_out;
        if (ret == Z_OK) {
            if (zs->avail_in == 0 && zs->avail_out > 0) break;
            if (zs->avail_out == 0) {
                const size_t old_size = compress_buf_.size();
                compress_buf_.resize(old_size * 2 + 64);
                zs->next_out = reinterpret_cast<Bytef*>(compress_buf_.data() + offset);
                zs->avail_out = static_cast<uInt>(compress_buf_.size() - offset);
                continue;
            }
        } else if (ret == Z_BUF_ERROR && zs->avail_out == 0) {
            const size_t old_size = compress_buf_.size();
            compress_buf_.resize(old_size * 2 + 64);
            zs->next_out = reinterpret_cast<Bytef*>(compress_buf_.data() + offset);
            zs->avail_out = static_cast<uInt>(compress_buf_.size() - offset);
            continue;
        } else {
            return false;
        }
    }

    if (offset >= 4) {
        offset -= 4; // strip 0x00 0x00 0xff 0xff
    }
    out = std::string_view(compress_buf_.data(), offset);
    if (client_no_context_) {
        deflateReset(zs);
    }
    return true;
}

void WsClientAsync::parse_frames() {
    while (true) {
        const size_t avail = rx_write_ - rx_read_;
        if (avail < 2) break;
        if (!pending_frame_rx_valid_) {
            pending_frame_rx_tsc_ = rx_chunk_tsc_;
            pending_frame_rx_valid_ = true;
        }
        const uint8_t b1 = static_cast<uint8_t>(rx_buf_[rx_read_]);
        const uint8_t b2 = static_cast<uint8_t>(rx_buf_[rx_read_ + 1]);
        const bool fin = (b1 & 0x80) != 0;
        const bool rsv1 = (b1 & 0x40) != 0;
        const uint8_t opcode = b1 & 0x0F;
        const bool masked = (b2 & 0x80) != 0;
        uint64_t payload_len = (b2 & 0x7F);
        size_t header_len = 2;
        if (payload_len == 126) {
            if (avail < 4) break;
            payload_len = (static_cast<uint8_t>(rx_buf_[rx_read_ + 2]) << 8) |
                          static_cast<uint8_t>(rx_buf_[rx_read_ + 3]);
            header_len += 2;
        } else if (payload_len == 127) {
            if (avail < 10) break;
            payload_len = 0;
            for (int i = 0; i < 8; ++i) {
                payload_len = (payload_len << 8) |
                    static_cast<uint8_t>(rx_buf_[rx_read_ + 2 + i]);
            }
            header_len += 8;
        }
        if (masked) {
            if (avail < header_len + 4) break;
            header_len += 4;
        }
        if (avail < header_len + payload_len) break;

        const uint64_t frame_rx_tsc = pending_frame_rx_tsc_;
        pending_frame_rx_valid_ = false;

        if (max_message_bytes_ > 0 && payload_len > max_message_bytes_) {
            rx_read_ += header_len + payload_len;
            continue;
        }

        const char* payload = rx_buf_.data() + rx_read_ + header_len;
        unsigned char mask_bytes[4] = {0, 0, 0, 0};
        if (masked) {
            size_t mask_offset = rx_read_ + header_len - 4;
            mask_bytes[0] = static_cast<unsigned char>(rx_buf_[mask_offset]);
            mask_bytes[1] = static_cast<unsigned char>(rx_buf_[mask_offset + 1]);
            mask_bytes[2] = static_cast<unsigned char>(rx_buf_[mask_offset + 2]);
            mask_bytes[3] = static_cast<unsigned char>(rx_buf_[mask_offset + 3]);
            for (size_t i = 0; i < payload_len; ++i) {
                rx_buf_[rx_read_ + header_len + i] ^= mask_bytes[i & 3];
            }
        }

        if (opcode == 0x8) {
            rx_read_ += header_len + payload_len;
            if (socket_) {
                us_socket_shutdown(use_ssl_ ? 1 : 0, static_cast<us_socket_t*>(socket_));
            }
            break;
        } else if (opcode == 0x9) {
            // WS ping/pong: respond immediately with identical payload.
            // Docs: https://developers.binance.com/docs/binance-spot-api-docs/websocket-api/general-api-information
            write_frame(payload, payload_len, 0xA, false);
        } else if (opcode == 0xA) {
            uint64_t t = timer::mono_ms();
            uint64_t lp = last_ping_ms_.load(std::memory_order_relaxed);
            if (lp != 0 && t >= lp) {
                last_pong_rtt_ms_.store(t - lp, std::memory_order_relaxed);
            }
        } else {
            const bool is_cont = (opcode == 0x0);
            if (!is_cont && !fin) {
                frag_active_ = true;
                frag_compressed_ = rsv1;
                frag_opcode_ = opcode;
                frag_rx_tsc_ = frame_rx_tsc;
                frag_buf_.assign(payload, payload + payload_len);
            } else if (is_cont && frag_active_) {
                frag_buf_.insert(frag_buf_.end(), payload, payload + payload_len);
            } else {
                std::string_view msg(payload, payload_len);
                if (rsv1 && permessage_deflate_) {
                    std::string_view out;
                    if (!inflate_message(msg.data(), msg.size(), out)) {
                        return;
                    }
                    msg = out;
                }
                dispatch_message(msg, opcode, frame_rx_tsc);
            }

            if (frag_active_ && fin && opcode == 0x0) {
                std::string_view msg(frag_buf_.data(), frag_buf_.size());
                if (frag_compressed_ && permessage_deflate_) {
                    std::string_view out;
                    if (!inflate_message(frag_buf_.data(), frag_buf_.size(), out)) {
                        return;
                    }
                    msg = out;
                }
                frag_active_ = false;
                frag_compressed_ = false;
                frag_buf_.clear();
                dispatch_message(msg, frag_opcode_, frag_rx_tsc_);
            }
        }

        rx_read_ += header_len + payload_len;
    }

    if (rx_read_ == rx_write_) {
        rx_read_ = rx_write_ = 0;
    }
}

void WsClientAsync::dispatch_message(std::string_view msg, uint8_t opcode, uint64_t rx_tsc) {
    struct ContextGuard {
        ~ContextGuard() { ws_context::clear_message_context(); }
    } guard;
    ws_context::set_message_context(rx_tsc, opcode);
    if (on_msg_ex_) {
        on_msg_ex_(msg, opcode);
        return;
    }
    if (opcode == 0x1 && on_msg_) {
        on_msg_(msg);
    }
}

void WsClientAsync::reset_parser_state() {
    rx_read_ = 0;
    rx_write_ = 0;
    frag_active_ = false;
    frag_compressed_ = false;
    frag_buf_.clear();
    pending_frame_rx_valid_ = false;
    pending_frame_rx_tsc_ = 0;
    frag_rx_tsc_ = 0;
    rx_chunk_tsc_ = 0;
    handshake_buf_.clear();
    handshake_out_.clear();
    handshake_out_offset_ = 0;
    handshake_out_pending_ = false;
    handshake_debug_logged_ = false;
}
