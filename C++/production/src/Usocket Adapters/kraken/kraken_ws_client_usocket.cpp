#include "kraken_ws_client_usocket.h"

#include "auth/fast_base64.h"
#include "utils/timer.h"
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

// Pre-allocation sizes for zero-allocation hot path
constexpr size_t kInitialRxBufSize = 65536;    // 64 KB - handles typical market data bursts
constexpr size_t kInitialTxBufSize = 4096;     // 4 KB - handles most order messages
constexpr size_t kInitialCompressBufSize = 8192;  // 8 KB - decompressed message buffer
constexpr size_t kInitialFragBufSize = 4096;   // 4 KB - fragmented message reassembly
constexpr size_t kInitialHandshakeBufSize = 1024; // 1 KB - HTTP upgrade response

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

namespace adapter {

struct TimerData {
    KrakenWsClientUsocket* self{nullptr};
};

static KrakenWsClientUsocket* self_from_socket(us_socket_t* s, int ssl) {
    auto* ctx = us_socket_context(ssl, s);
    if (!ctx) return nullptr;
    return *reinterpret_cast<KrakenWsClientUsocket**>(us_socket_context_ext(ssl, ctx));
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

us_socket_t* KrakenWsClientUsocket::on_open_plain(us_socket_t* s, int /*is_client*/, char* /*ip*/, int /*ip_length*/) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->socket_ = s;
    set_tcp_nodelay(s, 0);
    self->handle_connected();
    return s;
}

us_socket_t* KrakenWsClientUsocket::on_open_ssl(us_socket_t* s, int /*is_client*/, char* /*ip*/, int /*ip_length*/) {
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

us_socket_t* KrakenWsClientUsocket::on_data_plain(us_socket_t* s, char* data, int length) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->on_data(data, static_cast<size_t>(length));
    return s;
}

us_socket_t* KrakenWsClientUsocket::on_data_ssl(us_socket_t* s, char* data, int length) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->on_data(data, static_cast<size_t>(length));
    return s;
}

us_socket_t* KrakenWsClientUsocket::on_writable_plain(us_socket_t* s) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->on_writable();
    return s;
}

us_socket_t* KrakenWsClientUsocket::on_writable_ssl(us_socket_t* s) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->on_writable();
    return s;
}

us_socket_t* KrakenWsClientUsocket::on_close_plain(us_socket_t* s, int code, void* /*reason*/) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->handle_closed(code);
    return s;
}

us_socket_t* KrakenWsClientUsocket::on_close_ssl(us_socket_t* s, int code, void* /*reason*/) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->handle_closed(code);
    return s;
}

us_socket_t* KrakenWsClientUsocket::on_connect_error_plain(us_socket_t* s, int code) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->handle_error("connect", code);
    self->schedule_reconnect();
    return s;
}

us_socket_t* KrakenWsClientUsocket::on_connect_error_ssl(us_socket_t* s, int code) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->handle_error("connect", code);
    self->schedule_reconnect();
    return s;
}

KrakenWsClientUsocket::KrakenWsClientUsocket() {
    ping_interval_sec_ = ws::DEFAULT_PING_INTERVAL_SEC;
    backoff_min_ms_ = ws::INITIAL_BACKOFF_MS;
    backoff_max_ms_ = ws::MAX_BACKOFF_MS;
    max_message_bytes_ = ws::DEFAULT_MAX_MESSAGE_BYTES;

    // Pre-allocate buffers to avoid allocations during hot path
    rx_buf_.reserve(kInitialRxBufSize);
    tx_buf_.reserve(kInitialTxBufSize);
    compress_buf_.reserve(kInitialCompressBufSize);
    frag_buf_.reserve(kInitialFragBufSize);
    handshake_buf_.reserve(kInitialHandshakeBufSize);
    handshake_out_.reserve(kInitialHandshakeBufSize);
}

KrakenWsClientUsocket::~KrakenWsClientUsocket() {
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

bool KrakenWsClientUsocket::connect(const std::string& url,
                                    ConnectCb on_open,
                                    MessageCb on_msg,
                                    CloseCb on_close,
                                    ErrorCb on_err) {
    if (running_.load(std::memory_order_relaxed)) {
        return false;
    }
    on_connect_cb_ = std::move(on_open);
    on_msg_ = std::move(on_msg);
    on_close_cb_ = std::move(on_close);
    on_err_ = std::move(on_err);

    url_ = url;
    ParsedUrl parsed;
    if (!parse_url(url_, parsed)) {
        if (on_err_) on_err_("kraken_ws_client_usocket: invalid url");
        return false;
    }
    host_ = std::move(parsed.host);
    port_ = std::move(parsed.port);
    target_ = std::move(parsed.target);
    use_ssl_ = parsed.use_ssl;
    retry_count_ = 0;
    close_requested_.store(false, std::memory_order_relaxed);
    reconnect_requested_.store(false, std::memory_order_relaxed);

    start();
    return true;
}

void KrakenWsClientUsocket::close() {
    if (!running_.load(std::memory_order_relaxed)) {
        return;
    }
    close_requested_.store(true, std::memory_order_relaxed);
    enqueue_send(std::string(), nullptr, 0x8);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
}

void KrakenWsClientUsocket::start() {
    bool expected = false;
    if (!running_.compare_exchange_strong(expected, true, std::memory_order_acq_rel)) {
        return;
    }
    loop_thread_ = std::thread([self = shared_from_this()]() { self->run_loop(); });
}

void KrakenWsClientUsocket::stop() {
    if (!running_.exchange(false, std::memory_order_acq_rel)) {
        return;
    }
    close_requested_.store(false, std::memory_order_relaxed);
    reconnect_requested_.store(false, std::memory_order_relaxed);
    connected_.store(false, std::memory_order_relaxed);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
    if (loop_thread_.joinable()) {
        loop_thread_.join();
    }
}

void KrakenWsClientUsocket::restart() {
    stop();
    if (!url_.empty()) {
        start();
    }
}

void KrakenWsClientUsocket::request_reconnect() {
    reconnect_requested_.store(true, std::memory_order_relaxed);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
}

bool KrakenWsClientUsocket::send(std::string msg) {
    if (!running_.load(std::memory_order_relaxed)) {
        return false;
    }
    enqueue_send(std::move(msg), nullptr, 0x1);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
    return true;
}

void KrakenWsClientUsocket::send_async(std::string msg, SendCb on_done) {
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return;
    }
    enqueue_send(std::move(msg), std::move(on_done), 0x1);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
}

bool KrakenWsClientUsocket::send_view(std::string_view msg, SendCb on_done) {
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return false;
    }
    enqueue_send(std::string(msg), std::move(on_done), 0x1);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
    return true;
}

bool KrakenWsClientUsocket::send_text(std::string_view msg, SendCb on_done) {
    return send_view(msg, std::move(on_done));
}

bool KrakenWsClientUsocket::send_binary(std::string msg) {
    if (!running_.load(std::memory_order_relaxed)) {
        return false;
    }
    enqueue_send(std::move(msg), nullptr, 0x2);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
    return true;
}

void KrakenWsClientUsocket::send_binary_async(std::string msg, SendCb on_done) {
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return;
    }
    enqueue_send(std::move(msg), std::move(on_done), 0x2);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
}

bool KrakenWsClientUsocket::send_binary_view(std::string_view msg, SendCb on_done) {
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return false;
    }
    enqueue_send(std::string(msg), std::move(on_done), 0x2);
    if (loop_) {
        us_wakeup_loop(static_cast<us_loop_t*>(loop_));
    }
    return true;
}

void KrakenWsClientUsocket::enqueue_send(std::string msg, SendCb cb, uint8_t opcode) {
    WriteReq req;
    req.msg = std::move(msg);
    req.cb = std::move(cb);
    req.opcode = opcode;

    // Lock-free enqueue - no mutex needed
    if (!write_queue_.try_push(std::move(req))) {
        send_queue_drops_.fetch_add(1, std::memory_order_relaxed);
        if (cb) cb(false);
        handle_error("send_queue_overflow", -1);
    }
}

void KrakenWsClientUsocket::run_loop() {
    auto noop = [](us_loop_t*) {};
    us_loop_t* loop = us_create_loop(nullptr, [](us_loop_t* loop) {
        auto* self = *reinterpret_cast<KrakenWsClientUsocket**>(us_loop_ext(loop));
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
        if (self->reconnect_requested_.exchange(false, std::memory_order_relaxed)) {
            self->force_reconnect();
        }
    }, noop, noop, sizeof(KrakenWsClientUsocket*));

    *reinterpret_cast<KrakenWsClientUsocket**>(us_loop_ext(loop)) = this;
    us_loop_integrate(loop);
    loop_ = loop;

    const int ssl = use_ssl_ ? 1 : 0;
    us_socket_context_options_t opts{};
    us_socket_context_t* ctx = us_create_socket_context(ssl, loop, sizeof(KrakenWsClientUsocket*), opts);
    context_ = ctx;
    *reinterpret_cast<KrakenWsClientUsocket**>(us_socket_context_ext(ssl, ctx)) = this;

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
        us_socket_context_on_open(1, ctx, KrakenWsClientUsocket::on_open_ssl);
        us_socket_context_on_data(1, ctx, KrakenWsClientUsocket::on_data_ssl);
        us_socket_context_on_writable(1, ctx, KrakenWsClientUsocket::on_writable_ssl);
        us_socket_context_on_close(1, ctx, KrakenWsClientUsocket::on_close_ssl);
        us_socket_context_on_connect_error(1, ctx, KrakenWsClientUsocket::on_connect_error_ssl);
    } else {
        us_socket_context_on_open(0, ctx, KrakenWsClientUsocket::on_open_plain);
        us_socket_context_on_data(0, ctx, KrakenWsClientUsocket::on_data_plain);
        us_socket_context_on_writable(0, ctx, KrakenWsClientUsocket::on_writable_plain);
        us_socket_context_on_close(0, ctx, KrakenWsClientUsocket::on_close_plain);
        us_socket_context_on_connect_error(0, ctx, KrakenWsClientUsocket::on_connect_error_plain);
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

void KrakenWsClientUsocket::connect_now() {
    if (!running_.load(std::memory_order_relaxed)) return;
    const int ssl = use_ssl_ ? 1 : 0;
    int port_num = std::atoi(port_.c_str());
    socket_ = us_socket_context_connect(ssl, static_cast<us_socket_context_t*>(context_),
                                        host_.c_str(), port_num, nullptr, 0, sizeof(KrakenWsClientUsocket*));
    if (!socket_) {
        handle_error("connect", -1);
        schedule_reconnect();
    }
}

void KrakenWsClientUsocket::handle_connected() {
    if (!socket_) return;
    connected_.store(true, std::memory_order_relaxed);
    close_requested_.store(false, std::memory_order_relaxed);
    handshake_done_ = false;
    reset_parser_state();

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
    handshake_out_.append("User-Agent: kraken_ws_client_usocket\r\n");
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

void KrakenWsClientUsocket::handle_closed(int code) {
    fprintf(stderr, "[kraken_ws] handle_closed: code=%d handshake_done=%d connected=%d\n",
            code, handshake_done_ ? 1 : 0, connected_.load() ? 1 : 0);
    connected_.store(false, std::memory_order_relaxed);
    close_requested_.store(false, std::memory_order_relaxed);
    if (on_close_cb_) {
        on_close_cb_(code);
    }
    socket_ = nullptr;
    handshake_out_.clear();
    handshake_out_offset_ = 0;
    handshake_out_pending_ = false;

    // Drain the lock-free queue (no mutex needed)
    WriteReq discarded;
    while (write_queue_.pop_into(discarded)) {
        if (discarded.cb) discarded.cb(false);
    }
    write_in_flight_ = false;
    in_flight_offset_ = 0;
    in_flight_ = WriteReq{};

    schedule_reconnect();
}

void KrakenWsClientUsocket::handle_error(const std::string& context, int code) {
    if (!on_err_) return;
    char buf[params::buffers::ERROR_BUFFER_SIZE];
    snprintf(buf, sizeof(buf), "kraken_ws_client_usocket %s: code=%d", context.c_str(), code);
    on_err_(buf);
}

void KrakenWsClientUsocket::schedule_reconnect() {
    if (!running_.load(std::memory_order_relaxed)) return;
    if (max_retries_ > 0 && retry_count_ >= max_retries_) {
        if (on_err_) on_err_("kraken_ws_client_usocket: max retries reached");
        return;
    }
    reconnects_.fetch_add(1, std::memory_order_relaxed);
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

void KrakenWsClientUsocket::force_reconnect() {
    if (!running_.load(std::memory_order_relaxed)) return;
    retry_count_ = 0;
    if (socket_) {
        us_socket_shutdown(use_ssl_ ? 1 : 0, static_cast<us_socket_t*>(socket_));
        return;
    }
    schedule_reconnect();
}

void KrakenWsClientUsocket::start_ping_timer() {
    if (ping_interval_sec_ <= 0 || !ping_timer_) return;
    us_timer_set(static_cast<us_timer_t*>(ping_timer_), [](us_timer_t* t) {
        auto* td = static_cast<TimerData*>(us_timer_ext(t));
        if (td && td->self) {
            td->self->send_ping();
        }
    }, ping_interval_sec_ * 1000, ping_interval_sec_ * 1000);
}

void KrakenWsClientUsocket::start_rotation_timer() {
    if (rotation_interval_ms_ <= 0 || !rotation_timer_) return;
    us_timer_set(static_cast<us_timer_t*>(rotation_timer_), [](us_timer_t* t) {
        auto* td = static_cast<TimerData*>(us_timer_ext(t));
        if (!td || !td->self) return;
        auto* self = td->self;
        if (!self->running_.load(std::memory_order_relaxed)) return;
        if (!self->connected_.load(std::memory_order_relaxed) || !self->handshake_done_) return;
        if (self->on_rotate_cb_) {
            self->on_rotate_cb_();
        }
    }, static_cast<int>(rotation_interval_ms_), 0);
}

void KrakenWsClientUsocket::start_heartbeat_timer() {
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

void KrakenWsClientUsocket::send_ping() {
    if (!socket_) return;
    last_ping_ms_.store(timer::mono_ms(), std::memory_order_relaxed);
    ping_sent_.fetch_add(1, std::memory_order_relaxed);
    write_frame("", 0, 0x9, false);
    send_app_ping();
}

void KrakenWsClientUsocket::send_app_ping() {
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

void KrakenWsClientUsocket::send_subscriptions() {
    {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        pending_subs_ = write_payloads_;
        sub_send_idx_ = 0;
    }
    fprintf(stderr, "[kraken_ws] send_subscriptions: pending=%zu\n", pending_subs_.size());
    send_next_subscription();
}

void KrakenWsClientUsocket::send_next_subscription() {
    if (sub_send_idx_ >= pending_subs_.size()) return;
    const auto& msg = pending_subs_[sub_send_idx_];
    fprintf(stderr, "[kraken_ws] send_sub[%zu]: %s\n", sub_send_idx_,
            msg.size() > 200 ? (msg.substr(0, 200) + "...").c_str() : msg.c_str());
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

void KrakenWsClientUsocket::flush_send_queue() {
    if (!socket_ || !handshake_done_) {
        fprintf(stderr, "[kraken_ws] flush_send_queue: skip socket=%p handshake=%d\n",
                socket_, handshake_done_ ? 1 : 0);
        return;
    }
    if (write_in_flight_) {
        fprintf(stderr, "[kraken_ws] flush_send_queue: write_in_flight\n");
        return;
    }

    // Lock-free dequeue
    WriteReq req;
    if (!write_queue_.pop_into(req)) {
        // Queue empty
        fprintf(stderr, "[kraken_ws] flush_send_queue: queue_empty close_req=%d\n",
                close_requested_.load(std::memory_order_relaxed) ? 1 : 0);
        if (close_requested_.load(std::memory_order_relaxed) && socket_) {
            us_socket_shutdown(use_ssl_ ? 1 : 0, static_cast<us_socket_t*>(socket_));
        }
        return;
    }

    fprintf(stderr, "[kraken_ws] flush_send_queue: dequeued opcode=%d msg_len=%zu\n",
            req.opcode, req.msg.size());
    const bool compress = compression_enabled_ && req.opcode == 0x1;
    const bool ok = write_frame(req.msg.data(), req.msg.size(), req.opcode, compress);
    if (!ok) {
        fprintf(stderr, "[kraken_ws] flush_send_queue: write_frame FAILED\n");
        if (req.cb) req.cb(false);
        handle_error("write_frame", -1);
        return;
    }
    fprintf(stderr, "[kraken_ws] flush_send_queue: write_frame OK\n");
    if (!write_in_flight_) {
        if (req.cb) req.cb(true);
    } else {
        in_flight_ = std::move(req);
    }
    if (!write_in_flight_) {
        // Check if we should close (queue empty and close requested)
        if (close_requested_.load(std::memory_order_relaxed) && write_queue_.empty() && socket_) {
            us_socket_shutdown(use_ssl_ ? 1 : 0, static_cast<us_socket_t*>(socket_));
        }
    }
}

void KrakenWsClientUsocket::on_writable() {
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

bool KrakenWsClientUsocket::write_frame(const char* data, size_t len, uint8_t opcode, bool compress) {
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

    // Optimized 64-bit XOR masking (8 bytes at a time)
    // Build 64-bit mask by repeating 32-bit mask twice
    const uint64_t mask64 = (static_cast<uint64_t>(mask) << 32) | static_cast<uint64_t>(mask);
    char* dst = tx_buf_.data() + idx;
    const char* src = payload.data();
    const size_t plen = payload.size();

    // Process 8 bytes at a time (64-bit XOR)
    size_t i = 0;
    for (; i + 8 <= plen; i += 8) {
        uint64_t chunk;
        std::memcpy(&chunk, src + i, sizeof(chunk));
        chunk ^= mask64;
        std::memcpy(dst + i, &chunk, sizeof(chunk));
    }

    // Process remaining 4 bytes if possible (32-bit XOR)
    if (i + 4 <= plen) {
        uint32_t chunk;
        std::memcpy(&chunk, src + i, sizeof(chunk));
        chunk ^= mask;
        std::memcpy(dst + i, &chunk, sizeof(chunk));
        i += 4;
    }

    // Handle remaining bytes (0-3 bytes)
    for (; i < plen; ++i) {
        dst[i] = static_cast<char>(src[i] ^ mask_bytes[i & 3]);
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

bool KrakenWsClientUsocket::write_handshake() {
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

void KrakenWsClientUsocket::on_data(const char* data, size_t len) {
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
        fprintf(stderr, "[kraken_ws] handshake_complete socket=%p\n", socket_);

        if (on_connect_cb_) {
            fprintf(stderr, "[kraken_ws] calling on_connect_cb\n");
            on_connect_cb_();
        }
        if (ping_interval_sec_ > 0) {
            start_ping_timer();
        }
        start_rotation_timer();
        fprintf(stderr, "[kraken_ws] calling send_subscriptions\n");
        send_subscriptions();
        fprintf(stderr, "[kraken_ws] calling flush_send_queue\n");
        flush_send_queue();
        fprintf(stderr, "[kraken_ws] post-handshake complete socket=%p\n", socket_);

        if (handshake_buf_.size() > consumed) {
            const size_t remaining = handshake_buf_.size() - consumed;
            on_data(handshake_buf_.data() + consumed, remaining);
        }
        handshake_buf_.clear();
        return;
    }

    if (rx_buf_.size() < rx_write_ + len) {
        rx_buf_.resize(std::max(rx_write_ + len, rx_buf_.size() * 2 + len));
    }
    std::memcpy(rx_buf_.data() + rx_write_, data, len);
    rx_write_ += len;
    parse_frames();
}

bool KrakenWsClientUsocket::parse_handshake(size_t* consumed) {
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

bool KrakenWsClientUsocket::parse_http_response(const char* data, size_t len, size_t* header_len) {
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
                int written = snprintf(buf, sizeof(buf), "kraken_ws_client_usocket handshake_header: %.*s",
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
                                       "kraken_ws_client_usocket handshake_body_prefix: %.*s",
                                       static_cast<int>(sanitized.size()), sanitized.data());
                if (written > 0) on_err_(buf);
            }
        }
    };
    size_t line_end = header.find("\r\n");
    if (line_end == std::string_view::npos) return false;
    std::string_view status_line = header.substr(0, line_end);
    if (status_line.find(" 101 ") == std::string_view::npos) {
        parse_errors_.fetch_add(1, std::memory_order_relaxed);
        log_handshake_debug(header, body);
        if (on_err_) {
            char buf[params::buffers::ERROR_BUFFER_SIZE];
            int len = snprintf(buf, sizeof(buf), "kraken_ws_client_usocket handshake_status_line: %.*s",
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
        parse_errors_.fetch_add(1, std::memory_order_relaxed);
        log_handshake_debug(header, body);
        handle_error("handshake_accept", -1);
        return false;
    }
    return true;
}

bool KrakenWsClientUsocket::inflate_message(const char* data, size_t len, std::string_view& out) {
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

bool KrakenWsClientUsocket::deflate_message(const char* data, size_t len, std::string_view& out) {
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

void KrakenWsClientUsocket::parse_frames() {
    while (true) {
        const size_t avail = rx_write_ - rx_read_;
        if (avail < 2) break;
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
            close_received_.fetch_add(1, std::memory_order_relaxed);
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
            pong_received_.fetch_add(1, std::memory_order_relaxed);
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
                frag_buf_.assign(payload, payload + payload_len);
            } else if (is_cont && frag_active_) {
                frag_buf_.insert(frag_buf_.end(), payload, payload + payload_len);
            } else {
                std::string_view msg(payload, payload_len);
                if (rsv1 && permessage_deflate_) {
                    std::string_view out;
                    if (!inflate_message(msg.data(), msg.size(), out)) {
                        parse_errors_.fetch_add(1, std::memory_order_relaxed);
                        return;
                    }
                    msg = out;
                }
                dispatch_message(msg, opcode);
            }

            if (frag_active_ && fin && opcode == 0x0) {
                std::string_view msg(frag_buf_.data(), frag_buf_.size());
                if (frag_compressed_ && permessage_deflate_) {
                    std::string_view out;
                    if (!inflate_message(frag_buf_.data(), frag_buf_.size(), out)) {
                        parse_errors_.fetch_add(1, std::memory_order_relaxed);
                        return;
                    }
                    msg = out;
                }
                frag_active_ = false;
                frag_compressed_ = false;
                frag_buf_.clear();
                dispatch_message(msg, frag_opcode_);
            }
        }

        rx_read_ += header_len + payload_len;
    }

    if (rx_read_ == rx_write_) {
        rx_read_ = rx_write_ = 0;
    } else if (rx_read_ > 0) {
        const size_t remaining = rx_write_ - rx_read_;
        std::memmove(rx_buf_.data(), rx_buf_.data() + rx_read_, remaining);
        rx_read_ = 0;
        rx_write_ = remaining;
    }
}

void KrakenWsClientUsocket::dispatch_message(std::string_view msg, uint8_t opcode) {
    if (opcode == 0x1) {
        messages_.fetch_add(1, std::memory_order_relaxed);
    }
    if (on_msg_ex_) {
        on_msg_ex_(msg, opcode);
        return;
    }
    if (opcode == 0x1 && on_msg_) {
        on_msg_(msg);
    }
}

void KrakenWsClientUsocket::reset_parser_state() {
    rx_read_ = 0;
    rx_write_ = 0;
    frag_active_ = false;
    frag_compressed_ = false;
    frag_buf_.clear();
    handshake_buf_.clear();
    handshake_out_.clear();
    handshake_out_offset_ = 0;
    handshake_out_pending_ = false;
    handshake_debug_logged_ = false;
}

} // namespace adapter
