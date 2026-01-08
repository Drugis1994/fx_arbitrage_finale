#include "hft_ws_client.h"

#include "core/config/params.h"
#include "utils/timer.h"
#include "Websocket/ws_constants.h"
#include "WebSocketHandshake.h"

extern "C" {
#include "libusockets.h"
#include "internal/internal.h"
}

#include <algorithm>
#include <atomic>
#include <cctype>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <limits>
#include <random>
#include <regex>
#include <system_error>

#include <arpa/inet.h>
#include <netdb.h>
#include <netinet/tcp.h>
#include <sys/socket.h>

#include <openssl/err.h>
#include <openssl/ssl.h>

namespace {

struct CaptureConfig {
    bool enabled{false};
    std::string dir;
    uint64_t duration_ns{0};
    uint64_t max_bytes{0};
};

uint64_t parse_u64_env(const char* value, uint64_t default_val) {
    if (!value || !*value) return default_val;
    char* end = nullptr;
    unsigned long long v = std::strtoull(value, &end, 10);
    if (!end || end == value) return default_val;
    return static_cast<uint64_t>(v);
}

CaptureConfig load_capture_config() {
    CaptureConfig cfg{};
    if constexpr (!params::apps::ENABLE_WS_MESSAGE_TAP) {
        return cfg;
    }
    const char* dir = std::getenv("WS_CAPTURE_DIR");
    if (!dir || !*dir) return cfg;
    cfg.enabled = true;
    cfg.dir = dir;

    uint64_t seconds = parse_u64_env(std::getenv("WS_CAPTURE_SECONDS"), 30);
    if (seconds == 0) seconds = 30;
    cfg.duration_ns = seconds * params::timing::NS_PER_SEC;

    cfg.max_bytes = parse_u64_env(std::getenv("WS_CAPTURE_MAX_BYTES"), 0);
    return cfg;
}

const CaptureConfig& get_capture_config() {
    if constexpr (!params::apps::ENABLE_WS_MESSAGE_TAP) {
        static const CaptureConfig cfg{};
        return cfg;
    }
    static const CaptureConfig cfg = load_capture_config();
    return cfg;
}

std::string sanitize_component(std::string_view in) {
    std::string out;
    out.reserve(in.size());
    for (char c : in) {
        if ((c >= 'a' && c <= 'z') ||
            (c >= 'A' && c <= 'Z') ||
            (c >= '0' && c <= '9') ||
            c == '-' || c == '_') {
            out.push_back(c);
        } else {
            out.push_back('_');
        }
    }
    if (out.empty()) out = "unknown";
    return out;
}

std::string_view strip_query(std::string_view s) {
    size_t pos = s.find_first_of("?#");
    if (pos != std::string_view::npos) {
        return s.substr(0, pos);
    }
    return s;
}

uint64_t fnv1a_64(std::string_view sv) {
    uint64_t h = 1469598103934665603ULL;
    for (unsigned char c : sv) {
        h ^= c;
        h *= 1099511628211ULL;
    }
    return h;
}

std::string truncate_component(std::string s, size_t max_len) {
    if (s.size() > max_len) s.resize(max_len);
    if (s.empty()) s = "unknown";
    return s;
}

std::string truncate_one_line(std::string_view s, size_t max_len) {
    std::string out;
    out.reserve(std::min(max_len, s.size()));
    for (char c : s) {
        if (c == '\n' || c == '\r' || c == '\t') {
            c = ' ';
        }
        out.push_back(c);
        if (out.size() >= max_len) break;
    }
    return out;
}

static int bounded_backoff_ms(int attempt, int min_ms, int max_ms) {
    int base = min_ms * (1 << std::min(attempt, params::network::BACKOFF_EXPONENT_MAX));
    if (base > max_ms) base = max_ms;
    static thread_local std::mt19937 rng(std::random_device{}());
    std::uniform_real_distribution<double> dist(params::network::BACKOFF_JITTER_MIN,
                                                 params::network::BACKOFF_JITTER_MAX);
    return static_cast<int>(base * dist(rng));
}

static std::string base64_encode_16(const unsigned char* src) {
    static const char* b64 = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    std::string out;
    out.resize(24);
    int o = 0;
    for (int i = 0; i < 15; i += 3) {
        out[o++] = b64[(src[i] >> 2) & 63];
        out[o++] = b64[((src[i] & 3) << 4) | ((src[i + 1] & 240) >> 4)];
        out[o++] = b64[((src[i + 1] & 15) << 2) | ((src[i + 2] & 192) >> 6)];
        out[o++] = b64[src[i + 2] & 63];
    }
    out[o++] = b64[(src[15] >> 2) & 63];
    out[o++] = b64[((src[15] & 3) << 4)];
    out[o++] = '=';
    out[o++] = '=';
    return out;
}

static std::string generate_sec_key() {
    unsigned char key[16];
    static thread_local std::mt19937 rng(std::random_device{}());
    for (auto &k : key) {
        k = static_cast<unsigned char>(rng() & 0xFF);
    }
    return base64_encode_16(key);
}

static std::string compute_accept(const std::string& sec_key) {
    char out[29];
    char in[24];
    std::memset(in, 0, sizeof(in));
    std::memcpy(in, sec_key.data(), std::min<size_t>(sec_key.size(), 24));
    uWS::WebSocketHandshake::generate(in, out);
    out[28] = '\0';
    return std::string(out, 28);
}

static uint16_t read_u16_be(const char* p) {
    return static_cast<uint16_t>((static_cast<uint16_t>(static_cast<unsigned char>(p[0])) << 8) |
                                 static_cast<uint16_t>(static_cast<unsigned char>(p[1])));
}

static uint64_t read_u64_be(const char* p) {
    uint64_t v = 0;
    for (int i = 0; i < 8; ++i) {
        v = (v << 8) | static_cast<uint64_t>(static_cast<unsigned char>(p[i]));
    }
    return v;
}

static uint32_t random_mask() {
    static thread_local std::mt19937 rng(std::random_device{}());
    return rng();
}

static std::string build_frame(uint8_t opcode, std::string_view payload, bool fin) {
    size_t len = payload.size();
    size_t header = 2;
    if (len < 126) {
        header = 2;
    } else if (len <= 0xFFFF) {
        header = 4;
    } else {
        header = 10;
    }
    header += 4;

    std::string out;
    out.resize(header + len);
    out[0] = static_cast<char>((fin ? 0x80 : 0x00) | (opcode & 0x0F));

    size_t idx = 1;
    if (len < 126) {
        out[idx++] = static_cast<char>(0x80 | static_cast<uint8_t>(len));
    } else if (len <= 0xFFFF) {
        out[idx++] = static_cast<char>(0x80 | 126);
        uint16_t n = static_cast<uint16_t>(len);
        out[idx++] = static_cast<char>((n >> 8) & 0xFF);
        out[idx++] = static_cast<char>(n & 0xFF);
    } else {
        out[idx++] = static_cast<char>(0x80 | 127);
        uint64_t n = static_cast<uint64_t>(len);
        for (int i = 7; i >= 0; --i) {
            out[idx++] = static_cast<char>((n >> (i * 8)) & 0xFF);
        }
    }

    uint32_t mask = random_mask();
    char mask_bytes[4];
    std::memcpy(mask_bytes, &mask, sizeof(mask_bytes));
    std::memcpy(&out[idx], mask_bytes, 4);
    idx += 4;

    for (size_t i = 0; i < len; ++i) {
        out[idx + i] = static_cast<char>(payload[i] ^ mask_bytes[i & 3]);
    }
    return out;
}

static std::string build_control_frame(uint8_t opcode, std::string_view payload) {
    return build_frame(opcode, payload, true);
}

static bool parse_http_status(std::string_view status_line, int& status) {
    size_t sp = status_line.find(' ');
    if (sp == std::string_view::npos) return false;
    size_t sp2 = status_line.find(' ', sp + 1);
    std::string_view code = status_line.substr(sp + 1, sp2 == std::string_view::npos ? status_line.size() : sp2 - sp - 1);
    int s = 0;
    for (char c : code) {
        if (c < '0' || c > '9') return false;
        s = s * 10 + (c - '0');
    }
    status = s;
    return true;
}

static bool ieq(std::string_view a, std::string_view b) {
    if (a.size() != b.size()) return false;
    for (size_t i = 0; i < a.size(); ++i) {
        char ca = a[i];
        char cb = b[i];
        if (ca >= 'A' && ca <= 'Z') ca = static_cast<char>(ca + 32);
        if (cb >= 'A' && cb <= 'Z') cb = static_cast<char>(cb + 32);
        if (ca != cb) return false;
    }
    return true;
}

static std::string_view trim(std::string_view s) {
    while (!s.empty() && (s.front() == ' ' || s.front() == '\t')) s.remove_prefix(1);
    while (!s.empty() && (s.back() == ' ' || s.back() == '\t')) s.remove_suffix(1);
    return s;
}

static int never_low_prio(struct us_socket_t*) { return 0; }

} // namespace

namespace usockets_hft {

HftWsClient::HftWsClient(Loop& loop,
                         const std::string& url,
                         MessageCb on_msg,
                         ErrorCb on_err)
    : loop_(loop)
    , ping_timer_(loop_)
    , reconnect_timer_(loop_)
    , sub_delay_timer_(loop_)
    , connect_timer_(loop_)
    , url_(url)
    , on_msg_(std::move(on_msg))
    , on_err_(std::move(on_err))
{
    loop_native_ = loop_.native_loop();
    std::regex re(R"(wss?://([^/:]+)(?::([0-9]+))?(/.*)?)");
    std::smatch m;
    if (std::regex_match(url_, m, re)) {
        host_ = m[1];
        port_ = m[2].matched ? std::string(m[2]) : (url_.rfind("wss://", 0) == 0 ? "443" : "80");
        target_ = m[3].matched ? std::string(m[3]) : std::string("/");
        use_ssl_ = (url_.rfind("wss://", 0) == 0);
    }

    backoff_min_ms_ = ws::INITIAL_BACKOFF_MS;
    backoff_max_ms_ = ws::MAX_BACKOFF_MS;
    sub_delay_ms_ = params::network::SUB_DELAY_MS;

    const auto& cap_cfg = get_capture_config();
    if (cap_cfg.enabled) {
        capture_.enabled = true;
        capture_.duration_ns = cap_cfg.duration_ns;
        capture_.max_bytes = cap_cfg.max_bytes;
        capture_.dir = cap_cfg.dir;
        std::error_code ec;
        std::filesystem::create_directories(capture_.dir, ec);
        if (ec) {
            capture_.enabled = false;
            capture_.done = true;
        }
    }
}

HftWsClient::~HftWsClient() {
    capture_close();
    running_.store(false, std::memory_order_relaxed);
}

void HftWsClient::set_debug_frames(int max_frames) {
    if (max_frames <= 0) {
        debug_frames_left_ = 0;
        debug_frames_total_ = 0;
        return;
    }
    debug_frames_left_ = max_frames;
    debug_frames_total_ = max_frames;
}

void HftWsClient::set_debug_subscribe(bool enable) {
    debug_subscribe_ = enable;
}

void HftWsClient::ensure_context() {
    if (socket_ctx_) return;

    if (!loop_native_) {
        loop_native_ = loop_.native_loop();
    }
    if (!loop_native_) return;

    us_socket_context_options_t options{};
    socket_ctx_ = us_create_socket_context(use_ssl_ ? 1 : 0, loop_native_, sizeof(HftWsClient*), options);
    if (!socket_ctx_) return;

    socket_ctx_->is_low_prio = never_low_prio;

    if (use_ssl_) {
        us_socket_context_on_open(1, socket_ctx_, &HftWsClient::on_open<1>);
        us_socket_context_on_data(1, socket_ctx_, &HftWsClient::on_data<1>);
        us_socket_context_on_writable(1, socket_ctx_, &HftWsClient::on_writable<1>);
        us_socket_context_on_close(1, socket_ctx_, &HftWsClient::on_close<1>);
        us_socket_context_on_end(1, socket_ctx_, &HftWsClient::on_end<1>);
        us_socket_context_on_connect_error(1, socket_ctx_, &HftWsClient::on_connect_error<1>);
    } else {
        us_socket_context_on_open(0, socket_ctx_, &HftWsClient::on_open<0>);
        us_socket_context_on_data(0, socket_ctx_, &HftWsClient::on_data<0>);
        us_socket_context_on_writable(0, socket_ctx_, &HftWsClient::on_writable<0>);
        us_socket_context_on_close(0, socket_ctx_, &HftWsClient::on_close<0>);
        us_socket_context_on_end(0, socket_ctx_, &HftWsClient::on_end<0>);
        us_socket_context_on_connect_error(0, socket_ctx_, &HftWsClient::on_connect_error<0>);
    }

    if (use_ssl_) {
        auto* ctx_ext = static_cast<HftWsClient**>(us_socket_context_ext(1, socket_ctx_));
        *ctx_ext = this;
    } else {
        auto* ctx_ext = static_cast<HftWsClient**>(us_socket_context_ext(0, socket_ctx_));
        *ctx_ext = this;
    }
}

void HftWsClient::start() {
    if (host_.empty()) {
        if (on_err_) on_err_("ws_client_async: invalid URL");
        return;
    }
    if (running_.load(std::memory_order_relaxed)) {
        return;
    }
    running_.store(true, std::memory_order_relaxed);
    connected_.store(false, std::memory_order_relaxed);
    handshake_in_flight_.store(false, std::memory_order_relaxed);
    retry_count_ = 0;

    if (debug_subscribe_) {
        std::fprintf(stderr,
                     "[ws-debug] connect_start venue_id=%d url=%s host=%s target=%s\n",
                     venue_id_, url_.c_str(), host_.c_str(), target_.c_str());
    }

    loop_.post([self = shared_from_this()]() {
        self->do_resolve();
    });
}

void HftWsClient::stop() {
    connected_.store(false, std::memory_order_relaxed);
    running_.store(false, std::memory_order_release);

    loop_.post([self = shared_from_this()]() {
        self->ping_timer_.cancel();
        self->reconnect_timer_.cancel();
        self->sub_delay_timer_.cancel();
        self->connect_timer_.cancel();

        self->write_queue_.clear();
        self->write_in_flight_ = false;

        self->rx_buf_.clear();
        self->rx_start_ = 0;
        self->fragment_buf_.clear();
        self->fragment_in_progress_ = false;
        self->handshake_buf_.clear();
        self->handshake_request_.clear();
        self->handshake_write_offset_ = 0;
        self->handshake_write_pending_ = false;
        self->handshake_in_flight_.store(false, std::memory_order_relaxed);

        self->capture_close();

        self->close_socket(true);

        if (self->restart_requested_.exchange(false, std::memory_order_relaxed)) {
            self->running_.store(true, std::memory_order_relaxed);
            self->connected_.store(false, std::memory_order_relaxed);
            self->retry_count_ = 0;
            self->do_resolve();
        }
    });
}

void HftWsClient::restart() {
    if (handshake_in_flight_.load(std::memory_order_relaxed)) {
        return;
    }
    if (restart_requested_.exchange(true, std::memory_order_relaxed)) {
        return;
    }
    stop();
}

void HftWsClient::do_resolve() {
    if (!running_.load(std::memory_order_relaxed)) {
        return;
    }
    if (connected_.load(std::memory_order_relaxed) ||
        handshake_in_flight_.load(std::memory_order_relaxed)) {
        return;
    }

    connect_host_.clear();
    connect_port_ = 0;

    struct addrinfo hints;
    std::memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;

    struct addrinfo* result = nullptr;
    int rc = getaddrinfo(host_.c_str(), port_.c_str(), &hints, &result);
    if (rc != 0) [[unlikely]] {
        char buf[params::buffers::ERROR_BUFFER_SIZE];
        std::snprintf(buf, sizeof(buf), "ws_client_async: resolve failed %s", gai_strerror(rc));
        handle_error_message(buf);
        return;
    }

    auto select_addr = [&](int family) -> bool {
        for (struct addrinfo* ai = result; ai; ai = ai->ai_next) {
            if (ai->ai_family != family || !ai->ai_addr) continue;
            char host_buf[INET6_ADDRSTRLEN];
            host_buf[0] = '\0';
            if (family == AF_INET) {
                auto* sa = reinterpret_cast<struct sockaddr_in*>(ai->ai_addr);
                if (!inet_ntop(AF_INET, &sa->sin_addr, host_buf, sizeof(host_buf))) {
                    continue;
                }
                connect_port_ = ntohs(sa->sin_port);
            } else {
                auto* sa = reinterpret_cast<struct sockaddr_in6*>(ai->ai_addr);
                if (!inet_ntop(AF_INET6, &sa->sin6_addr, host_buf, sizeof(host_buf))) {
                    continue;
                }
                connect_port_ = ntohs(sa->sin6_port);
            }
            connect_host_ = host_buf;
            return true;
        }
        return false;
    };

    bool found = select_addr(AF_INET) || select_addr(AF_INET6);
    freeaddrinfo(result);

    if (!found || connect_host_.empty() || connect_port_ <= 0) {
        handle_error_message("ws_client_async: resolve empty");
        return;
    }

    do_connect();
}

void HftWsClient::do_connect() {
    ensure_context();
    if (!socket_ctx_) {
        handle_error_message("ws_client_async: socket context missing");
        return;
    }

    if (connect_host_.empty() || connect_port_ <= 0) {
        handle_error_message("ws_client_async: resolve missing connect target");
        return;
    }

    socket_ = us_socket_context_connect(use_ssl_ ? 1 : 0, socket_ctx_,
                                        connect_host_.c_str(), connect_port_,
                                        nullptr, 0, 0);
    if (!socket_) {
        handle_error_message("ws_client_async: connect failed");
        return;
    }

    connect_timer_.start_once_ms(
        static_cast<int>(params::network::WS_CONNECT_TIMEOUT_SEC * params::timing::MS_PER_SEC),
        [self = shared_from_this()]() {
            if (!self->connected_.load(std::memory_order_relaxed)) {
                self->handle_error_message("ws_client_async: connect timeout");
                self->close_socket(true);
            }
        });
}

void HftWsClient::handle_open(us_socket_t* s) {
    socket_ = s;

    int fd = us_poll_fd(reinterpret_cast<us_poll_t*>(s));
    if (fd >= 0) {
        int one = 1;
        int rcvbuf = static_cast<int>(params::buffers::SO_RCVBUF_SIZE);
        int sndbuf = static_cast<int>(params::buffers::SO_SNDBUF_SIZE);
        setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &one, sizeof(one));
        setsockopt(fd, SOL_SOCKET, SO_RCVBUF, &rcvbuf, sizeof(rcvbuf));
        setsockopt(fd, SOL_SOCKET, SO_SNDBUF, &sndbuf, sizeof(sndbuf));
        setsockopt(fd, SOL_SOCKET, SO_KEEPALIVE, &one, sizeof(one));
#ifdef __linux__
        setsockopt(fd, IPPROTO_TCP, TCP_QUICKACK, &one, sizeof(one));
#endif
    }

    if (use_ssl_) {
        auto* native = static_cast<SSL*>(us_socket_get_native_handle(1, s));
        if (native && !host_.empty()) {
            if (!SSL_set_tlsext_host_name(native, host_.c_str())) {
                handle_error_message("ws_client_async: ssl_sni failed");
                close_socket(true);
                return;
            }
        }
    }

    send_handshake();
}

void HftWsClient::send_handshake() {
    if (!socket_) return;

    last_handshake_status_ = 0;
    sec_key_ = generate_sec_key();
    expected_accept_ = compute_accept(sec_key_);

    std::string host_header = host_ + ':' + port_;
    if (!host_header_override_.empty()) {
        host_header = host_header_override_;
    }

    std::string req;
    req.reserve(256 + target_.size() + host_header.size());
    req += "GET ";
    req += target_;
    req += " HTTP/1.1\r\n";
    req += "Host: ";
    req += host_header;
    req += "\r\n";
    req += "Upgrade: websocket\r\n";
    req += "Connection: Upgrade\r\n";
    req += "Sec-WebSocket-Key: ";
    req += sec_key_;
    req += "\r\n";
    req += "Sec-WebSocket-Version: 13\r\n";
    req += "User-Agent: ws_client_async\r\n";
    if (!origin_header_.empty()) {
        req += "Origin: ";
        req += origin_header_;
        req += "\r\n";
    }
    req += "\r\n";

    handshake_in_flight_.store(true, std::memory_order_relaxed);
    handshake_buf_.clear();
    handshake_request_ = std::move(req);
    handshake_write_offset_ = 0;
    handshake_write_pending_ = true;

    handle_writable(socket_);
}

void HftWsClient::handle_handshake_data(std::string_view data) {
    handshake_buf_.append(data.data(), data.size());

    size_t header_end = handshake_buf_.find("\r\n\r\n");
    if (header_end == std::string::npos) {
        return;
    }

    handshake_in_flight_.store(false, std::memory_order_relaxed);

    std::string_view headers(handshake_buf_.data(), header_end);
    size_t line_end = headers.find("\r\n");
    if (line_end == std::string::npos) {
        handle_error_message("ws_client_async: handshake invalid status line");
        return;
    }

    int status = 0;
    if (!parse_http_status(headers.substr(0, line_end), status)) {
        handle_error_message("ws_client_async: handshake invalid status line");
        return;
    }
    last_handshake_status_ = status;

    bool accept_ok = false;
    bool accept_seen = false;
    std::string_view accept_val;
    size_t pos = line_end + 2;
    while (pos < headers.size()) {
        size_t next = headers.find("\r\n", pos);
        std::string_view line;
        if (next == std::string::npos) {
            line = headers.substr(pos);
            pos = headers.size();
        } else {
            line = headers.substr(pos, next - pos);
            pos = next + 2;
        }
        if (line.empty()) continue;
        size_t colon = line.find(':');
        if (colon == std::string_view::npos) continue;
        std::string_view key = trim(line.substr(0, colon));
        std::string_view val = trim(line.substr(colon + 1));
        if (debug_subscribe_) {
            std::string key_str = truncate_one_line(key, 64);
            std::string val_str = truncate_one_line(val, 120);
            std::fprintf(stderr,
                         "[ws-debug] handshake_header venue_id=%d key=%s val=%s\n",
                         venue_id_, key_str.c_str(), val_str.c_str());
        }
        if (ieq(key, "sec-websocket-accept")) {
            accept_seen = true;
            accept_val = val;
            accept_ok = (val == expected_accept_);
        }
    }

    if (status != 101 || !accept_ok) {
        if (debug_subscribe_) {
            std::string accept_str = accept_seen ? std::string(accept_val) : std::string("-");
            std::string headers_line = truncate_one_line(headers, 400);
            std::fprintf(stderr,
                         "[ws-debug] handshake_reject venue_id=%d status=%d accept_ok=%d accept_seen=%d accept=%s expected=%s host=%s target=%s headers=%s\n",
                         venue_id_, status, accept_ok ? 1 : 0, accept_seen ? 1 : 0,
                         accept_str.c_str(), expected_accept_.c_str(),
                         host_.c_str(), target_.c_str(), headers_line.c_str());
        }
        handle_error_message("ws_client_async: handshake rejected");
        return;
    }

    handshake_in_flight_.store(false, std::memory_order_relaxed);
    connected_.store(true, std::memory_order_relaxed);
    retry_count_ = 0;

    reconnect_timer_.cancel();
    connect_timer_.cancel();
    last_handshake_status_ = 0;

    if (debug_subscribe_) {
        std::fprintf(stderr,
                     "[ws-debug] handshake_ok venue_id=%d host=%s target=%s\n",
                     venue_id_, host_.c_str(), target_.c_str());
    }

    size_t extra_start = header_end + 4;
    if (handshake_buf_.size() > extra_start) {
        size_t extra = handshake_buf_.size() - extra_start;
        size_t prev = rx_buf_.size();
        rx_buf_.resize(prev + extra);
        std::memcpy(rx_buf_.data() + prev, handshake_buf_.data() + extra_start, extra);
    }
    handshake_buf_.clear();

    if (on_connect_cb_) {
        on_connect_cb_();
    }

    if (ping_interval_sec_ > 0) {
        start_ping_timer();
    }

    if (!rx_buf_.empty()) {
        parse_frames();
    }

    send_subscriptions();
    start_next_write();
}

void HftWsClient::handle_data(us_socket_t* s, std::string_view data) {
    (void)s;
    ++read_count_;

    if (!running_.load(std::memory_order_relaxed)) {
        return;
    }

    if (data.empty()) {
        return;
    }

    if (!connected_.load(std::memory_order_relaxed)) {
        if (handshake_in_flight_.load(std::memory_order_relaxed)) {
            handle_handshake_data(data);
        }
        return;
    }

    size_t prev = rx_buf_.size();
    rx_buf_.resize(prev + data.size());
    std::memcpy(rx_buf_.data() + prev, data.data(), data.size());
    parse_frames();
}

void HftWsClient::send_subscriptions() {
    {
        std::lock_guard<std::mutex> lock(payload_mutex_);
        pending_subs_ = write_payloads_;
    }
    sub_send_idx_ = 0;

    if (debug_subscribe_) {
        std::fprintf(stderr,
                     "[ws-debug] sub_prepare venue_id=%d count=%zu\n",
                     venue_id_, pending_subs_.size());
    }

    if (pending_subs_.empty()) {
        return;
    }

    send_next_subscription();
}

void HftWsClient::send_next_subscription() {
    if (!running_.load(std::memory_order_relaxed) || sub_send_idx_ >= pending_subs_.size()) {
        pending_subs_.clear();
        sub_send_idx_ = 0;
        return;
    }

    const std::string& msg = pending_subs_[sub_send_idx_];
    if (debug_subscribe_) {
        last_sub_idx_ = sub_send_idx_;
        last_sub_payload_ = truncate_one_line(msg, 200);
        size_t queued = pending_write_bytes_unsafe();
        std::fprintf(stderr,
                     "[ws-debug] sub_send venue_id=%d host=%s target=%s idx=%zu queued_bytes=%zu payload=%s\n",
                     venue_id_, host_.c_str(), target_.c_str(),
                     last_sub_idx_, queued, last_sub_payload_.c_str());
    }
    enqueue_frame(build_frame(0x1, msg, true), [self = shared_from_this()](bool success) {
        self->on_subscription_sent(success);
    });
}

void HftWsClient::on_subscription_sent(bool success) {
    if (debug_subscribe_) {
        size_t queued = pending_write_bytes_unsafe();
        std::fprintf(stderr,
                     "[ws-debug] sub_result venue_id=%d idx=%zu ok=%d queued_bytes=%zu payload=%s\n",
                     venue_id_, last_sub_idx_, success ? 1 : 0, queued,
                     last_sub_payload_.c_str());
    }
    if (!success) {
        pending_subs_.clear();
        sub_send_idx_ = 0;
        return;
    }

    ++sub_send_idx_;
    if (sub_send_idx_ < pending_subs_.size()) {
        if (sub_delay_ms_ > 0) {
            sub_delay_timer_.start_once_ms(
                sub_delay_ms_,
                [self = shared_from_this()]() {
                    self->on_sub_delay();
                });
            return;
        }
        send_next_subscription();
    } else {
        pending_subs_.clear();
        sub_send_idx_ = 0;
    }
}

void HftWsClient::on_sub_delay() {
    send_next_subscription();
}

void HftWsClient::parse_frames() {
    size_t pos = rx_start_;
    size_t available = (rx_buf_.size() >= rx_start_) ? (rx_buf_.size() - rx_start_) : 0;

    while (available >= 2) {
        const char* base = rx_buf_.data() + pos;
        uint8_t b0 = static_cast<uint8_t>(base[0]);
        uint8_t b1 = static_cast<uint8_t>(base[1]);
        bool fin = (b0 & 0x80) != 0;
        uint8_t opcode = b0 & 0x0F;
        bool masked = (b1 & 0x80) != 0;
        uint64_t payload_len = b1 & 0x7F;
        size_t header_len = 2;

        if ((b0 & 0x70) != 0) {
            handle_error_message("ws_client_async: protocol rsv bits set");
            return;
        }

        if (opcode > 0xA || (opcode >= 0x3 && opcode <= 0x7)) {
            handle_error_message("ws_client_async: invalid opcode");
            return;
        }
        if (opcode >= 0x8 && !fin) {
            handle_error_message("ws_client_async: invalid control frame");
            return;
        }

        if (payload_len == 126) {
            if (available < 4) break;
            payload_len = read_u16_be(base + 2);
            header_len = 4;
        } else if (payload_len == 127) {
            if (available < 10) break;
            payload_len = read_u64_be(base + 2);
            header_len = 10;
        }

        if (masked) {
            if (available < header_len + 4) break;
            header_len += 4;
        }

        if (payload_len > static_cast<uint64_t>(std::numeric_limits<size_t>::max())) {
            handle_error_message("ws_client_async: payload too large");
            return;
        }

        size_t frame_size = header_len + static_cast<size_t>(payload_len);
        if (available < frame_size) break;

        if (max_message_bytes_ > 0 && payload_len > max_message_bytes_) [[unlikely]] {
            if (on_err_) {
                char buf[params::buffers::WS_TEMP_BUFFER_SMALL];
                snprintf(buf, sizeof(buf), "ws_client_async: drop message size=%llu limit=%zu",
                         static_cast<unsigned long long>(payload_len), max_message_bytes_);
                on_err_(buf);
            }
            pos += frame_size;
            available = rx_buf_.size() - pos;
            continue;
        }

        const char* payload = base + header_len;
        std::string tmp_unmasked;
        if (masked) {
            const char* mask = base + (header_len - 4);
            tmp_unmasked.resize(static_cast<size_t>(payload_len));
            for (size_t i = 0; i < payload_len; ++i) {
                tmp_unmasked[i] = static_cast<char>(payload[i] ^ mask[i & 3]);
            }
            payload = tmp_unmasked.data();
        }

        if (opcode == 0x8) {
            connected_.store(false, std::memory_order_relaxed);
            handle_error_message("ws_client_async: close frame");
            return;
        }
        if (opcode == 0x9) {
            enqueue_frame(build_control_frame(0xA, std::string_view(payload, static_cast<size_t>(payload_len))), nullptr);
            pos += frame_size;
            available = rx_buf_.size() - pos;
            continue;
        }
        if (opcode == 0xA) {
            uint64_t t = timer::mono_ms();
            uint64_t lp = last_ping_ms_.load(std::memory_order_relaxed);
            if (lp != 0 && t >= lp)
                last_pong_rtt_ms_.store(t - lp, std::memory_order_relaxed);
            pos += frame_size;
            available = rx_buf_.size() - pos;
            continue;
        }

        if (opcode == 0x0 || opcode == 0x1 || opcode == 0x2) {
            if (!handle_data_frame(opcode, fin, payload, static_cast<size_t>(payload_len))) {
                return;
            }
        }

        pos += frame_size;
        available = rx_buf_.size() - pos;
    }

    rx_start_ = pos;
    if (rx_start_ > 0 && rx_start_ > (rx_buf_.size() / 2)) {
        rx_buf_.erase(rx_buf_.begin(), rx_buf_.begin() + static_cast<std::ptrdiff_t>(rx_start_));
        rx_start_ = 0;
    }
}

bool HftWsClient::handle_data_frame(uint8_t opcode, bool fin, const char* payload, size_t len) {
    auto log_frame = [&](uint8_t op, std::string_view payload_sv) {
        if (debug_frames_left_ <= 0) return;
        const char* op_name = "other";
        if (op == 0x1) op_name = "text";
        else if (op == 0x2) op_name = "binary";
        std::string trunc = truncate_one_line(payload_sv, 200);
        std::fprintf(stderr,
                     "[ws-debug] frame venue_id=%d opcode=%s len=%zu payload=%s\n",
                     venue_id_, op_name, payload_sv.size(), trunc.c_str());
        --debug_frames_left_;
    };

    if (opcode == 0x0) {
        if (!fragment_in_progress_) {
            handle_error_message("ws_client_async: unexpected continuation");
            return false;
        }
        if (max_message_bytes_ > 0 &&
            fragment_buf_.size() + len > max_message_bytes_) [[unlikely]] {
            handle_error_message("ws_client_async: fragmented message too large");
            return false;
        }
        fragment_buf_.append(payload, len);
        if (fin) {
            log_frame(fragment_opcode_, std::string_view(fragment_buf_));
            if constexpr (params::apps::ENABLE_WS_MESSAGE_TAP) {
                if (capture_.enabled && !capture_.done) {
                    capture_payload(std::string_view(fragment_buf_));
                }
            }
            if (on_msg_) {
                try {
                    on_msg_(std::string_view(fragment_buf_));
                } catch (...) {
                    if (on_err_) on_err_("ws_client_async: on_msg exception");
                }
            }
            fragment_buf_.clear();
            fragment_in_progress_ = false;
            fragment_opcode_ = 0;
        }
        return true;
    }

    if (fragment_in_progress_) {
        handle_error_message("ws_client_async: overlapping fragments");
        return false;
    }

    if (!fin) {
        fragment_in_progress_ = true;
        fragment_opcode_ = opcode;
        if (max_message_bytes_ > 0 && len > max_message_bytes_) [[unlikely]] {
            handle_error_message("ws_client_async: fragmented message too large");
            return false;
        }
        fragment_buf_.assign(payload, len);
        return true;
    }

    log_frame(opcode, std::string_view(payload, len));
    if (on_msg_) {
        if constexpr (params::apps::ENABLE_WS_MESSAGE_TAP) {
            if (capture_.enabled && !capture_.done) {
                capture_payload(std::string_view(payload, len));
            }
        }
        try {
            on_msg_(std::string_view(payload, len));
        } catch (...) {
            if (on_err_) on_err_("ws_client_async: on_msg exception");
        }
    }
    return true;
}

void HftWsClient::start_ping_timer() {
    if (ping_interval_sec_ <= 0) return;
    ping_timer_.start_once_ms(
        static_cast<int>(ping_interval_sec_ * params::timing::MS_PER_SEC),
        [self = shared_from_this()]() {
            self->on_ping_timer();
        });
}

void HftWsClient::on_ping_timer() {
    if (!running_.load(std::memory_order_relaxed))
        return;

    last_ping_ms_.store(timer::mono_ms(), std::memory_order_relaxed);
    enqueue_frame(build_control_frame(0x9, std::string_view{}), nullptr);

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
        enqueue_frame(build_frame(0x1, app_msg, true), nullptr);
    }

    start_ping_timer();
}

void HftWsClient::handle_error_message(std::string_view msg) {
    if (!running_.load(std::memory_order_relaxed))
        return;

    connected_.store(false, std::memory_order_relaxed);
    handshake_in_flight_.store(false, std::memory_order_relaxed);

    if (debug_subscribe_) {
        std::string trunc = truncate_one_line(msg, 200);
        std::fprintf(stderr, "[ws-debug] error venue_id=%d msg=%s\n",
                     venue_id_, trunc.c_str());
    }

    if (on_err_) {
        on_err_(msg);
    }

    schedule_reconnect();
}

void HftWsClient::schedule_reconnect() {
    if (!running_.load(std::memory_order_relaxed))
        return;

    loop_.post([self = shared_from_this()]() {
        if (!self->running_.load(std::memory_order_relaxed))
            return;

        if (self->max_retries_ > 0 && self->retry_count_ >= self->max_retries_) {
            if (self->on_err_) self->on_err_("ws_client_async: max retries reached");
            return;
        }

        if (self->connected_.load(std::memory_order_relaxed)) {
            return;
        }

        if (self->handshake_in_flight_.load(std::memory_order_relaxed)) {
            if (self->on_err_) {
                self->on_err_("ws_client_async: reconnect suppressed (handshake in flight)");
            }
            return;
        }

        self->ping_timer_.cancel();
        self->sub_delay_timer_.cancel();
        self->reconnect_timer_.cancel();
        self->connect_timer_.cancel();

        int attempt = self->retry_count_++;
        int sleep_ms = bounded_backoff_ms(attempt, self->backoff_min_ms_, self->backoff_max_ms_);
        int hs_status = self->last_handshake_status_;
        self->last_handshake_status_ = 0;
        if (hs_status == 429) {
            int rl_ms = bounded_backoff_ms(attempt,
                                           params::network::RL_BACKOFF_INITIAL_MS,
                                           params::network::RL_BACKOFF_MAX_MS);
            if (rl_ms > sleep_ms) sleep_ms = rl_ms;
        }

        if (self->on_err_) {
            char buf[params::buffers::WS_TEMP_BUFFER_SMALL];
            if (hs_status == 429) {
                snprintf(buf, sizeof(buf),
                         "ws_client_async: reconnect in %dms (attempt %d, 429)",
                         sleep_ms, self->retry_count_);
            } else {
                snprintf(buf, sizeof(buf), "ws_client_async: reconnect in %dms (attempt %d)",
                         sleep_ms, self->retry_count_);
            }
            self->on_err_(buf);
        }

        auto finalize = [self, sleep_ms]() {
            self->rx_buf_.clear();
            self->rx_start_ = 0;
            self->fragment_buf_.clear();
            self->fragment_in_progress_ = false;
            self->write_queue_.clear();
            self->write_in_flight_ = false;
            self->handshake_buf_.clear();
            self->handshake_request_.clear();
            self->handshake_write_offset_ = 0;
            self->handshake_write_pending_ = false;
            self->reconnect_timer_.start_once_ms(
                sleep_ms,
                [self]() {
                    if (self->running_.load(std::memory_order_relaxed)) {
                        self->do_resolve();
                    }
                });
        };

        self->close_socket(true);
        finalize();
    });
}

void HftWsClient::close_socket(bool suppress_error) {
    suppress_on_close_error_.store(suppress_error, std::memory_order_relaxed);
    handshake_in_flight_.store(false, std::memory_order_relaxed);
    connected_.store(false, std::memory_order_relaxed);

    if (!socket_) {
        suppress_on_close_error_.store(false, std::memory_order_relaxed);
        return;
    }

    us_socket_t* s = socket_;
    socket_ = nullptr;

    if (us_socket_is_established(use_ssl_ ? 1 : 0, s)) {
        us_socket_close(use_ssl_ ? 1 : 0, s, 0, nullptr);
    } else {
        us_socket_close_connecting(use_ssl_ ? 1 : 0, s);
    }

    cleanup_closed_sockets();
    suppress_on_close_error_.store(false, std::memory_order_relaxed);
}

void HftWsClient::cleanup_closed_sockets() {
    if (loop_native_) {
        us_internal_free_closed_sockets(loop_native_);
    }
}

void HftWsClient::set_write_payload(const std::string& msg) {
    std::lock_guard<std::mutex> lock(payload_mutex_);
    write_payloads_.clear();
    write_payloads_.push_back(msg);
}

void HftWsClient::add_write_payload(const std::string& msg) {
    std::lock_guard<std::mutex> lock(payload_mutex_);
    write_payloads_.push_back(msg);
}

void HftWsClient::set_app_ping_payload(const std::string& msg) {
    std::lock_guard<std::mutex> lock(payload_mutex_);
    app_ping_payload_ = msg;
    app_ping_cb_ = nullptr;
}

void HftWsClient::set_app_ping_builder(AppPingCb cb) {
    std::lock_guard<std::mutex> lock(payload_mutex_);
    app_ping_cb_ = std::move(cb);
    app_ping_payload_.clear();
}

bool HftWsClient::send(std::string msg) {
    if (!running_.load(std::memory_order_relaxed)) return false;

    loop_.post([self = shared_from_this(), msg = std::move(msg)]() {
        self->enqueue_frame(build_frame(0x1, msg, true), nullptr);
    });
    return true;
}

void HftWsClient::send_async(std::string msg, SendCb on_done) {
    if (!running_.load(std::memory_order_relaxed)) {
        if (on_done) on_done(false);
        return;
    }

    loop_.post([self = shared_from_this(), msg = std::move(msg), on_done]() {
        WriteCb cb;
        if (on_done) {
            cb = [on_done](bool ok) {
                on_done(ok);
            };
        }
        self->enqueue_frame(build_frame(0x1, msg, true), cb);
    });
}

void HftWsClient::enqueue_frame(std::string frame, WriteCb cb) {
    if (frame.empty()) {
        if (cb) cb(false);
        return;
    }
    write_queue_.push_back(WriteReq{std::move(frame), cb, 0});
    start_next_write();
}

void HftWsClient::start_next_write() {
    if (write_in_flight_ || write_queue_.empty())
        return;

    if (!connected_.load(std::memory_order_relaxed) || handshake_in_flight_.load(std::memory_order_relaxed)) {
        return;
    }

    write_in_flight_ = true;
    send_current_write();
}

void HftWsClient::send_current_write() {
    if (!socket_ || write_queue_.empty()) {
        write_in_flight_ = false;
        return;
    }

    auto& req = write_queue_.front();
    size_t remaining = req.frame.size() - req.offset;
    if (remaining == 0) {
        complete_write(true);
        return;
    }

    int wrote = us_socket_write(use_ssl_ ? 1 : 0, socket_,
                                req.frame.data() + req.offset,
                                static_cast<int>(remaining), 0);

    if (wrote > 0) {
        req.offset += static_cast<size_t>(wrote);
    }

    if (req.offset >= req.frame.size()) {
        complete_write(true);
    }
}

void HftWsClient::complete_write(bool success) {
    if (!write_queue_.empty()) {
        auto cb = write_queue_.front().cb;
        write_queue_.pop_front();
        if (cb) cb(success);
    }

    write_in_flight_ = false;
    if (!success) {
        write_queue_.clear();
        handle_error_message("ws_client_async: write failed");
        return;
    }

    if (!write_queue_.empty()) {
        start_next_write();
    }
}

size_t HftWsClient::pending_write_bytes_unsafe() const {
    size_t total = 0;
    for (const auto& req : write_queue_) {
        if (req.frame.size() > req.offset) {
            total += req.frame.size() - req.offset;
        }
    }
    return total;
}

void HftWsClient::handle_writable(us_socket_t* s) {
    (void)s;
    if (!handshake_write_pending_) {
        if (write_in_flight_) {
            send_current_write();
        }
        return;
    }

    if (handshake_request_.empty()) {
        handshake_write_pending_ = false;
        return;
    }

    size_t remaining = handshake_request_.size() - handshake_write_offset_;
    if (remaining == 0) {
        handshake_write_pending_ = false;
        return;
    }

    int wrote = us_socket_write(use_ssl_ ? 1 : 0, socket_,
                                handshake_request_.data() + handshake_write_offset_,
                                static_cast<int>(remaining), 0);
    if (wrote > 0) {
        handshake_write_offset_ += static_cast<size_t>(wrote);
    }

    if (handshake_write_offset_ >= handshake_request_.size()) {
        handshake_request_.clear();
        handshake_write_pending_ = false;
        handshake_write_offset_ = 0;
    }
}

void HftWsClient::handle_close(us_socket_t* s) {
    (void)s;
    socket_ = nullptr;
    connected_.store(false, std::memory_order_relaxed);
    handshake_in_flight_.store(false, std::memory_order_relaxed);
    write_queue_.clear();
    write_in_flight_ = false;

    cleanup_closed_sockets();

    if (!running_.load(std::memory_order_relaxed)) {
        return;
    }

    if (suppress_on_close_error_.load(std::memory_order_relaxed)) {
        return;
    }

    handle_error_message("ws_client_async: socket closed");
}

void HftWsClient::handle_end(us_socket_t* s) {
    if (!s) return;
    if (!us_socket_is_closed(use_ssl_ ? 1 : 0, s)) {
        us_socket_close(use_ssl_ ? 1 : 0, s, 0, nullptr);
    }
}

void HftWsClient::handle_connect_error(us_socket_t* s, int code) {
    (void)s;
    if (!running_.load(std::memory_order_relaxed)) {
        return;
    }

    handshake_in_flight_.store(false, std::memory_order_relaxed);
    connected_.store(false, std::memory_order_relaxed);

    if (on_err_) {
        char buf[params::buffers::ERROR_BUFFER_SIZE];
        snprintf(buf, sizeof(buf), "ws_client_async: connect error %d", code);
        on_err_(buf);
    }
    if (debug_subscribe_) {
        std::fprintf(stderr, "[ws-debug] connect_error venue_id=%d code=%d\n",
                     venue_id_, code);
    }

    cleanup_closed_sockets();
    schedule_reconnect();
}

void HftWsClient::capture_payload(std::string_view payload) {
    if (!capture_.enabled || capture_.done) return;
    if (payload.empty()) return;

    if (!capture_.fp) {
        static std::atomic<uint64_t> seq{0};
        uint64_t id = seq.fetch_add(1, std::memory_order_relaxed);
        std::string host_safe = truncate_component(sanitize_component(strip_query(host_)), 32);
        std::string target_safe = truncate_component(sanitize_component(strip_query(target_)), 32);
        uint64_t url_hash = fnv1a_64(url_);
        char path_buf[512];
        snprintf(path_buf, sizeof(path_buf), "%s/ws_%d_%s_%s_%016llx_%llu.wscap",
                 capture_.dir.c_str(),
                 venue_id_,
                 host_safe.c_str(),
                 target_safe.c_str(),
                 static_cast<unsigned long long>(url_hash),
                 static_cast<unsigned long long>(id));
        capture_.path = path_buf;
        capture_.fp = std::fopen(capture_.path.c_str(), "wb");
        if (!capture_.fp) {
            capture_.enabled = false;
            capture_.done = true;
            return;
        }
        capture_.io_buf.resize(1 << 20);
        std::setvbuf(capture_.fp, capture_.io_buf.data(), _IOFBF, capture_.io_buf.size());

        capture_.start_cycles = timer::mono_cycles();
        uint64_t duration_cycles = ns_to_tsc(capture_.duration_ns);
        if (duration_cycles > 0) {
            capture_.use_cycles = true;
            capture_.end_cycles = capture_.start_cycles + duration_cycles;
        } else {
            capture_.use_cycles = false;
            capture_.end_ns = timer::mono_ns() + capture_.duration_ns;
        }
    }

    if (capture_.use_cycles) {
        if (timer::mono_cycles() >= capture_.end_cycles) {
            capture_close();
            return;
        }
    } else if (timer::mono_ns() >= capture_.end_ns) {
        capture_close();
        return;
    }

    size_t write_len = sizeof(uint32_t) + payload.size();
    if (capture_.max_bytes > 0 &&
        capture_.bytes_written + write_len > capture_.max_bytes) {
        capture_close();
        return;
    }

    uint32_t len = static_cast<uint32_t>(payload.size());
    if (std::fwrite(&len, sizeof(len), 1, capture_.fp) != 1) {
        capture_close();
        return;
    }
    if (std::fwrite(payload.data(), 1, payload.size(), capture_.fp) != payload.size()) {
        capture_close();
        return;
    }

    capture_.bytes_written += write_len;
}

void HftWsClient::capture_close() {
    if (capture_.fp) {
        std::fclose(capture_.fp);
        capture_.fp = nullptr;
    }
    if (capture_.enabled) {
        capture_.enabled = false;
        capture_.done = true;
    }
}

template <int SSL>
us_socket_t* HftWsClient::on_open(us_socket_t* s, int is_client, char* ip, int ip_length) {
    (void)is_client;
    (void)ip;
    (void)ip_length;

    auto* ctx = us_socket_context(SSL, s);
    auto* holder = static_cast<HftWsClient**>(us_socket_context_ext(SSL, ctx));
    if (!holder || !*holder) return s;
    (*holder)->handle_open(s);
    return s;
}

template <int SSL>
us_socket_t* HftWsClient::on_data(us_socket_t* s, char* data, int length) {
    auto* ctx = us_socket_context(SSL, s);
    auto* holder = static_cast<HftWsClient**>(us_socket_context_ext(SSL, ctx));
    if (!holder || !*holder) return s;
    (*holder)->handle_data(s, std::string_view(data, static_cast<size_t>(length)));
    return s;
}

template <int SSL>
us_socket_t* HftWsClient::on_writable(us_socket_t* s) {
    auto* ctx = us_socket_context(SSL, s);
    auto* holder = static_cast<HftWsClient**>(us_socket_context_ext(SSL, ctx));
    if (!holder || !*holder) return s;
    (*holder)->handle_writable(s);
    return s;
}

template <int SSL>
us_socket_t* HftWsClient::on_close(us_socket_t* s, int code, void* reason) {
    (void)code;
    (void)reason;
    auto* ctx = us_socket_context(SSL, s);
    auto* holder = static_cast<HftWsClient**>(us_socket_context_ext(SSL, ctx));
    if (!holder || !*holder) return s;
    (*holder)->handle_close(s);
    return s;
}

template <int SSL>
us_socket_t* HftWsClient::on_end(us_socket_t* s) {
    auto* ctx = us_socket_context(SSL, s);
    auto* holder = static_cast<HftWsClient**>(us_socket_context_ext(SSL, ctx));
    if (!holder || !*holder) return s;
    (*holder)->handle_end(s);
    return s;
}

template <int SSL>
us_socket_t* HftWsClient::on_connect_error(us_socket_t* s, int code) {
    auto* ctx = us_socket_context(SSL, s);
    auto* holder = static_cast<HftWsClient**>(us_socket_context_ext(SSL, ctx));
    if (!holder || !*holder) return s;
    (*holder)->handle_connect_error(s, code);
    return s;
}

template us_socket_t* HftWsClient::on_open<0>(us_socket_t*, int, char*, int);
template us_socket_t* HftWsClient::on_open<1>(us_socket_t*, int, char*, int);
template us_socket_t* HftWsClient::on_data<0>(us_socket_t*, char*, int);
template us_socket_t* HftWsClient::on_data<1>(us_socket_t*, char*, int);
template us_socket_t* HftWsClient::on_writable<0>(us_socket_t*);
template us_socket_t* HftWsClient::on_writable<1>(us_socket_t*);
template us_socket_t* HftWsClient::on_close<0>(us_socket_t*, int, void*);
template us_socket_t* HftWsClient::on_close<1>(us_socket_t*, int, void*);
template us_socket_t* HftWsClient::on_end<0>(us_socket_t*);
template us_socket_t* HftWsClient::on_end<1>(us_socket_t*);
template us_socket_t* HftWsClient::on_connect_error<0>(us_socket_t*, int);
template us_socket_t* HftWsClient::on_connect_error<1>(us_socket_t*, int);

} // namespace usockets_hft
