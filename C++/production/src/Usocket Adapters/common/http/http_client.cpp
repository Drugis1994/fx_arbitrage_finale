#include "http/us_http_client.h"

#include "libusockets.h"
#include "core/config/params.h"
#include "core/utils/logger.h"

#include <openssl/ssl.h>
#include <openssl/x509_vfy.h>

#include <algorithm>
#include <cerrno>
#include <charconv>
#include <cctype>
#include <atomic>
#include <condition_variable>
#include <cstring>
#include <mutex>
#include <string_view>
#include <thread>

namespace {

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

    out.use_ssl = (scheme == "https");
    if (!(scheme == "https" || scheme == "http")) return false;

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

inline bool iequals(std::string_view a, std::string_view b) {
    if (a.size() != b.size()) return false;
    for (size_t i = 0; i < a.size(); ++i) {
        if (std::tolower(static_cast<unsigned char>(a[i])) !=
            std::tolower(static_cast<unsigned char>(b[i]))) {
            return false;
        }
    }
    return true;
}

inline std::string_view trim(std::string_view sv) {
    size_t start = 0;
    while (start < sv.size() && (sv[start] == ' ' || sv[start] == '\t')) start++;
    size_t end = sv.size();
    while (end > start && (sv[end - 1] == ' ' || sv[end - 1] == '\t' || sv[end - 1] == '\r')) end--;
    return sv.substr(start, end - start);
}

inline bool parse_uint(std::string_view sv, size_t& out, int base = 10) {
    const char* first = sv.data();
    const char* last = sv.data() + sv.size();
    unsigned long long val = 0;
    auto res = std::from_chars(first, last, val, base);
    if (res.ec != std::errc{}) return false;
    out = static_cast<size_t>(val);
    return true;
}

void keepalive_timer_cb(us_timer_t*) {}

struct HttpRequest {
    std::string method;
    std::string url;
    std::vector<std::string> headers;
    std::string payload;
    HttpResponse* resp{nullptr};
    HttpOptions opt{};
};

class UsocketHttpClient {
public:
    int request(const char* method,
                const std::string& url,
                const std::vector<std::string>& headers,
                const std::string* payload,
                HttpResponse& resp,
                const HttpOptions& opt);

private:
    enum class ParseState { Header, Body, ChunkSize, ChunkData, Done };

    void ensure_loop();
    void on_wakeup();
    void connect_now();
    void send_request();
    void write_pending();
    void reset_parser();
    void parse_data(const char* data, size_t len);
    bool parse_headers();
    bool parse_chunked();
    void finish_request(int result);

    void handle_close();

    static us_socket_t* on_open_plain(us_socket_t* s, int is_client, char* ip, int ip_length);
    static us_socket_t* on_open_ssl(us_socket_t* s, int is_client, char* ip, int ip_length);
    static us_socket_t* on_data_plain(us_socket_t* s, char* data, int length);
    static us_socket_t* on_data_ssl(us_socket_t* s, char* data, int length);
    static us_socket_t* on_writable_plain(us_socket_t* s);
    static us_socket_t* on_writable_ssl(us_socket_t* s);
    static us_socket_t* on_close_plain(us_socket_t* s, int code, void* reason);
    static us_socket_t* on_close_ssl(us_socket_t* s, int code, void* reason);
    static us_socket_t* on_connect_error_plain(us_socket_t* s, int code);
    static us_socket_t* on_connect_error_ssl(us_socket_t* s, int code);

    std::mutex mtx_;
    std::condition_variable cv_;
    bool has_request_{false};
    bool done_{false};
    bool cancel_{false};
    int result_{0};

    HttpRequest current_;

    us_loop_t* loop_{nullptr};
    us_socket_context_t* ctx_ssl_{nullptr};
    us_socket_context_t* ctx_plain_{nullptr};
    us_socket_t* socket_{nullptr};
    us_timer_t* keepalive_timer_{nullptr};
    bool connected_{false};
    bool use_ssl_{false};
    std::string host_;
    int port_{0};
    std::string target_;

    std::string tx_buf_;
    size_t tx_offset_{0};
    bool write_in_flight_{false};

    std::string rx_buf_;
    size_t parse_pos_{0};
    ParseState state_{ParseState::Header};
    size_t content_length_{0};
    bool chunked_{false};
    bool connection_close_{false};
    size_t chunk_remaining_{0};
    bool reset_connection_{false};
};

inline UsocketHttpClient* self_from_socket(us_socket_t* s, int ssl) {
    auto* ctx = us_socket_context(ssl, s);
    if (!ctx) return nullptr;
    return *reinterpret_cast<UsocketHttpClient**>(us_socket_context_ext(ssl, ctx));
}

us_socket_t* UsocketHttpClient::on_open_plain(us_socket_t* s, int /*is_client*/, char* /*ip*/, int /*ip_length*/) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->connected_ = true;
    self->socket_ = s;
    self->send_request();
    return s;
}

us_socket_t* UsocketHttpClient::on_open_ssl(us_socket_t* s, int /*is_client*/, char* /*ip*/, int /*ip_length*/) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->connected_ = true;
    self->socket_ = s;
    SSL* ssl_handle = reinterpret_cast<SSL*>(us_socket_get_native_handle(1, s));
    if (ssl_handle) {
        SSL_set_tlsext_host_name(ssl_handle, self->host_.c_str());
        SSL_set_verify(ssl_handle,
                       self->current_.opt.verify_tls ? SSL_VERIFY_PEER : SSL_VERIFY_NONE,
                       nullptr);
        if (self->current_.opt.verify_tls) {
            SSL_set1_host(ssl_handle, self->host_.c_str());
            long verify_res = SSL_get_verify_result(ssl_handle);
            if (verify_res != X509_V_OK) {
                log_warn("http", "tls_verify_fail", "host=%s err=%ld msg=%s",
                         self->host_.c_str(), verify_res,
                         X509_verify_cert_error_string(verify_res));
                self->connected_ = false;
                self->socket_ = nullptr;
                us_socket_shutdown(1, s);
                self->finish_request(-1);
                return s;
            }
        }
    }
    self->send_request();
    return s;
}

us_socket_t* UsocketHttpClient::on_data_plain(us_socket_t* s, char* data, int length) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    if (self->write_in_flight_) {
        self->write_pending();
    }
    self->parse_data(data, static_cast<size_t>(length));
    return s;
}

us_socket_t* UsocketHttpClient::on_data_ssl(us_socket_t* s, char* data, int length) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    if (self->write_in_flight_) {
        self->write_pending();
    }
    self->parse_data(data, static_cast<size_t>(length));
    return s;
}

us_socket_t* UsocketHttpClient::on_writable_plain(us_socket_t* s) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->write_pending();
    return s;
}

us_socket_t* UsocketHttpClient::on_writable_ssl(us_socket_t* s) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->write_pending();
    return s;
}

us_socket_t* UsocketHttpClient::on_close_plain(us_socket_t* s, int /*code*/, void* /*reason*/) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    self->handle_close();
    return s;
}

us_socket_t* UsocketHttpClient::on_close_ssl(us_socket_t* s, int /*code*/, void* /*reason*/) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    self->handle_close();
    return s;
}

us_socket_t* UsocketHttpClient::on_connect_error_plain(us_socket_t* s, int code) {
    auto* self = self_from_socket(s, 0);
    if (!self) return s;
    log_warn("http", "connect_error", "ssl=0 code=%d err=%s host=%s",
             code, std::strerror(code), self->host_.c_str());
    self->finish_request(-1);
    return s;
}

us_socket_t* UsocketHttpClient::on_connect_error_ssl(us_socket_t* s, int code) {
    auto* self = self_from_socket(s, 1);
    if (!self) return s;
    log_warn("http", "connect_error", "ssl=1 code=%d err=%s host=%s",
             code, std::strerror(code), self->host_.c_str());
    self->finish_request(-1);
    return s;
}

void UsocketHttpClient::ensure_loop() {
    if (loop_) return;

    log_event("us_http", "ensure_loop", "creating event loop");

    auto noop = [](us_loop_t*) {};
    loop_ = us_create_loop(nullptr, [](us_loop_t* loop) {
        auto* self = *reinterpret_cast<UsocketHttpClient**>(us_loop_ext(loop));
        if (self) self->on_wakeup();
    }, noop, noop, sizeof(UsocketHttpClient*));

    if (!loop_) {
        log_warn("us_http", "loop_create_fail", "us_create_loop returned null");
        return;
    }

    // Store self pointer in loop's extension data
    *reinterpret_cast<UsocketHttpClient**>(us_loop_ext(loop_)) = this;

    // Note: us_loop_run() calls us_loop_integrate() internally, so don't call it here

    // Keep the loop alive even when idle so wakeups can be serviced.
    keepalive_timer_ = us_create_timer(loop_, 0, 0);
    if (keepalive_timer_) {
        us_timer_set(keepalive_timer_, keepalive_timer_cb, 1000, 1000);
    } else {
        log_warn("http", "loop_timer_fail", "failed to create keepalive timer");
    }

    ctx_plain_ = us_create_socket_context(0, loop_, sizeof(UsocketHttpClient*), {});
    if (!ctx_plain_) {
        log_warn("us_http", "ctx_plain_fail", "failed to create plain socket context");
    }
    *reinterpret_cast<UsocketHttpClient**>(us_socket_context_ext(0, ctx_plain_)) = this;
    us_socket_context_on_open(0, ctx_plain_, UsocketHttpClient::on_open_plain);
    us_socket_context_on_data(0, ctx_plain_, UsocketHttpClient::on_data_plain);
    us_socket_context_on_writable(0, ctx_plain_, UsocketHttpClient::on_writable_plain);
    us_socket_context_on_close(0, ctx_plain_, UsocketHttpClient::on_close_plain);
    us_socket_context_on_connect_error(0, ctx_plain_, UsocketHttpClient::on_connect_error_plain);

    ctx_ssl_ = us_create_socket_context(1, loop_, sizeof(UsocketHttpClient*), {});
    if (!ctx_ssl_) {
        log_warn("us_http", "ctx_ssl_fail", "failed to create SSL socket context");
    }
    *reinterpret_cast<UsocketHttpClient**>(us_socket_context_ext(1, ctx_ssl_)) = this;
    us_socket_context_on_open(1, ctx_ssl_, UsocketHttpClient::on_open_ssl);
    us_socket_context_on_data(1, ctx_ssl_, UsocketHttpClient::on_data_ssl);
    us_socket_context_on_writable(1, ctx_ssl_, UsocketHttpClient::on_writable_ssl);
    us_socket_context_on_close(1, ctx_ssl_, UsocketHttpClient::on_close_ssl);
    us_socket_context_on_connect_error(1, ctx_ssl_, UsocketHttpClient::on_connect_error_ssl);

    auto* ssl_ctx = reinterpret_cast<SSL_CTX*>(us_socket_context_get_native_handle(1, ctx_ssl_));
    if (ssl_ctx) {
        static const unsigned char kAlpnHttp11[] = {8, 'h', 't', 't', 'p', '/', '1', '.', '1'};
        SSL_CTX_set_alpn_protos(ssl_ctx, kAlpnHttp11, sizeof(kAlpnHttp11));
        SSL_CTX_set_default_verify_paths(ssl_ctx);
        log_event("us_http", "ssl_ctx_ok", "SSL context configured");
    } else {
        log_warn("us_http", "ssl_ctx_fail", "us_socket_context_get_native_handle returned null");
    }

    log_event("us_http", "loop_starting", "starting event loop thread");
    std::thread([this]() {
        log_event("us_http", "loop_thread_started", "event loop thread running");
        us_loop_run(loop_);
        log_warn("us_http", "loop_thread_exit", "event loop thread exited unexpectedly");
    }).detach();

    // Give the loop thread time to start
    std::this_thread::sleep_for(std::chrono::milliseconds(10));
}

int UsocketHttpClient::request(const char* method,
                               const std::string& url,
                               const std::vector<std::string>& headers,
                               const std::string* payload,
                               HttpResponse& resp,
                               const HttpOptions& opt) {
    ParsedUrl parsed;
    if (!parse_url(url, parsed)) return -1;

    std::unique_lock<std::mutex> lock(mtx_);
    ensure_loop();

    while (has_request_) {
        cv_.wait(lock);
    }
    current_.method = method;
    current_.url = url;
    current_.headers = headers;
    current_.payload = payload ? *payload : std::string();
    current_.resp = &resp;
    current_.opt = opt;
    has_request_ = true;
    done_ = false;
    cancel_ = false;

    const int new_port = std::atoi(parsed.port.c_str());
    reset_connection_ = reset_connection_ ||
        (!host_.empty() && (host_ != parsed.host || port_ != new_port || use_ssl_ != parsed.use_ssl));
    use_ssl_ = parsed.use_ssl;
    host_ = std::move(parsed.host);
    port_ = new_port;
    target_ = std::move(parsed.target);

    us_wakeup_loop(loop_);

    if (!cv_.wait_for(lock, std::chrono::milliseconds(opt.request_timeout_ms), [this]() { return done_; })) {
        cancel_ = true;
        log_warn("http", "timeout", "method=%s url=%s timeout_ms=%ld",
                 method, url.c_str(), opt.request_timeout_ms);
        result_ = -1;
        done_ = true;
        has_request_ = false;
        reset_connection_ = true;
        cv_.notify_all();
        us_wakeup_loop(loop_);
        return -1;
    }
    return result_;
}

void UsocketHttpClient::on_wakeup() {
    bool cancel = false;
    bool has_req = false;
    bool reset_conn = false;
    {
        std::lock_guard<std::mutex> lock(mtx_);
        cancel = cancel_;
        has_req = has_request_;
        reset_conn = reset_connection_;
        reset_connection_ = false;
    }

    static std::atomic<int> wakeup_count{0};
    if (wakeup_count.fetch_add(1) < 5) {
        log_event("us_http", "on_wakeup", "cancel=%d has_req=%d reset_conn=%d connected=%d socket=%p",
                  cancel, has_req, reset_conn, connected_, (void*)socket_);
    }

    if (cancel) {
        if (socket_) {
            us_socket_shutdown(use_ssl_ ? 1 : 0, socket_);
            socket_ = nullptr;
        }
        finish_request(-1);
        return;
    }
    if (!has_req) return;

    if (reset_conn && socket_) {
        us_socket_shutdown(use_ssl_ ? 1 : 0, socket_);
        socket_ = nullptr;
        connected_ = false;
    }

    if (!socket_ || !connected_) {
        connect_now();
        return;
    }
    send_request();
}

void UsocketHttpClient::connect_now() {
    connected_ = false;
    const int ssl = use_ssl_ ? 1 : 0;
    us_socket_context_t* ctx = use_ssl_ ? ctx_ssl_ : ctx_plain_;

    static std::atomic<int> connect_count{0};
    if (connect_count.fetch_add(1) < 5) {
        log_event("us_http", "connect_now", "host=%s port=%d ssl=%d ctx=%p",
                  host_.c_str(), port_, ssl, (void*)ctx);
    }

    socket_ = us_socket_context_connect(ssl, ctx, host_.c_str(), port_, nullptr, 0, sizeof(UsocketHttpClient*));
    if (!socket_) {
        const int err = errno;
        log_warn("http", "connect_fail", "host=%s port=%d ssl=%d errno=%d err=%s",
                 host_.c_str(), port_, ssl, err, std::strerror(err));
        finish_request(-1);
    } else {
        static std::atomic<int> socket_count{0};
        if (socket_count.fetch_add(1) < 5) {
            log_event("us_http", "socket_created", "host=%s port=%d ssl=%d socket=%p",
                      host_.c_str(), port_, ssl, (void*)socket_);
        }
    }
}

void UsocketHttpClient::send_request() {
    if (!socket_ || !has_request_) return;
    reset_parser();

    tx_buf_.clear();
    tx_buf_.reserve(256 + current_.payload.size());
    tx_buf_.append(current_.method).append(" ").append(target_).append(" HTTP/1.1\r\n");
    tx_buf_.append("Host: ").append(host_).append("\r\n");
    tx_buf_.append("Connection: keep-alive\r\n");
    tx_buf_.append("User-Agent: arb-bot/1.0\r\n");
    tx_buf_.append("Accept: */*\r\n");
    for (const auto& h : current_.headers) {
        tx_buf_.append(h).append("\r\n");
    }
    if (!current_.payload.empty()) {
        tx_buf_.append("Content-Length: ").append(std::to_string(current_.payload.size())).append("\r\n");
    }
    tx_buf_.append("\r\n");
    if (!current_.payload.empty()) {
        tx_buf_.append(current_.payload);
    }

    tx_offset_ = 0;
    write_in_flight_ = true;
    write_pending();
}

void UsocketHttpClient::write_pending() {
    if (!socket_ || !write_in_flight_) return;
    const int ssl = use_ssl_ ? 1 : 0;
    const char* data = tx_buf_.data() + tx_offset_;
    const size_t remaining = tx_buf_.size() - tx_offset_;
    if (remaining == 0) {
        write_in_flight_ = false;
        tx_offset_ = 0;
        return;
    }
    int wrote = us_socket_write(ssl, socket_, data, static_cast<int>(remaining), 0);
    if (wrote < 0) {
        int err = errno;
        log_warn("http", "write_error", "host=%s port=%d ssl=%d errno=%d err=%s",
                 host_.c_str(), port_, ssl, err, std::strerror(err));
        return;
    }
    if (wrote == 0) return;
    tx_offset_ += static_cast<size_t>(wrote);
    if (tx_offset_ >= tx_buf_.size()) {
        write_in_flight_ = false;
        tx_offset_ = 0;
    }
}

void UsocketHttpClient::reset_parser() {
    rx_buf_.clear();
    parse_pos_ = 0;
    state_ = ParseState::Header;
    content_length_ = 0;
    chunked_ = false;
    connection_close_ = false;
    chunk_remaining_ = 0;
    tx_buf_.clear();
    tx_offset_ = 0;
    write_in_flight_ = false;
    if (current_.resp) {
        current_.resp->status = 0;
        current_.resp->body.clear();
    }
}

void UsocketHttpClient::parse_data(const char* data, size_t len) {
    rx_buf_.append(data, len);
    while (true) {
        if (state_ == ParseState::Header) {
            if (!parse_headers()) break;
            if (chunked_) {
                state_ = ParseState::ChunkSize;
            } else {
                state_ = ParseState::Body;
            }
        }
        if (state_ == ParseState::Body) {
            if (rx_buf_.size() - parse_pos_ < content_length_) break;
            if (current_.resp) {
                current_.resp->body.append(rx_buf_.data() + parse_pos_, content_length_);
            }
            parse_pos_ += content_length_;
            state_ = ParseState::Done;
        }
        if (state_ == ParseState::ChunkSize || state_ == ParseState::ChunkData) {
            if (!parse_chunked()) break;
        }
        if (state_ == ParseState::Done) {
            finish_request(0);
            break;
        }
    }
}

bool UsocketHttpClient::parse_headers() {
    size_t end_pos = std::string::npos;
    for (size_t i = parse_pos_; i + 3 < rx_buf_.size(); ++i) {
        if (rx_buf_[i] == '\r' && rx_buf_[i + 1] == '\n' &&
            rx_buf_[i + 2] == '\r' && rx_buf_[i + 3] == '\n') {
            end_pos = i;
            break;
        }
    }
    if (end_pos == std::string::npos) return false;
    std::string_view header(rx_buf_.data() + parse_pos_, end_pos - parse_pos_);
    size_t line_end = header.find("\r\n");
    if (line_end == std::string_view::npos) return false;
    std::string_view status_line = header.substr(0, line_end);
    size_t code_pos = status_line.find(' ');
    if (code_pos != std::string_view::npos && current_.resp) {
        std::string_view code_sv = trim(status_line.substr(code_pos + 1));
        size_t code = 0;
        if (parse_uint(code_sv, code, 10)) {
            current_.resp->status = static_cast<long>(code);
        }
    }

    size_t pos = line_end + 2;
    while (pos < header.size()) {
        size_t next = header.find("\r\n", pos);
        if (next == std::string_view::npos) break;
        std::string_view line = header.substr(pos, next - pos);
        const size_t colon = line.find(':');
        if (colon != std::string_view::npos) {
            std::string_view key = trim(line.substr(0, colon));
            std::string_view value = trim(line.substr(colon + 1));
            if (iequals(key, "content-length")) {
                parse_uint(value, content_length_, 10);
            } else if (iequals(key, "transfer-encoding")) {
                if (value.find("chunked") != std::string_view::npos) {
                    chunked_ = true;
                }
            } else if (iequals(key, "connection")) {
                if (value.find("close") != std::string_view::npos) {
                    connection_close_ = true;
                }
            }
        }
        pos = next + 2;
    }
    parse_pos_ = end_pos + 4;
    return true;
}

bool UsocketHttpClient::parse_chunked() {
    while (true) {
        if (state_ == ParseState::ChunkSize) {
            size_t line_end = rx_buf_.find("\r\n", parse_pos_);
            if (line_end == std::string::npos) return false;
            std::string_view line(rx_buf_.data() + parse_pos_, line_end - parse_pos_);
            parse_uint(line, chunk_remaining_, 16);
            parse_pos_ = line_end + 2;
            if (chunk_remaining_ == 0) {
                state_ = ParseState::Done;
                return true;
            }
            state_ = ParseState::ChunkData;
        }
        if (state_ == ParseState::ChunkData) {
            if (rx_buf_.size() - parse_pos_ < chunk_remaining_ + 2) return false;
            if (current_.resp) {
                current_.resp->body.append(rx_buf_.data() + parse_pos_, chunk_remaining_);
            }
            parse_pos_ += chunk_remaining_ + 2;
            state_ = ParseState::ChunkSize;
        }
    }
}

void UsocketHttpClient::finish_request(int result) {
    std::lock_guard<std::mutex> lock(mtx_);
    if (!has_request_) return;
    result_ = result;
    done_ = true;
    has_request_ = false;
    cv_.notify_all();

    if (connection_close_ && socket_) {
        us_socket_shutdown(use_ssl_ ? 1 : 0, socket_);
        socket_ = nullptr;
        connected_ = false;
    }
}

void UsocketHttpClient::handle_close() {
    connected_ = false;
    socket_ = nullptr;
    write_in_flight_ = false;
    tx_offset_ = 0;
    if (has_request_ && !done_) {
        log_warn("http", "close_before_response", "host=%s port=%d ssl=%d method=%s url=%s",
                 host_.c_str(), port_, use_ssl_ ? 1 : 0,
                 current_.method.c_str(), current_.url.c_str());
        finish_request(-1);
    }
}

// Global singleton HTTP client - uSockets uses a global 'polls' counter so we can only have one loop
UsocketHttpClient& get_global_http_client() {
    static UsocketHttpClient client;
    return client;
}

} // namespace

int us_http_get(const std::string &url, const std::vector<std::string> &headers, HttpResponse &resp, const HttpOptions &opt) {
    return get_global_http_client().request("GET", url, headers, nullptr, resp, opt);
}

int us_http_post(const std::string &url, const std::vector<std::string> &headers, const std::string &payload, HttpResponse &resp, const HttpOptions &opt) {
    return get_global_http_client().request("POST", url, headers, &payload, resp, opt);
}

int us_http_put(const std::string &url, const std::vector<std::string> &headers, const std::string &payload, HttpResponse &resp, const HttpOptions &opt) {
    return get_global_http_client().request("PUT", url, headers, &payload, resp, opt);
}

int us_http_delete(const std::string &url, const std::vector<std::string> &headers, HttpResponse &resp, const HttpOptions &opt) {
    return get_global_http_client().request("DELETE", url, headers, nullptr, resp, opt);
}

int http_get(const std::string &url, const std::vector<std::string> &headers, HttpResponse &resp, const HttpOptions &opt) {
    return us_http_get(url, headers, resp, opt);
}

int http_post(const std::string &url, const std::vector<std::string> &headers, const std::string &payload, HttpResponse &resp, const HttpOptions &opt) {
    return us_http_post(url, headers, payload, resp, opt);
}

int http_put(const std::string &url, const std::vector<std::string> &headers, const std::string &payload, HttpResponse &resp, const HttpOptions &opt) {
    return us_http_put(url, headers, payload, resp, opt);
}

int http_delete(const std::string &url, const std::vector<std::string> &headers, HttpResponse &resp, const HttpOptions &opt) {
    return us_http_delete(url, headers, resp, opt);
}
