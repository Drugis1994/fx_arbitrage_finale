#include "execution/order_executor_usockets_adapter.h"
#include "execution/order_socket_executor.h"
#include "execution/order_executor.h"
#include "core/venue/venue_stream.h"

#include <cassert>
#include <chrono>
#include <condition_variable>
#include <csignal>
#include <cstdio>
#include <cstring>
#include <mutex>
#include <string>
#include <thread>

#include <arpa/inet.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <sys/socket.h>
#include <unistd.h>

namespace {

class TestServer {
public:
    TestServer() {
        listen_fd_ = ::socket(AF_INET, SOCK_STREAM, 0);
        if (listen_fd_ < 0) {
            std::perror("socket");
            std::abort();
        }
        int yes = 1;
        ::setsockopt(listen_fd_, SOL_SOCKET, SO_REUSEADDR, &yes, sizeof(yes));

        sockaddr_in addr{};
        addr.sin_family = AF_INET;
        addr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
        addr.sin_port = 0;
        if (::bind(listen_fd_, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)) != 0) {
            std::perror("bind");
            std::abort();
        }
        if (::listen(listen_fd_, 1) != 0) {
            std::perror("listen");
            std::abort();
        }

        socklen_t len = sizeof(addr);
        if (::getsockname(listen_fd_, reinterpret_cast<sockaddr*>(&addr), &len) != 0) {
            std::perror("getsockname");
            std::abort();
        }
        port_ = ntohs(addr.sin_port);

        accept_thread_ = std::thread([this]() { accept_loop(); });
    }

    ~TestServer() {
        close_client();
        if (listen_fd_ >= 0) {
            ::close(listen_fd_);
            listen_fd_ = -1;
        }
        if (accept_thread_.joinable()) {
            accept_thread_.join();
        }
    }

    int port() const { return port_; }

    bool wait_for_client(int timeout_ms) {
        std::unique_lock<std::mutex> lock(mu_);
        if (!accept_done_) {
            cv_.wait_for(lock, std::chrono::milliseconds(timeout_ms),
                         [this]() { return accept_done_; });
        }
        return client_fd_ >= 0;
    }

    bool send_line(const char* line) {
        if (!line) return false;
        int fd = -1;
        {
            std::lock_guard<std::mutex> lock(mu_);
            fd = client_fd_;
        }
        if (fd < 0) return false;
        const size_t len = std::strlen(line);
        const ssize_t sent = ::send(fd, line, len, 0);
        return sent == static_cast<ssize_t>(len);
    }

    void close_client() {
        int fd = -1;
        {
            std::lock_guard<std::mutex> lock(mu_);
            fd = client_fd_;
            client_fd_ = -1;
        }
        if (fd >= 0) {
            ::close(fd);
        }
    }

private:
    void accept_loop() {
        sockaddr_in addr{};
        socklen_t len = sizeof(addr);
        int fd = ::accept(listen_fd_, reinterpret_cast<sockaddr*>(&addr), &len);
        if (fd >= 0) {
            int yes = 1;
            ::setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &yes, sizeof(yes));
#ifdef SO_NOSIGPIPE
            ::setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &yes, sizeof(yes));
#endif
        }
        {
            std::lock_guard<std::mutex> lock(mu_);
            client_fd_ = fd;
            accept_done_ = true;
        }
        cv_.notify_all();
    }

    int listen_fd_{-1};
    int client_fd_{-1};
    int port_{0};
    std::thread accept_thread_;
    std::mutex mu_;
    std::condition_variable cv_;
    bool accept_done_{false};
};

std::string build_order(const execution::OrderRequest&, execution::OrderID,
                        execution::OrderKind, void*) {
    return {};
}

std::string build_cancel(const execution::OrderRequest&, execution::OrderID, void*) {
    return {};
}

bool parse_event(std::string_view msg, execution::ExecEvent* out, void*) {
    if (!out) return false;
    size_t end = msg.find('\n');
    if (end == std::string_view::npos) end = msg.size();
    char buf[128];
    size_t len = end < sizeof(buf) - 1 ? end : sizeof(buf) - 1;
    if (len == 0) return false;
    std::memcpy(buf, msg.data(), len);
    buf[len] = '\0';

    if (std::strncmp(buf, "ACK", 3) == 0) {
        out->type = execution::InternalEvent::Ack;
        return true;
    }
    if (std::strncmp(buf, "CANCEL_ACK", 10) == 0) {
        out->type = execution::InternalEvent::CancelAck;
        return true;
    }
    if (std::strncmp(buf, "REJECT", 6) == 0) {
        out->type = execution::InternalEvent::Reject;
        return true;
    }
    if (std::strncmp(buf, "TIMEOUT", 7) == 0) {
        out->type = execution::InternalEvent::Timeout;
        return true;
    }

    double qty = 0.0;
    double price = 0.0;
    if (std::sscanf(buf, "PARTIAL %lf %lf", &qty, &price) >= 1) {
        out->type = execution::InternalEvent::PartialFill;
        out->filled_qty = qty;
        out->last_fill_qty = qty;
        out->fill_price = price;
        return true;
    }
    if (std::sscanf(buf, "FULL %lf %lf", &qty, &price) >= 1) {
        out->type = execution::InternalEvent::FullFill;
        out->filled_qty = qty;
        out->last_fill_qty = qty;
        out->fill_price = price;
        return true;
    }
    return false;
}

order_request_t make_request(venue_stream_t* venue, order_type_t type) {
    order_request_t req{};
    req.venue = venue;
    req.symbol = "BTCUSDT";
    req.side = "buy";
    req.qty = 1.0;
    req.price = 100.0;
    req.type = type;
    req.step_size = 0.0;
    req.min_notional = 0.0;
    req.max_slip_bps = 0.0;
    req.plan_price = 100.0;
    return req;
}

void sleep_brief() {
    std::this_thread::sleep_for(std::chrono::milliseconds(5));
}

bool wait_for_terminal(order_handle_t* handle, int expected, int timeout_ms) {
    auto deadline = std::chrono::steady_clock::now() + std::chrono::milliseconds(timeout_ms);
    while (std::chrono::steady_clock::now() < deadline) {
        order_socket_executor_adapter_poll();
        if (handle->fill_ready.load(std::memory_order_acquire)) {
            int status = handle->fill_status.load(std::memory_order_acquire);
            return status == expected;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(1));
    }
    return false;
}

void expect_status_stable(order_handle_t* handle, int expected) {
    int status = handle->fill_status.load(std::memory_order_acquire);
    assert(status == expected);
    order_socket_executor_adapter_poll();
    int status_after = handle->fill_status.load(std::memory_order_acquire);
    assert(status_after == expected);
}

}  // namespace

int main() {
    std::signal(SIGPIPE, SIG_IGN);

    TestServer server;

    execution::OrderSocketExecutorConfig cfg{};
    for (auto& v : cfg.venues) {
        v.venue = -1;
    }
    const int venue_id = 42;
    cfg.venues[0].venue = venue_id;
    cfg.venues[0].host = "127.0.0.1";
    cfg.venues[0].port = server.port();
    cfg.venues[0].use_ssl = false;
    cfg.venues[0].ack_timeout_ms = 1000;
    cfg.venues[0].fill_timeout_ms = 1000;
    cfg.venues[0].cancel_timeout_ms = 1000;

    cfg.ops[0].build_order = &build_order;
    cfg.ops[0].build_cancel = &build_cancel;
    cfg.ops[0].parse_event = &parse_event;

    if (!order_socket_executor_adapter_init(cfg)) {
        std::fprintf(stderr, "adapter init failed\n");
        return 1;
    }
    if (!order_socket_executor_adapter_start()) {
        std::fprintf(stderr, "adapter start failed\n");
        return 1;
    }
    if (!server.wait_for_client(1000)) {
        std::fprintf(stderr, "server accept failed\n");
        order_socket_executor_adapter_stop();
        return 1;
    }
    sleep_brief();

    venue_stream_t venue{};
    venue.venue_id = venue_id;
    venue.name = "test";

    // IOC: ACK -> PARTIAL (terminal, no cancel wait)
    {
        order_request_t req = make_request(&venue, ORDER_TYPE_IOC);
        order_handle_t* handle = order_execute_async_usockets(&req);
        assert(handle);
        sleep_brief();
        server.send_line("ACK\n");
        server.send_line("PARTIAL 0.5 100.0\n");
        assert(wait_for_terminal(handle, ASYNC_ORDER_PARTIAL, 1000));
        server.send_line("CANCEL_ACK\n");
        sleep_brief();
        order_socket_executor_adapter_poll();
        expect_status_stable(handle, ASYNC_ORDER_PARTIAL);
        order_free_handle(handle);
    }

    // LIMIT: ACK -> PARTIAL -> CancelAck (terminal after CancelAck)
    {
        order_request_t req = make_request(&venue, ORDER_TYPE_LIMIT);
        order_handle_t* handle = order_execute_async_usockets(&req);
        assert(handle);
        sleep_brief();
        server.send_line("ACK\n");
        server.send_line("PARTIAL 0.25 99.5\n");
        sleep_brief();
        order_socket_executor_adapter_poll();
        assert(!handle->fill_ready.load(std::memory_order_acquire));
        server.send_line("CANCEL_ACK\n");
        assert(wait_for_terminal(handle, ASYNC_ORDER_PARTIAL, 1000));
        server.send_line("FULL 1.0 99.0\n");
        sleep_brief();
        order_socket_executor_adapter_poll();
        expect_status_stable(handle, ASYNC_ORDER_PARTIAL);
        order_free_handle(handle);
    }

    // DISCONNECT mid-flight (fail-closed, no resend)
    {
        order_request_t req = make_request(&venue, ORDER_TYPE_LIMIT);
        order_handle_t* handle = order_execute_async_usockets(&req);
        assert(handle);
        sleep_brief();
        server.close_client();
        assert(wait_for_terminal(handle, ASYNC_ORDER_ERROR, 1000));
        expect_status_stable(handle, ASYNC_ORDER_ERROR);
        order_free_handle(handle);
    }

    order_socket_executor_adapter_stop();
    return 0;
}
