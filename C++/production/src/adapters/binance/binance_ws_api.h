#pragma once
/**
 * Binance WebSocket API for Low-Latency Order Entry
 *
 * Uses Binance's WebSocket API (wss://ws-api.binance.com) instead of REST
 * for faster order execution (~10-20ms vs ~50-100ms REST).
 *
 * Features:
 * - Persistent WebSocket connection (no TCP handshake per order)
 * - Async send with completion callback
 * - Request/response matching via request ID
 * - HMAC-SHA256 signing
 *
 * Usage:
 *   BinanceWsApi api(ioc, "api_key", "api_secret");
 *   api.connect();
 *   api.place_market_order("BTCUSDT", "BUY", 0.001, [](bool ok, const std::string& resp) {
 *       if (ok) printf("Order placed: %s\n", resp.c_str());
 *   });
 */

#include <array>
#include <atomic>
#include <functional>
#include <limits>
#include <memory>
#include <mutex>
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>
#include <boost/asio/io_context.hpp>
#include "../adapters/common/auth/ed25519_sign.h"
#include "core/config/params.h"
#include "../adapters/common/auth/hmac_ultra.h"

class WsClientAsync;

class BinanceWsApi {
public:
    using OrderCallback = std::function<void(bool success, const std::string& response)>;

    BinanceWsApi(boost::asio::io_context& ioc,
                 const std::string& api_key,
                 const std::string& api_secret,
                 const std::string& ed25519_private_key = "");
    ~BinanceWsApi();

    // Ed25519 key management (can be called after construction)
    void set_ed25519_key(const std::string& pem_private_key);
    bool has_ed25519() const { return ed25519_signer_ && ed25519_signer_->is_valid(); }
    void set_venue_id(int id) { venue_id_ = id; }

    // Connection management
    void connect();
    void disconnect();
    bool is_connected() const;

    // Order methods (all async with callback)
    void place_market_order(const std::string& symbol,
                           const std::string& side,  // "BUY" or "SELL"
                           double quantity,
                           OrderCallback cb);

    // Symbol metadata (LOT_SIZE, MARKET_LOT_SIZE, MIN_NOTIONAL, etc.)
    struct SymbolMeta {
        double min_qty{0.0};       // LOT_SIZE minQty
        double max_qty{0.0};       // LOT_SIZE maxQty
        double step_size{0.0};     // LOT_SIZE stepSize
        double market_min_qty{0.0}; // MARKET_LOT_SIZE minQty
        double market_max_qty{0.0}; // MARKET_LOT_SIZE maxQty
        double market_step_size{0.0}; // MARKET_LOT_SIZE stepSize
        double min_notional{0.0};
        double price_tick{0.0};
        int qty_precision{params::buffers::DEFAULT_QTY_PRECISION};
        int price_precision{params::buffers::DEFAULT_PRICE_PRECISION};
    };

    // Load exchange info for symbols (call before placing orders)
    bool load_exchange_info(const std::vector<std::string>& symbols = {});

    // Get metadata for symbol (empty if not loaded)
    const SymbolMeta* get_symbol_meta(const std::string& symbol) const;

    // Format quantity to comply with LOT_SIZE filter
    double format_quantity(const std::string& symbol, double qty) const;

    // Format price to comply with PRICE_FILTER
    double format_price(const std::string& symbol, double price) const;

    // Statistics
    uint64_t orders_sent() const { return orders_sent_.load(std::memory_order_relaxed); }
    uint64_t orders_acked() const { return orders_acked_.load(std::memory_order_relaxed); }
    uint64_t orders_failed() const { return orders_failed_.load(std::memory_order_relaxed); }
    double avg_latency_us() const;

private:
    void on_message(std::string_view msg);
    void on_error(std::string_view err);
    std::string sign_request(const std::string& params, uint64_t timestamp);

    // Request tracking for response matching
    struct PendingRequest {
        OrderCallback callback;
        uint64_t send_time_us{0};
    };

    struct RequestId {
        uint64_t seq{0};
        char buf[params::buffers::WS_CLIENT_ORDER_ID_SIZE]{};
        size_t len{0};
        const char* c_str() const { return buf; }
        std::string_view view() const { return std::string_view(buf, len); }
    };

    RequestId next_request_id();
    bool add_pending(uint64_t seq, PendingRequest&& req);
    bool take_pending(uint64_t seq, PendingRequest& out);
    void drop_pending(uint64_t seq);
    void send_request(const std::string& method,
                     const std::string& params_json,
                     bool needs_signature,
                     OrderCallback cb);

    boost::asio::io_context& ioc_;
    std::string api_key_;
    std::string api_secret_;
    std::string ws_url_;
    std::unique_ptr<auth::Ed25519Signer> ed25519_signer_;  // For Ed25519 signing (faster)
    auth::TrueIpadOpadHmac hmac_signer_;  // True IPAD/OPAD pre-computation (~95ns)

    std::shared_ptr<WsClientAsync> ws_client_;
    std::atomic<bool> connected_{false};
    int venue_id_{-1};

    static constexpr size_t kPendingRingSize = 4096;
    static constexpr uint64_t kPendingRingMask = kPendingRingSize - 1;
    static constexpr uint64_t kPendingSlotBusy = std::numeric_limits<uint64_t>::max();
    static_assert((kPendingRingSize & (kPendingRingSize - 1)) == 0, "Pending ring must be pow2");

    struct PendingSlot {
        std::atomic<uint64_t> seq{0};
        PendingRequest req{};
    };

    std::array<PendingSlot, kPendingRingSize> pending_ring_{};

    // Request ID counter
    std::atomic<uint64_t> request_id_{1};

    // Statistics
    std::atomic<uint64_t> orders_sent_{0};
    std::atomic<uint64_t> orders_acked_{0};
    std::atomic<uint64_t> orders_failed_{0};
    std::atomic<uint64_t> total_latency_us_{0};

    // Symbol metadata (LOT_SIZE, etc.)
    std::unordered_map<std::string, SymbolMeta> symbol_meta_;
    mutable std::mutex meta_mtx_;
    std::string rest_url_;
};
