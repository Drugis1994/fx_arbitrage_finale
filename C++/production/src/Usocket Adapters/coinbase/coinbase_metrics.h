#pragma once

#include <atomic>
#include <string_view>

namespace adapter {
namespace coinbase_metrics {

enum SubChannel : uint8_t {
    kSubTicker = 0,
    kSubTrades = 1,
    kSubL2 = 2,
    kSubOrders = 3,
    kSubCount = 4
};

inline int sub_channel_index(std::string_view name) noexcept {
    if (name == "ticker") return kSubTicker;
    if (name == "market_trades") return kSubTrades;
    if (name == "level2" || name == "l2_data") return kSubL2;
    if (name == "orders" || name == "user") return kSubOrders;
    return -1;
}

inline const char* sub_channel_name(int idx) noexcept {
    switch (idx) {
    case kSubTicker: return "ticker";
    case kSubTrades: return "market_trades";
    case kSubL2: return "l2_data";
    case kSubOrders: return "user";
    default: return "unknown";
    }
}

inline std::atomic<uint64_t> fees_http_ok{0};
inline std::atomic<uint64_t> fees_http_fail{0};
inline std::atomic<uint64_t> fees_parse_ok{0};
inline std::atomic<uint64_t> fees_parse_fail{0};
inline std::atomic<uint64_t> unknown_product_id{0};

inline std::atomic<uint64_t> sub_requested[kSubCount]{};
inline std::atomic<uint64_t> sub_acked[kSubCount]{};
inline std::atomic<uint64_t> sub_errors[kSubCount]{};

inline std::atomic<uint64_t> seq_gap[kSubCount]{};
inline std::atomic<uint64_t> seq_out_of_order[kSubCount]{};

} // namespace coinbase_metrics
} // namespace adapter
