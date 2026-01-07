// binance_fix_msg.h - FIX message builder/parser for Binance
// Zero-copy parsing, minimal allocations for HFT
#pragma once

#include "binance_fix_types.h"
#include "core/config/params.h"
#include <string>
#include <cstring>
#include <cstdio>
#include <cstdlib>
#include <chrono>
#include <charconv>

namespace binance_fix {

// =============================================================================
// UTC Timestamp Generator (FIX format: YYYYMMDD-HH:MM:SS.sss)
// =============================================================================

inline std::string utc_timestamp() {
    auto now = std::chrono::system_clock::now();
    auto ms = std::chrono::duration_cast<std::chrono::milliseconds>(
        now.time_since_epoch()) % 1000;
    auto time = std::chrono::system_clock::to_time_t(now);
    std::tm tm{};
    gmtime_r(&time, &tm);

    char buf[params::buffers::FIX_MSG_TEMP_BUFFER];
    int len = snprintf(buf, sizeof(buf), "%04d%02d%02d-%02d:%02d:%02d.%03d",
                       tm.tm_year + 1900, tm.tm_mon + 1, tm.tm_mday,
                       tm.tm_hour, tm.tm_min, tm.tm_sec,
                       static_cast<int>(ms.count()));
    return std::string(buf, len);
}

// =============================================================================
// FIX Message Builder (stack-based, no allocations in hot path)
// =============================================================================

class FixMsgBuilder {
public:
    FixMsgBuilder() { reset(); }

    void reset() {
        body_len_ = 0;
        body_[0] = '\0';
    }

    // Add tag=value field
    FixMsgBuilder& add(int tag, const char* value) {
        body_len_ += snprintf(body_ + body_len_, sizeof(body_) - body_len_,
                              "%d=%s%c", tag, value, SOH);
        return *this;
    }

    FixMsgBuilder& add(int tag, std::string_view value) {
        body_len_ += snprintf(body_ + body_len_, sizeof(body_) - body_len_,
                              "%d=%.*s%c", tag,
                              static_cast<int>(value.size()), value.data(), SOH);
        return *this;
    }

    FixMsgBuilder& add(int tag, char value) {
        body_len_ += snprintf(body_ + body_len_, sizeof(body_) - body_len_,
                              "%d=%c%c", tag, value, SOH);
        return *this;
    }

    FixMsgBuilder& add(int tag, int value) {
        body_len_ += snprintf(body_ + body_len_, sizeof(body_) - body_len_,
                              "%d=%d%c", tag, value, SOH);
        return *this;
    }

    FixMsgBuilder& add(int tag, uint32_t value) {
        body_len_ += snprintf(body_ + body_len_, sizeof(body_) - body_len_,
                              "%d=%u%c", tag, value, SOH);
        return *this;
    }

    FixMsgBuilder& add(int tag, uint64_t value) {
        body_len_ += snprintf(body_ + body_len_, sizeof(body_) - body_len_,
                              "%d=%llu%c", tag,
                              static_cast<unsigned long long>(value), SOH);
        return *this;
    }

    FixMsgBuilder& add(int tag, double value, int precision = params::buffers::DEFAULT_PRICE_PRECISION) {
        body_len_ += snprintf(body_ + body_len_, sizeof(body_) - body_len_,
                              "%d=%.*f%c", tag, precision, value, SOH);
        return *this;
    }

    // Build complete FIX message with header and trailer
    // Returns the complete message
    std::string build(const char* msg_type, const std::string& sender_comp_id,
                      uint32_t seq_num) {
        char header[params::buffers::HEADER_BUFFER_SIZE];
        int header_len = snprintf(header, sizeof(header),
                                  "%d=%s%c%d=%s%c%d=%u%c%d=%s%c",
                                  tag::MsgType, msg_type, SOH,
                                  tag::SenderCompID, sender_comp_id.c_str(), SOH,
                                  tag::MsgSeqNum, seq_num, SOH,
                                  tag::SendingTime, utc_timestamp().c_str(), SOH);

        // Add TargetCompID
        header_len += snprintf(header + header_len, sizeof(header) - header_len,
                               "%d=%s%c", tag::TargetCompID, TARGET_COMP_ID, SOH);

        // Calculate body length (header + body, without BeginString and BodyLength)
        size_t body_total = header_len + body_len_;

        // Build final message
        char prefix[params::buffers::FIX_PREFIX_SIZE];
        int prefix_len = snprintf(prefix, sizeof(prefix),
                                  "%d=%s%c%d=%zu%c",
                                  tag::BeginString, FIX_VERSION, SOH,
                                  tag::BodyLength, body_total, SOH);

        // Calculate checksum
        uint8_t checksum = 0;
        for (int i = 0; i < prefix_len; ++i) checksum += static_cast<uint8_t>(prefix[i]);
        for (int i = 0; i < header_len; ++i) checksum += static_cast<uint8_t>(header[i]);
        for (size_t i = 0; i < body_len_; ++i) checksum += static_cast<uint8_t>(body_[i]);

        char trailer[params::buffers::FIX_TRAILER_SIZE];
        int trailer_len = snprintf(trailer, sizeof(trailer),
                                   "%d=%03u%c", tag::CheckSum, checksum % 256, SOH);

        // Assemble final message
        std::string result;
        result.reserve(prefix_len + header_len + body_len_ + trailer_len);
        result.append(prefix, prefix_len);
        result.append(header, header_len);
        result.append(body_, body_len_);
        result.append(trailer, trailer_len);

        return result;
    }

    // Get body for signature computation
    // Format: MsgType<SOH>SenderCompID<SOH>TargetCompID<SOH>MsgSeqNum<SOH>SendingTime
    // NOTE: Just VALUES separated by SOH, NOT tag=value format!
    std::string get_logon_payload(const char* msg_type, const std::string& sender_comp_id,
                                  uint32_t seq_num, const std::string& sending_time) {
        std::string payload;
        payload.reserve(params::buffers::FIX_LOGON_PAYLOAD_RESERVE);

        // Values only, separated by SOH (per Binance FIX API docs)
        payload += msg_type;           // "A" for Logon
        payload += SOH;
        payload += sender_comp_id;     // 1-8 chars, NOT the API key!
        payload += SOH;
        payload += TARGET_COMP_ID;     // "SPOT"
        payload += SOH;
        payload += std::to_string(seq_num);
        payload += SOH;
        payload += sending_time;       // YYYYMMDD-HH:MM:SS.sss

        return payload;
    }

private:
    char body_[params::buffers::FIX_BODY_BUFFER_SIZE];
    size_t body_len_ = 0;
};

// =============================================================================
// FIX Message Parser (zero-copy, returns string_views into original buffer)
// =============================================================================

class FixMsgParser {
public:
    // Parse a FIX message, returns true if valid
    bool parse(std::string_view msg, FixMessage& out) {
        out = FixMessage{};
        const char* p = msg.data();
        const char* end = p + msg.size();

        while (p < end) {
            // Find tag
            const char* eq = static_cast<const char*>(memchr(p, '=', end - p));
            if (!eq) break;

            int tag = 0;
            auto [ptr, ec] = std::from_chars(p, eq, tag);
            if (ec != std::errc{}) break;

            // Find value end (SOH)
            const char* val_start = eq + 1;
            const char* soh = static_cast<const char*>(memchr(val_start, SOH, end - val_start));
            if (!soh) soh = end;

            std::string_view value(val_start, soh - val_start);

            // Dispatch based on tag
            switch (tag) {
                case tag::MsgType:
                    if (value.size() < sizeof(out.msg_type)) {
                        memcpy(out.msg_type, value.data(), value.size());
                    }
                    break;
                case tag::MsgSeqNum:
                    std::from_chars(value.data(), value.data() + value.size(), out.msg_seq_num);
                    break;
                case tag::ClOrdID:
                    out.cl_ord_id = value;
                    break;
                case tag::OrderID:
                    out.order_id = value;
                    break;
                case tag::ExecID:
                    out.exec_id = value;
                    break;
                case tag::Symbol:
                    out.symbol = value;
                    break;
                case tag::ExecType:
                    if (!value.empty()) out.exec_type = value[0];
                    break;
                case tag::OrdStatus:
                    if (!value.empty()) out.ord_status = value[0];
                    break;
                case tag::Side:
                    if (!value.empty()) out.side = value[0];
                    break;
                case tag::OrderQty:
                    out.order_qty = fast_atof(value);
                    break;
                case tag::CumQty:
                    out.cum_qty = fast_atof(value);
                    break;
                case tag::LeavesQty:
                    out.leaves_qty = fast_atof(value);
                    break;
                case tag::LastQty:
                    out.last_qty = fast_atof(value);
                    break;
                case tag::LastPx:
                    out.last_px = fast_atof(value);
                    break;
                case tag::AvgPx:
                    out.avg_px = fast_atof(value);
                    break;
                case tag::Text:
                    out.text = value;
                    break;
                case tag::OrdRejReason:
                    std::from_chars(value.data(), value.data() + value.size(), out.ord_rej_reason);
                    break;
            }

            p = soh + 1;
        }

        return out.msg_type[0] != 0;
    }

private:
    static double fast_atof(std::string_view s) {
        double result = 0.0;
        std::from_chars(s.data(), s.data() + s.size(), result);
        return result;
    }
};

// =============================================================================
// Pre-built Message Templates
// =============================================================================

inline std::string build_logon(const std::string& sender_comp_id,
                               const std::string& api_key,
                               const std::string& signature,
                               uint32_t seq_num,
                               int heartbeat_interval = params::venues::binance::FIX_HEARTBEAT_SEC) {
    std::string sending_time = utc_timestamp();

    FixMsgBuilder builder;
    builder.add(tag::MsgType, msgtype::Logon)
           .add(tag::SenderCompID, sender_comp_id)
           .add(tag::TargetCompID, TARGET_COMP_ID)
           .add(tag::MsgSeqNum, seq_num)
           .add(tag::SendingTime, sending_time)
           .add(tag::EncryptMethod, 0)
           .add(tag::HeartBtInt, heartbeat_interval)
           .add(tag::RawDataLength, static_cast<int>(signature.size()))
           .add(tag::RawData, signature)
           .add(tag::ResetSeqNumFlag, "Y")
           .add(tag::Username, api_key)
           .add(tag::MessageHandling, 1);  // 1 = UNORDERED (per Binance docs)

    // Calculate body length manually for logon
    std::string body;
    body.reserve(params::buffers::FIX_LOGON_BODY_RESERVE);

    auto add_field = [&](int tag, const auto& val) {
        body += std::to_string(tag);
        body += '=';
        if constexpr (std::is_same_v<std::decay_t<decltype(val)>, std::string>) {
            body += val;
        } else if constexpr (std::is_same_v<std::decay_t<decltype(val)>, const char*>) {
            body += val;
        } else if constexpr (std::is_same_v<std::decay_t<decltype(val)>, char>) {
            body += val;
        } else {
            body += std::to_string(val);
        }
        body += SOH;
    };

    add_field(tag::MsgType, "A");
    add_field(tag::SenderCompID, sender_comp_id);
    add_field(tag::TargetCompID, TARGET_COMP_ID);
    add_field(tag::MsgSeqNum, seq_num);
    add_field(tag::SendingTime, sending_time);
    add_field(tag::EncryptMethod, 0);
    add_field(tag::HeartBtInt, heartbeat_interval);
    add_field(tag::RawDataLength, static_cast<int>(signature.size()));
    add_field(tag::RawData, signature);
    add_field(tag::ResetSeqNumFlag, "Y");
    add_field(tag::Username, api_key);
    add_field(tag::MessageHandling, 1);  // UNORDERED

    // Build complete message
    std::string prefix = std::to_string(tag::BeginString) + "=" + FIX_VERSION + SOH +
                         std::to_string(tag::BodyLength) + "=" + std::to_string(body.size()) + SOH;

    // Checksum
    uint8_t checksum = 0;
    for (char c : prefix) checksum += static_cast<uint8_t>(c);
    for (char c : body) checksum += static_cast<uint8_t>(c);

    char cs_buf[params::buffers::FIX_TRAILER_SIZE];
    snprintf(cs_buf, sizeof(cs_buf), "%03u", checksum % 256);
    std::string trailer = std::to_string(tag::CheckSum) + "=" + cs_buf + SOH;

    return prefix + body + trailer;
}

inline std::string build_heartbeat(const std::string& sender_comp_id,
                                   uint32_t seq_num,
                                   const std::string& test_req_id = "") {
    FixMsgBuilder builder;
    if (!test_req_id.empty()) {
        builder.add(tag::TestReqID, test_req_id);
    }
    char mt[2] = {msgtype::Heartbeat, '\0'};
    return builder.build(mt, sender_comp_id, seq_num);
}

inline std::string build_logout(const std::string& sender_comp_id,
                                uint32_t seq_num,
                                const std::string& text = "") {
    FixMsgBuilder builder;
    if (!text.empty()) {
        builder.add(tag::Text, text);
    }
    char mt[2] = {msgtype::Logout, '\0'};
    return builder.build(mt, sender_comp_id, seq_num);
}

inline std::string build_new_order_single(const std::string& sender_comp_id,
                                          uint32_t seq_num,
                                          const std::string& cl_ord_id,
                                          const std::string& symbol,
                                          char side,
                                          char ord_type,
                                          double qty,
                                          double price = 0.0,
                                          char time_in_force = tif::GTC) {
    FixMsgBuilder builder;
    builder.add(tag::ClOrdID, cl_ord_id)
           .add(tag::Symbol, symbol)
           .add(tag::Side, side)
           .add(tag::OrderQty, qty)
           .add(tag::OrdType, ord_type);

    if (ord_type != ordtype::Market && price > 0.0) {
        builder.add(tag::Price, price);
    }

    if (ord_type != ordtype::Market) {
        builder.add(tag::TimeInForce, time_in_force);
    }

    char mt[2] = {msgtype::NewOrderSingle, '\0'};
    return builder.build(mt, sender_comp_id, seq_num);
}

inline std::string build_order_cancel(const std::string& sender_comp_id,
                                      uint32_t seq_num,
                                      const std::string& cl_ord_id,
                                      const std::string& orig_cl_ord_id,
                                      const std::string& symbol,
                                      char side) {
    FixMsgBuilder builder;
    builder.add(tag::ClOrdID, cl_ord_id)
           .add(tag::OrigClOrdID, orig_cl_ord_id)
           .add(tag::Symbol, symbol)
           .add(tag::Side, side);

    char mt[2] = {msgtype::OrderCancelRequest, '\0'};
    return builder.build(mt, sender_comp_id, seq_num);
}

} // namespace binance_fix
