// binance_fix_types.h - FIX 4.4 protocol types for Binance
#error "binance_fix disabled; OrderSocketExecutor is the only execution path"
// See: https://developers.binance.com/docs/binance-spot-api-docs/fix-api
#pragma once

#include <cstdint>
#include <string>
#include <string_view>

namespace binance_fix {

// =============================================================================
// FIX Protocol Constants
// =============================================================================

constexpr char SOH = '\x01';  // FIX field delimiter
constexpr const char* FIX_VERSION = "FIX.4.4";
constexpr const char* TARGET_COMP_ID = "SPOT";

// =============================================================================
// FIX Tag Numbers (subset for Binance)
// =============================================================================

namespace tag {
    // Header
    constexpr int BeginString     = 8;
    constexpr int BodyLength      = 9;
    constexpr int MsgType         = 35;
    constexpr int MsgSeqNum       = 34;
    constexpr int SenderCompID    = 49;
    constexpr int SendingTime     = 52;
    constexpr int TargetCompID    = 56;
    constexpr int CheckSum        = 10;

    // Logon
    constexpr int EncryptMethod   = 98;
    constexpr int HeartBtInt      = 108;
    constexpr int RawDataLength   = 95;
    constexpr int RawData         = 96;
    constexpr int ResetSeqNumFlag = 141;
    constexpr int Username        = 553;
    constexpr int MessageHandling = 25035;

    // Session
    constexpr int TestReqID       = 112;
    constexpr int RefSeqNum       = 45;
    constexpr int Text            = 58;
    constexpr int SessionStatus   = 1409;

    // Order Entry
    constexpr int ClOrdID         = 11;
    constexpr int OrderID         = 37;
    constexpr int ExecID          = 17;
    constexpr int ExecType        = 150;
    constexpr int OrdStatus       = 39;
    constexpr int Symbol          = 55;
    constexpr int Side            = 54;
    constexpr int OrderQty        = 38;
    constexpr int OrdType         = 40;
    constexpr int Price           = 44;
    constexpr int StopPx          = 99;
    constexpr int TimeInForce     = 59;
    constexpr int TransactTime    = 60;
    constexpr int LeavesQty       = 151;
    constexpr int CumQty          = 14;
    constexpr int AvgPx           = 6;
    constexpr int LastQty         = 32;
    constexpr int LastPx          = 31;
    constexpr int OrdRejReason    = 103;
    constexpr int CashOrderQty    = 152;  // For quoteOrderQty
    constexpr int OrigClOrdID     = 41;

    // Binance Custom Tags
    constexpr int RecvWindow             = 25000;
    constexpr int SelfTradePreventMode   = 25001;
    constexpr int CancelRestrictions     = 25002;
    constexpr int WorkingFloor           = 25017;

    // Market Data
    constexpr int MDReqID         = 262;
    constexpr int SubscriptionRequestType = 263;
    constexpr int MarketDepth     = 264;
    constexpr int MDUpdateType    = 265;
    constexpr int NoMDEntryTypes  = 267;
    constexpr int MDEntryType     = 269;
    constexpr int NoRelatedSym    = 146;
    constexpr int NoMDEntries     = 268;
    constexpr int MDEntryPx       = 270;
    constexpr int MDEntrySize     = 271;
}

// =============================================================================
// FIX Message Types
// =============================================================================

namespace msgtype {
    constexpr char Heartbeat          = '0';
    constexpr char TestRequest        = '1';
    constexpr char Reject             = '3';
    constexpr char Logon              = 'A';
    constexpr char Logout             = '5';
    constexpr char ExecutionReport    = '8';
    constexpr char OrderCancelReject  = '9';
    constexpr char NewOrderSingle     = 'D';
    constexpr char NewOrderList       = 'E';
    constexpr char OrderCancelRequest = 'F';
    constexpr char OrderMassCancelRequest = 'q';
    constexpr char OrderMassCancelReport  = 'r';
    constexpr char ListStatus         = 'N';
    constexpr char MarketDataRequest  = 'V';
    constexpr char MarketDataSnapshot = 'W';
    constexpr char MarketDataIncremental = 'X';

    // Binance custom
    constexpr const char* LimitQuery    = "XLQ";
    constexpr const char* LimitResponse = "XLR";
    constexpr const char* OrderAmendKeepPriority = "XAK";
}

// =============================================================================
// Order Types
// =============================================================================

namespace ordtype {
    constexpr char Market     = '1';
    constexpr char Limit      = '2';
    constexpr char Stop       = '3';
    constexpr char StopLimit  = '4';
    constexpr char Pegged     = 'P';
}

// =============================================================================
// Sides
// =============================================================================

namespace side {
    constexpr char Buy  = '1';
    constexpr char Sell = '2';
}

// =============================================================================
// Time In Force
// =============================================================================

namespace tif {
    constexpr char GTC = '1';  // Good Till Cancel
    constexpr char IOC = '3';  // Immediate Or Cancel
    constexpr char FOK = '4';  // Fill Or Kill
}

// =============================================================================
// Execution Types
// =============================================================================

namespace exectype {
    constexpr char New             = '0';
    constexpr char Canceled        = '4';
    constexpr char Replaced        = '5';
    constexpr char Rejected        = '8';
    constexpr char Expired         = 'C';
    constexpr char Trade           = 'F';
    constexpr char TradeCorrect    = 'G';
}

// =============================================================================
// Order Status
// =============================================================================

namespace ordstatus {
    constexpr char New             = '0';
    constexpr char PartiallyFilled = '1';
    constexpr char Filled          = '2';
    constexpr char Canceled        = '4';
    constexpr char PendingCancel   = '6';
    constexpr char Rejected        = '8';
    constexpr char Expired         = 'C';
}

// =============================================================================
// Parsed FIX Message
// =============================================================================

struct FixField {
    int tag;
    std::string_view value;
};

struct FixMessage {
    char msg_type[4] = {0};
    uint32_t msg_seq_num = 0;

    // Common fields (populated based on msg_type)
    std::string_view cl_ord_id;
    std::string_view order_id;
    std::string_view exec_id;
    std::string_view symbol;
    char exec_type = 0;
    char ord_status = 0;
    char side = 0;
    double order_qty = 0.0;
    double cum_qty = 0.0;
    double leaves_qty = 0.0;
    double last_qty = 0.0;
    double last_px = 0.0;
    double avg_px = 0.0;
    std::string_view text;
    int ord_rej_reason = 0;

    // Helpers
    bool is_fill() const { return exec_type == exectype::Trade; }
    bool is_terminal() const {
        return ord_status == ordstatus::Filled ||
               ord_status == ordstatus::Canceled ||
               ord_status == ordstatus::Rejected ||
               ord_status == ordstatus::Expired;
    }
};

// =============================================================================
// Session Statistics
// =============================================================================

struct FixSessionStats {
    uint64_t messages_sent = 0;
    uint64_t messages_recv = 0;
    uint64_t orders_sent = 0;
    uint64_t orders_filled = 0;
    uint64_t orders_rejected = 0;
    uint64_t heartbeats = 0;
    uint64_t reconnects = 0;
    double avg_rtt_us = 0.0;
};

} // namespace binance_fix
