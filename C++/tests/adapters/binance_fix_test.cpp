// binance_fix_test.cpp - Isolated test for Binance FIX API connection
// Compile: c++ -std=c++23 -O2 -o binance_fix_test binance_fix_test.cpp -I.. -lssl -lcrypto -lpthread
// Run: source ../.env && ./binance_fix_test

#include <iostream>
#include <string>
#include <thread>
#include <chrono>
#include <cstdlib>
#include <atomic>
#include <csignal>

// Boost ASIO
#include <boost/asio.hpp>
#include <boost/asio/ssl.hpp>
#include <openssl/ssl.h>  // For SSL_set_tlsext_host_name

// Our FIX components
#include "../adapters/binance_fix/binance_fix_types.h"
#include "../adapters/binance_fix/binance_fix_msg.h"
#include "../adapters/common/auth/ed25519_sign.h"

using namespace binance_fix;
namespace asio = boost::asio;
using tcp = asio::ip::tcp;
using ssl_socket = asio::ssl::stream<tcp::socket>;

// Global shutdown flag
std::atomic<bool> g_shutdown{false};

// Build logon message with exact field order per Binance spec
std::string build_logon_manual(const std::string& api_key,
                                const std::string& signature,
                                uint32_t seq_num,
                                const std::string& sending_time,
                                int heartbeat_interval) {
    // Build body first (everything except BeginString, BodyLength, CheckSum)
    std::string body;
    body.reserve(512);

    auto add = [&](int tag, const std::string& val) {
        body += std::to_string(tag);
        body += '=';
        body += val;
        body += SOH;
    };

    auto add_int = [&](int tag, int val) {
        body += std::to_string(tag);
        body += '=';
        body += std::to_string(val);
        body += SOH;
    };

    auto add_char = [&](int tag, char val) {
        body += std::to_string(tag);
        body += '=';
        body += val;
        body += SOH;
    };

    // Standard header fields
    // NOTE: SenderCompID must be 1-8 chars per Binance regex: ^[a-zA-Z0-9-_]{1,8}$
    static const char* SENDER_COMP_ID = "TRIARB1";
    add_char(tag::MsgType, 'A');           // 35=A (Logon)
    add(tag::SenderCompID, SENDER_COMP_ID);// 49=<short_id> (NOT the API key!)
    add(tag::TargetCompID, TARGET_COMP_ID);// 56=SPOT
    add_int(tag::MsgSeqNum, seq_num);      // 34=1
    add(tag::SendingTime, sending_time);   // 52=YYYYMMDD-HH:MM:SS.sss

    // Logon-specific fields (all required per Binance docs)
    add_int(tag::EncryptMethod, 0);        // 98=0 (None)
    add_int(tag::HeartBtInt, heartbeat_interval); // 108=30
    add_int(tag::RawDataLength, static_cast<int>(signature.size())); // 95=<len>
    add(tag::RawData, signature);          // 96=<signature>
    add_char(tag::ResetSeqNumFlag, 'Y');   // 141=Y
    add(tag::Username, api_key);           // 553=<API_KEY>
    add_int(tag::MessageHandling, 1);      // 25035=1 (UNORDERED)

    // Build prefix: BeginString + BodyLength
    std::string prefix;
    prefix += std::to_string(tag::BeginString);
    prefix += '=';
    prefix += FIX_VERSION;
    prefix += SOH;
    prefix += std::to_string(tag::BodyLength);
    prefix += '=';
    prefix += std::to_string(body.size());
    prefix += SOH;

    // Calculate checksum over prefix + body
    uint8_t checksum = 0;
    for (char c : prefix) checksum += static_cast<uint8_t>(c);
    for (char c : body) checksum += static_cast<uint8_t>(c);

    // Build trailer
    char cs_buf[8];
    snprintf(cs_buf, sizeof(cs_buf), "%03u", checksum % 256);
    std::string trailer;
    trailer += std::to_string(tag::CheckSum);
    trailer += '=';
    trailer += cs_buf;
    trailer += SOH;

    return prefix + body + trailer;
}

void signal_handler(int) {
    std::cout << "\n[SIGNAL] Shutdown requested\n";
    g_shutdown = true;
}

// Simple synchronous FIX test client
class FixTestClient {
public:
    FixTestClient(asio::io_context& io, asio::ssl::context& ssl_ctx)
        : socket_(io, ssl_ctx)
        , resolver_(io)
    {}

    bool connect(const std::string& host, const std::string& port) {
        try {
            std::cout << "[FIX] Resolving " << host << ":" << port << "...\n";
            auto endpoints = resolver_.resolve(host, port);

            std::cout << "[FIX] Connecting...\n";
            asio::connect(socket_.lowest_layer(), endpoints);

            // Set TCP options
            socket_.lowest_layer().set_option(tcp::no_delay(true));

            // Set SNI hostname (required for Binance)
            if (!SSL_set_tlsext_host_name(socket_.native_handle(), host.c_str())) {
                std::cerr << "[FIX] Failed to set SNI hostname\n";
            }

            std::cout << "[FIX] TLS handshake...\n";
            socket_.handshake(asio::ssl::stream_base::client);

            std::cout << "[FIX] Connected successfully!\n";
            connected_ = true;
            return true;
        } catch (const std::exception& e) {
            std::cerr << "[FIX] Connection failed: " << e.what() << "\n";
            return false;
        }
    }

    bool logon(const std::string& api_key, const std::string& ed25519_key) {
        // Create signer
        std::cout << "[FIX] Loading Ed25519 key (" << strlen(ed25519_key.c_str()) << " bytes)...\n";
        auth::Ed25519Signer signer(ed25519_key);
        if (!signer.is_valid()) {
            std::cerr << "[FIX] Failed to load Ed25519 key - check key format!\n";
            std::cerr << "[FIX] Key starts with: " << ed25519_key.substr(0, 40) << "...\n";
            return false;
        }
        std::cout << "[FIX] Ed25519 signer initialized successfully\n";

        // Test signature
        std::string test_data = "test";
        std::string test_sig = signer.sign(test_data);
        std::cout << "[FIX] Test signature length: " << test_sig.size() << " (expected: 88 base64 chars)\n";

        // Generate logon payload for signature
        std::string sending_time = utc_timestamp();
        uint32_t seq_num = ++seq_num_;

        // SenderCompID must be 1-8 chars, NOT the API key!
        static const std::string SENDER_COMP_ID = "TRIARB1";

        // Build signature payload: A<SOH>SenderCompID<SOH>SPOT<SOH>MsgSeqNum<SOH>SendingTime
        // Note: Just values separated by SOH, NOT tag=value format
        std::string sig_payload;
        sig_payload += "A";           // MsgType value (Logon)
        sig_payload += SOH;
        sig_payload += SENDER_COMP_ID; // SenderCompID (1-8 chars, NOT API key!)
        sig_payload += SOH;
        sig_payload += TARGET_COMP_ID; // TargetCompID value = "SPOT"
        sig_payload += SOH;
        sig_payload += std::to_string(seq_num); // MsgSeqNum value
        sig_payload += SOH;
        sig_payload += sending_time;  // SendingTime value

        // Debug: show readable payload
        std::string readable = sig_payload;
        for (char& c : readable) { if (c == SOH) c = '|'; }
        std::cout << "[FIX] Signature payload: " << readable << "\n";

        std::string signature = signer.sign(sig_payload);
        if (signature.empty()) {
            std::cerr << "[FIX] Failed to sign logon message\n";
            return false;
        }
        std::cout << "[FIX] Signature (base64): " << signature.substr(0, 30) << "...\n";

        // Build logon message (api_key goes in Username field 553, not SenderCompID)
        std::string logon = build_logon_manual(api_key, signature, seq_num, sending_time, 30);

        // Debug: print readable message
        std::string msg_readable = logon;
        for (char& c : msg_readable) { if (c == SOH) c = '|'; }
        std::cout << "[FIX] Raw message:\n" << msg_readable << "\n";

        std::cout << "[FIX] Sending LOGON (seq=" << seq_num << ")...\n";
        send(logon);

        // Wait for response
        std::string response = receive();
        if (response.empty()) {
            std::cerr << "[FIX] No response to LOGON\n";
            return false;
        }

        // Parse response
        FixMsgParser parser;
        FixMessage msg;
        if (!parser.parse(response, msg)) {
            std::cerr << "[FIX] Failed to parse response\n";
            return false;
        }

        if (msg.msg_type[0] == msgtype::Logon) {
            std::cout << "[FIX] LOGON successful! (seq=" << msg.msg_seq_num << ")\n";
            logged_in_ = true;
            return true;
        } else if (msg.msg_type[0] == msgtype::Logout) {
            std::cerr << "[FIX] LOGON rejected: " << std::string(msg.text) << "\n";
            return false;
        } else if (msg.msg_type[0] == msgtype::Reject) {
            std::cerr << "[FIX] LOGON rejected (Reject): " << std::string(msg.text) << "\n";
            return false;
        }

        std::cerr << "[FIX] Unexpected response type: " << msg.msg_type << "\n";
        return false;
    }

    bool send_test_request() {
        if (!logged_in_) return false;

        uint32_t seq_num = ++seq_num_;
        std::string test_req_id = "TEST_" + std::to_string(seq_num);

        FixMsgBuilder builder;
        builder.add(tag::TestReqID, test_req_id);

        char mt[2] = {msgtype::TestRequest, '\0'};
        std::string msg = builder.build(mt, sender_comp_id_, seq_num);

        std::cout << "[FIX] Sending TEST_REQUEST (seq=" << seq_num << ")...\n";
        send(msg);

        // Wait for heartbeat response
        std::string response = receive();
        if (response.empty()) {
            std::cerr << "[FIX] No response to TEST_REQUEST\n";
            return false;
        }

        FixMsgParser parser;
        FixMessage resp;
        if (parser.parse(response, resp) && resp.msg_type[0] == msgtype::Heartbeat) {
            std::cout << "[FIX] Received HEARTBEAT response (seq=" << resp.msg_seq_num << ")\n";
            return true;
        }

        std::cout << "[FIX] Response type: " << resp.msg_type << "\n";
        return true;
    }

    // Place a limit order (IOC - won't remain on book)
    bool place_ioc_order(const std::string& symbol, char fix_side, double qty, double price) {
        if (!logged_in_) return false;

        uint32_t seq_num = ++seq_num_;
        std::string cl_ord_id = "TEST" + std::to_string(seq_num);

        std::string order_msg = build_new_order_single(
            sender_comp_id_, seq_num, cl_ord_id,
            symbol, fix_side, ordtype::Limit, qty, price, tif::IOC);

        // Debug
        std::string readable = order_msg;
        for (char& c : readable) { if (c == SOH) c = '|'; }
        std::cout << "[FIX] Order message:\n" << readable << "\n";

        std::cout << "[FIX] Sending NEW_ORDER_SINGLE IOC (seq=" << seq_num
                  << ", symbol=" << symbol << ", side=" << fix_side
                  << ", qty=" << qty << ", price=" << price << ")...\n";
        send(order_msg);

        // Wait for execution report(s)
        for (int i = 0; i < 5; ++i) {  // May get multiple reports
            std::string response = receive();
            if (response.empty()) {
                std::cout << "[FIX] No more responses\n";
                break;
            }

            // Debug raw response
            std::string resp_readable = response;
            for (char& c : resp_readable) { if (c == SOH) c = '|'; }
            std::cout << "[FIX] Response:\n" << resp_readable << "\n";

            FixMsgParser parser;
            FixMessage msg;
            if (!parser.parse(response, msg)) {
                std::cerr << "[FIX] Failed to parse response\n";
                continue;
            }

            if (msg.msg_type[0] == msgtype::ExecutionReport) {
                std::cout << "[FIX] ExecutionReport: execType=" << msg.exec_type
                          << " ordStatus=" << msg.ord_status
                          << " cumQty=" << msg.cum_qty
                          << " avgPx=" << msg.avg_px;
                if (!msg.text.empty()) {
                    std::cout << " text=" << std::string(msg.text);
                }
                std::cout << "\n";

                // Check if terminal
                if (msg.is_terminal()) {
                    if (msg.ord_status == ordstatus::Filled) {
                        std::cout << "[FIX] ORDER FILLED! qty=" << msg.cum_qty << " avgPx=" << msg.avg_px << "\n";
                    } else if (msg.ord_status == ordstatus::Canceled || msg.ord_status == ordstatus::Expired) {
                        std::cout << "[FIX] Order cancelled/expired (IOC not filled)\n";
                    } else if (msg.ord_status == ordstatus::Rejected) {
                        std::cout << "[FIX] ORDER REJECTED: " << std::string(msg.text) << "\n";
                    }
                    return msg.ord_status != ordstatus::Rejected;
                }
            } else if (msg.msg_type[0] == msgtype::Reject) {
                std::cout << "[FIX] Message REJECTED: " << std::string(msg.text) << "\n";
                return false;
            }
        }
        return true;
    }

    // Place a market order
    bool place_market_order(const std::string& symbol, char fix_side, double qty) {
        if (!logged_in_) return false;

        uint32_t seq_num = ++seq_num_;
        std::string cl_ord_id = "MKT" + std::to_string(seq_num);

        std::string order_msg = build_new_order_single(
            sender_comp_id_, seq_num, cl_ord_id,
            symbol, fix_side, ordtype::Market, qty);

        // Debug
        std::string readable = order_msg;
        for (char& c : readable) { if (c == SOH) c = '|'; }
        std::cout << "[FIX] Market order message:\n" << readable << "\n";

        std::cout << "[FIX] Sending MARKET ORDER (seq=" << seq_num
                  << ", symbol=" << symbol << ", side=" << fix_side
                  << ", qty=" << qty << ")...\n";
        send(order_msg);

        // Wait for execution reports
        for (int i = 0; i < 5; ++i) {
            std::string response = receive();
            if (response.empty()) break;

            std::string resp_readable = response;
            for (char& c : resp_readable) { if (c == SOH) c = '|'; }
            std::cout << "[FIX] Response:\n" << resp_readable << "\n";

            FixMsgParser parser;
            FixMessage msg;
            if (!parser.parse(response, msg)) continue;

            if (msg.msg_type[0] == msgtype::ExecutionReport) {
                std::cout << "[FIX] ExecutionReport: execType=" << msg.exec_type
                          << " ordStatus=" << msg.ord_status
                          << " cumQty=" << msg.cum_qty
                          << " avgPx=" << msg.avg_px << "\n";

                if (msg.is_terminal()) {
                    if (msg.ord_status == ordstatus::Filled) {
                        std::cout << "[FIX] MARKET ORDER FILLED! qty=" << msg.cum_qty
                                  << " avgPx=" << msg.avg_px << "\n";
                        return true;
                    } else if (msg.ord_status == ordstatus::Rejected) {
                        std::cout << "[FIX] REJECTED: " << std::string(msg.text) << "\n";
                        return false;
                    }
                }
            }
        }
        return true;
    }

    bool logout() {
        if (!connected_) return true;

        if (logged_in_) {
            uint32_t seq_num = ++seq_num_;
            std::string msg = build_logout(sender_comp_id_, seq_num, "Normal disconnect");

            std::cout << "[FIX] Sending LOGOUT (seq=" << seq_num << ")...\n";
            send(msg);

            // Wait for logout response
            std::string response = receive();
            if (!response.empty()) {
                FixMsgParser parser;
                FixMessage resp;
                if (parser.parse(response, resp) && resp.msg_type[0] == msgtype::Logout) {
                    std::cout << "[FIX] LOGOUT confirmed (seq=" << resp.msg_seq_num << ")\n";
                }
            }
            logged_in_ = false;
        }

        connected_ = false;
        return true;
    }

    void set_sender_comp_id(const std::string& id) { sender_comp_id_ = id; }

private:
    void send(const std::string& msg) {
        try {
            asio::write(socket_, asio::buffer(msg));
            std::cout << "[FIX] Sent " << msg.size() << " bytes\n";
        } catch (const std::exception& e) {
            std::cerr << "[FIX] Send failed: " << e.what() << "\n";
        }
    }

    std::string receive() {
        try {
            // Read with timeout
            char buf[4096];
            socket_.lowest_layer().non_blocking(true);

            size_t total = 0;
            auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(10);

            while (std::chrono::steady_clock::now() < deadline) {
                boost::system::error_code ec;
                size_t n = socket_.read_some(asio::buffer(buf + total, sizeof(buf) - total), ec);

                if (ec == asio::error::would_block) {
                    std::this_thread::sleep_for(std::chrono::milliseconds(10));
                    continue;
                }
                if (ec) {
                    std::cerr << "[FIX] Read error: " << ec.message() << "\n";
                    // Return whatever we received before error
                    if (total > 0) {
                        std::string partial(buf, total);
                        std::string readable = partial;
                        for (char& c : readable) { if (c == '\x01') c = '|'; }
                        std::cout << "[FIX] Partial data before error: " << readable << "\n";
                        return partial;
                    }
                    break;
                }

                total += n;

                // Check if we have a complete message (ends with 10=XXX|)
                std::string data(buf, total);
                if (data.find("10=") != std::string::npos) {
                    // Find the SOH after checksum
                    size_t cs_pos = data.rfind("10=");
                    if (cs_pos != std::string::npos && cs_pos + 6 < total) {
                        std::cout << "[FIX] Received " << total << " bytes\n";
                        return data;
                    }
                }
            }

            if (total > 0) {
                return std::string(buf, total);
            }
        } catch (const std::exception& e) {
            std::cerr << "[FIX] Receive failed: " << e.what() << "\n";
        }
        return "";
    }

    ssl_socket socket_;
    tcp::resolver resolver_;
    bool connected_ = false;
    bool logged_in_ = false;
    uint32_t seq_num_ = 0;
    std::string sender_comp_id_;
};

int main() {
    std::cout << "=== Binance FIX API Test ===\n\n";

    // Setup signal handler
    signal(SIGINT, signal_handler);
    signal(SIGTERM, signal_handler);

    // Get credentials from environment
    const char* api_key = std::getenv("BINANCE_API_KEY");
    const char* ed25519_key = std::getenv("BINANCE_ED25519_PRIVATE_KEY");

    if (!api_key || !ed25519_key) {
        std::cerr << "ERROR: Missing environment variables.\n";
        std::cerr << "Run: source .env && ./binance_fix_test\n";
        return 1;
    }

    std::cout << "[CONFIG] API Key: " << std::string(api_key).substr(0, 10) << "...\n";
    std::cout << "[CONFIG] Ed25519 Key: " << (strlen(ed25519_key) > 0 ? "loaded" : "missing") << "\n\n";

    // Binance FIX endpoints
    // Production: fix-oe.binance.com:9000
    // Testnet: fix-oe.testnet.binance.vision:9000
    const bool USE_TESTNET = false;  // Set to true for testnet
    const std::string host = USE_TESTNET ? "fix-oe.testnet.binance.vision" : "fix-oe.binance.com";
    const std::string port = "9000";

    try {
        asio::io_context io;
        asio::ssl::context ssl_ctx(asio::ssl::context::tlsv12_client);
        ssl_ctx.set_default_verify_paths();
        ssl_ctx.set_verify_mode(asio::ssl::verify_peer);

        FixTestClient client(io, ssl_ctx);
        // SenderCompID must be 1-8 chars, NOT the API key!
        client.set_sender_comp_id("TRIARB1");

        // Step 1: Connect
        std::cout << "--- Step 1: Connect ---\n";
        if (!client.connect(host, port)) {
            return 1;
        }

        // Step 2: Logon
        std::cout << "\n--- Step 2: Logon ---\n";
        if (!client.logon(api_key, ed25519_key)) {
            return 1;
        }

        // Step 3: Test Request
        std::cout << "\n--- Step 3: Test Request ---\n";
        client.send_test_request();

        // Step 4: Place IOC limit order (won't fill - far from market)
        std::cout << "\n--- Step 4: IOC Limit Order (won't fill) ---\n";
        // Buy 0.001 ETH at 0.001 BTC (won't fill - way below market ~0.035)
        client.place_ioc_order("ETHBTC", side::Buy, 0.001, 0.001);

        std::this_thread::sleep_for(std::chrono::seconds(1));

        // Step 5: Place small market order (~$4 worth)
        std::cout << "\n--- Step 5: Market Order (REAL TRADE!) ---\n";
        // Buy 0.001 ETH market (~0.000035 BTC ≈ $4)
        client.place_market_order("ETHBTC", side::Buy, 0.001);

        std::this_thread::sleep_for(std::chrono::seconds(1));

        // Step 6: Logout
        std::cout << "\n--- Step 6: Logout ---\n";
        client.logout();

        std::cout << "\n=== Test Complete ===\n";
        return 0;

    } catch (const std::exception& e) {
        std::cerr << "FATAL: " << e.what() << "\n";
        return 1;
    }
}
