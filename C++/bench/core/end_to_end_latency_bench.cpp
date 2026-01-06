// End-to-end local latency benchmark
// Measures everything EXCEPT network: WebSocket decode → JSON parse → Engine → Decision → HMAC Sign
//
// This gives realistic "tick-to-decision-to-order" latency for the local processing path.
//
// Stages:
//   T0: Packet received (WebSocket frame decode)
//   T1: Parsing complete (simdjson)
//   T2: Engine evaluation done (matrix update + triangle scan)
//   T3: Sizing and balance check done (pair arb scan + depth verification)
//   T4: Order payload built and HMAC signed

#include <cstdio>
#include <cstring>
#include <chrono>
#include <vector>
#include <string>
#include <algorithm>
#include <numeric>
#include <cmath>

#include "core/runtime/runtime.h"
#include "core/engine/engine.h"
#include "trading/planning/pair_arb_planner.h"
#include "trading/planning/pair_arb_depth_verifier.h"
#include "adapters/common/parsing/fast_parser.h"
#include "adapters/common/auth/hmac_ultra.h"
#include "infra/cpu_affinity.h"
#include "infra/tsc_timer.h"
#include <simdjson.h>

// Sample WebSocket messages (realistic Binance format)
static const char* SAMPLE_TICKER_MSG = R"({
    "e": "24hrTicker",
    "s": "BTCUSDT",
    "b": "98234.56",
    "B": "1.234",
    "a": "98235.12",
    "A": "0.567",
    "E": 1703123456789
})";

static const char* SAMPLE_DEPTH_MSG = R"({
    "e": "depthUpdate",
    "s": "ETHUSDT",
    "b": [["3456.78", "2.5"], ["3456.50", "5.0"], ["3456.00", "10.0"]],
    "a": [["3457.00", "1.5"], ["3457.50", "3.0"], ["3458.00", "8.0"]],
    "E": 1703123456790
})";

// Simulate WebSocket frame header parsing (2-14 bytes overhead)
static inline size_t parse_ws_frame_header(const uint8_t* data, size_t len,
                                            size_t* payload_offset, size_t* payload_len) {
    if (len < 2) return 0;

    uint8_t first = data[0];
    uint8_t second = data[1];

    // bool fin = (first & 0x80) != 0;
    // uint8_t opcode = first & 0x0F;
    bool masked = (second & 0x80) != 0;
    uint64_t payload_length = second & 0x7F;

    size_t header_len = 2;

    if (payload_length == 126) {
        if (len < 4) return 0;
        payload_length = ((uint64_t)data[2] << 8) | data[3];
        header_len = 4;
    } else if (payload_length == 127) {
        if (len < 10) return 0;
        payload_length = 0;
        for (int i = 0; i < 8; i++) {
            payload_length = (payload_length << 8) | data[2 + i];
        }
        header_len = 10;
    }

    if (masked) header_len += 4;  // Mask key

    *payload_offset = header_len;
    *payload_len = (size_t)payload_length;
    return header_len;
}

// =============================================================================
// Percentile calculation helpers
// =============================================================================
struct LatencyStats {
    double avg_ns;
    double p50_ns;
    double p99_ns;
    double min_ns;
    double max_ns;
};

static LatencyStats calculate_percentiles(std::vector<uint64_t>& latencies_cycles, double ns_per_cycle) {
    if (latencies_cycles.empty()) {
        return {0, 0, 0, 0, 0};
    }

    std::sort(latencies_cycles.begin(), latencies_cycles.end());

    size_t n = latencies_cycles.size();
    size_t p50_idx = n / 2;
    size_t p99_idx = (n * 99) / 100;

    double sum = 0;
    for (auto c : latencies_cycles) {
        sum += c;
    }

    return {
        .avg_ns = (sum / n) * ns_per_cycle,
        .p50_ns = latencies_cycles[p50_idx] * ns_per_cycle,
        .p99_ns = latencies_cycles[p99_idx] * ns_per_cycle,
        .min_ns = latencies_cycles[0] * ns_per_cycle,
        .max_ns = latencies_cycles[n - 1] * ns_per_cycle
    };
}

// Sample order signing payload (realistic Binance WebSocket API format)
static const char* SAMPLE_ORDER_PAYLOAD =
    "apiKey=abc123def456ghi789&newClientOrderId=x-ORDER001&"
    "quantity=0.00123&side=BUY&symbol=BTCUSDT&"
    "timestamp=1703123456789&type=MARKET";

// Simple fast path JSON extraction for benchmark (replaces missing extract_binance_ticker)
// This mimics what the real parser does - extract bid/ask from JSON
static inline bool extract_bid_ask_fast(const char* json, size_t len, double& bid, double& ask) {
    // Simple strchr-based extraction for "b" and "a" fields
    // This is a simplified version that matches the hot path pattern
    const char* b_pos = (const char*)memchr(json, 'b', len);
    const char* a_pos = (const char*)memchr(json, 'a', len);

    if (!b_pos || !a_pos) return false;

    // Find the quoted value after "b":
    while (b_pos < json + len && *b_pos != '"') b_pos++;
    if (b_pos >= json + len) return false;
    b_pos++; // skip opening quote
    const char* b_end = (const char*)memchr(b_pos, '"', len - (b_pos - json));
    if (!b_end) return false;

    // Parse bid
    char bid_buf[32];
    size_t bid_len = std::min<size_t>(b_end - b_pos, 31);
    memcpy(bid_buf, b_pos, bid_len);
    bid_buf[bid_len] = '\0';
    bid = std::strtod(bid_buf, nullptr);

    // Find the quoted value after "a":
    while (a_pos < json + len && *a_pos != '"') a_pos++;
    if (a_pos >= json + len) return false;
    a_pos++; // skip opening quote
    const char* a_end = (const char*)memchr(a_pos, '"', len - (a_pos - json));
    if (!a_end) return false;

    // Parse ask
    char ask_buf[32];
    size_t ask_len = std::min<size_t>(a_end - a_pos, 31);
    memcpy(ask_buf, a_pos, ask_len);
    ask_buf[ask_len] = '\0';
    ask = std::strtod(ask_buf, nullptr);

    return true;
}

// Create a fake WebSocket frame around JSON payload
static std::vector<uint8_t> create_ws_frame(const char* json) {
    size_t json_len = strlen(json);
    std::vector<uint8_t> frame;

    // Simple unmasked text frame
    frame.push_back(0x81);  // FIN + TEXT opcode

    if (json_len < 126) {
        frame.push_back((uint8_t)json_len);
    } else if (json_len < 65536) {
        frame.push_back(126);
        frame.push_back((json_len >> 8) & 0xFF);
        frame.push_back(json_len & 0xFF);
    } else {
        frame.push_back(127);
        for (int i = 7; i >= 0; i--) {
            frame.push_back((json_len >> (i * 8)) & 0xFF);
        }
    }

    // Append JSON payload
    frame.insert(frame.end(), json, json + json_len);
    return frame;
}

int main() {
    // Initialize TSC timer for nanosecond precision
    tsc_init();
    double ns_per_cycle = tsc_ns_per_cycle();

    // Request P-core on Apple Silicon for consistent latency
    cpu_set_qos_hint(true);

    printf("═══════════════════════════════════════════════════════════════════\n");
    printf("  END-TO-END LOCAL LATENCY BENCHMARK (T0 → T4)\n");
    printf("  (WebSocket decode → JSON parse → Engine → Decision → HMAC Sign)\n");
    printf("═══════════════════════════════════════════════════════════════════\n");
    printf("TSC frequency: %.2f GHz\n\n", tsc_frequency_hz() / 1e9);

    constexpr int ITERATIONS = 100000;
    constexpr int WARMUP = 10000;  // More warmup for stable results

    // Pre-warmup: Run a tight loop to boost CPU frequency
    printf("Warming up CPU...\n");
    volatile double cpu_warmer = 0;
    for (int i = 0; i < 1000000; i++) {
        cpu_warmer += i * 0.0001;
    }
    (void)cpu_warmer;

    // Create WebSocket frames
    auto ticker_frame = create_ws_frame(SAMPLE_TICKER_MSG);
    auto depth_frame = create_ws_frame(SAMPLE_DEPTH_MSG);

    // Initialize simdjson parser (reused)
    simdjson::ondemand::parser parser;

    // Pre-allocate padded buffer for simdjson
    std::string padded_json;
    padded_json.reserve(1024 + simdjson::SIMDJSON_PADDING);

    // ==========================================================================
    // STAGE 1: WebSocket Frame Decode Only
    // ==========================================================================
    printf("Stage 1: WebSocket Frame Decode\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    // Warmup
    for (int i = 0; i < WARMUP; i++) {
        size_t offset, len;
        parse_ws_frame_header(ticker_frame.data(), ticker_frame.size(), &offset, &len);
    }

    auto t0 = std::chrono::high_resolution_clock::now();
    for (int i = 0; i < ITERATIONS; i++) {
        size_t offset, len;
        parse_ws_frame_header(ticker_frame.data(), ticker_frame.size(), &offset, &len);
    }
    auto t1 = std::chrono::high_resolution_clock::now();

    double ws_ns = std::chrono::duration<double, std::nano>(t1 - t0).count() / ITERATIONS;
    printf("  WebSocket frame decode:     %6.1f ns/msg\n", ws_ns);

    // ==========================================================================
    // STAGE 2: JSON Parse (simdjson)
    // ==========================================================================
    printf("\nStage 2: JSON Parse (simdjson)\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    // Extract payload from frame
    size_t payload_offset, payload_len;
    parse_ws_frame_header(ticker_frame.data(), ticker_frame.size(), &payload_offset, &payload_len);
    const char* json_payload = (const char*)(ticker_frame.data() + payload_offset);

    // Warmup
    for (int i = 0; i < WARMUP; i++) {
        padded_json.assign(json_payload, payload_len);
        auto doc = parser.iterate(padded_json);
        double bid = 0, ask = 0;
        std::string_view bid_str, ask_str;
        if (doc["b"].get_string().get(bid_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(bid_str, bid);
        }
        if (doc["a"].get_string().get(ask_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(ask_str, ask);
        }
    }

    t0 = std::chrono::high_resolution_clock::now();
    volatile double sink_bid = 0, sink_ask = 0;
    for (int i = 0; i < ITERATIONS; i++) {
        padded_json.assign(json_payload, payload_len);
        auto doc = parser.iterate(padded_json);
        double bid = 0, ask = 0;
        std::string_view bid_str, ask_str;
        if (doc["b"].get_string().get(bid_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(bid_str, bid);
        }
        if (doc["a"].get_string().get(ask_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(ask_str, ask);
        }
        sink_bid = bid;
        sink_ask = ask;
    }
    t1 = std::chrono::high_resolution_clock::now();

    double json_ns = std::chrono::duration<double, std::nano>(t1 - t0).count() / ITERATIONS;
    printf("  simdjson (with copy):       %6.1f ns/msg\n", json_ns);
    printf("  (parsed bid=%.2f, ask=%.2f)\n", (double)sink_bid, (double)sink_ask);

    // ==========================================================================
    // STAGE 2a-ZA: Zero-Allocation simdjson (reused pre-allocated buffer)
    // ==========================================================================
    printf("\nStage 2a-ZA: Zero-Allocation simdjson (reused buffer)\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    // Pre-allocate padded buffer (reused each message - no allocation per-message)
    // Note: simdjson on-demand modifies the buffer, so we must copy data each time
    // But we avoid the allocation overhead by reusing the same buffer
    std::string prepadded_json;
    prepadded_json.reserve(1024 + simdjson::SIMDJSON_PADDING);

    // Warmup
    for (int i = 0; i < WARMUP; i++) {
        // Copy into pre-allocated buffer (simdjson modifies during parse)
        prepadded_json.assign(json_payload, payload_len);
        auto doc = parser.iterate(prepadded_json.data(), payload_len, prepadded_json.capacity());
        double bid = 0, ask = 0;
        std::string_view bid_str, ask_str;
        if (doc["b"].get_string().get(bid_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(bid_str, bid);
        }
        if (doc["a"].get_string().get(ask_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(ask_str, ask);
        }
    }

    t0 = std::chrono::high_resolution_clock::now();
    for (int i = 0; i < ITERATIONS; i++) {
        // Zero-allocation: copy into pre-allocated buffer, parse in-place
        prepadded_json.assign(json_payload, payload_len);
        auto doc = parser.iterate(prepadded_json.data(), payload_len, prepadded_json.capacity());
        double bid = 0, ask = 0;
        std::string_view bid_str, ask_str;
        if (doc["b"].get_string().get(bid_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(bid_str, bid);
        }
        if (doc["a"].get_string().get(ask_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(ask_str, ask);
        }
        sink_bid = bid;
        sink_ask = ask;
    }
    t1 = std::chrono::high_resolution_clock::now();

    double json_zc_ns = std::chrono::duration<double, std::nano>(t1 - t0).count() / ITERATIONS;
    printf("  simdjson (zero-alloc):      %6.1f ns/msg ⚡\n", json_zc_ns);
    printf("  (parsed bid=%.2f, ask=%.2f)\n", (double)sink_bid, (double)sink_ask);
    printf("  Speedup vs std::string:     %.1fx faster\n", json_ns / json_zc_ns);

    // ==========================================================================
    // STAGE 2b: Ultra-Fast Direct Parser (No DOM)
    // ==========================================================================
    printf("\nStage 2b: Direct Pattern Parser (No DOM)\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    // Warmup
    for (int i = 0; i < WARMUP; i++) {
        double bid = 0, ask = 0;
        extract_bid_ask_fast(json_payload, payload_len, bid, ask);
    }

    t0 = std::chrono::high_resolution_clock::now();
    for (int i = 0; i < ITERATIONS; i++) {
        double bid = 0, ask = 0;
        extract_bid_ask_fast(json_payload, payload_len, bid, ask);
        sink_bid = bid;
        sink_ask = ask;
    }
    t1 = std::chrono::high_resolution_clock::now();

    double fast_json_ns = std::chrono::duration<double, std::nano>(t1 - t0).count() / ITERATIONS;
    printf("  Direct pattern extract:     %6.1f ns/msg\n", fast_json_ns);
    printf("  (parsed bid=%.2f, ask=%.2f)\n", (double)sink_bid, (double)sink_ask);
    printf("  Speedup vs simdjson:        %.1fx faster\n", json_ns / fast_json_ns);

    // ==========================================================================
    // STAGE 3: Engine Matrix Update + Triangle Scan
    // ==========================================================================
    printf("\nStage 3: Engine Matrix Update + Triangle Scan\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    // Create runtime with realistic size
    const char* instruments[] = {
        "BTC/USDT", "ETH/USDT", "BNB/USDT", "SOL/USDT", "XRP/USDT",
        "ETH/BTC", "BNB/BTC", "SOL/BTC", "XRP/BTC",
        "BNB/ETH", "SOL/ETH"
    };
    int n_instruments = sizeof(instruments) / sizeof(instruments[0]);

    runtime_ctx* ctx = runtime_create(instruments, n_instruments, "USDT");
    if (!ctx) {
        fprintf(stderr, "Failed to create runtime\n");
        return 1;
    }

    runtime_register_venue(ctx, 1);
    runtime_start(ctx);

    // Resolve pair indices for zero-string hot path
    resolved_pair_t btc_usdt, eth_usdt, eth_btc;
    runtime_resolve_pair(ctx, "BTC/USDT", &btc_usdt);
    runtime_resolve_pair(ctx, "ETH/USDT", &eth_usdt);
    runtime_resolve_pair(ctx, "ETH/BTC", &eth_btc);

    // Initialize prices using zero-string API
    runtime_push_tick_by_indices(ctx, btc_usdt.i0, btc_usdt.j0, 1, 98000.0, 98001.0, 0);
    runtime_push_tick_by_indices(ctx, eth_usdt.i0, eth_usdt.j0, 1, 3400.0, 3400.5, 0);
    runtime_push_tick_by_indices(ctx, eth_btc.i0, eth_btc.j0, 1, 0.0347, 0.03471, 0);

    result_t results[64];
    size_t n_results;

    // Warmup
    for (int i = 0; i < WARMUP; i++) {
        double bid = 98000.0 + (i % 100) * 0.01;
        double ask = bid + 1.0;
        runtime_push_tick_sync_by_indices(ctx, btc_usdt.i0, btc_usdt.j0, 1, bid, ask, 0, results, 64, &n_results);
    }

    t0 = std::chrono::high_resolution_clock::now();
    size_t total_results = 0;
    for (int i = 0; i < ITERATIONS; i++) {
        double bid = 98000.0 + (i % 100) * 0.01;
        double ask = bid + 1.0;
        runtime_push_tick_sync_by_indices(ctx, btc_usdt.i0, btc_usdt.j0, 1, bid, ask, 0, results, 64, &n_results);
        total_results += n_results;
    }
    t1 = std::chrono::high_resolution_clock::now();

    double engine_ns = std::chrono::duration<double, std::nano>(t1 - t0).count() / ITERATIONS;
    printf("  Matrix update + tri scan:   %6.1f ns/tick\n", engine_ns);
    printf("  (produced %zu results)\n", total_results);

    // ==========================================================================
    // STAGE 4: Pair Arb Scan [DISABLED - runtime_poll_pair_arb removed]
    // ==========================================================================
    // NOTE: runtime_poll_pair_arb was removed (replaced by pair_arb_verify_step).
    // Production uses event-driven T3 path with PairArbCache + SIMD depth verification.
    // To re-enable: initialize PairArbCache, PairArbDepthVerifier, and use pair_arb_verify_step().

    printf("\nStage 4: Pair Arb Scan [DISABLED]\n");
    printf("─────────────────────────────────────────────────────────────────\n");
    printf("  (Benchmark disabled - API changed to event-driven)\n");

    // Stub values for disabled benchmark (used in summary)
    double pair_ns = 0.0;

    pair_arb_cfg pair_cfg{};
    pair_cfg.min_spread_bps = 5.0;
    pair_cfg.max_age_ms = 1000.0;
    pair_cfg.quantity = 1.0;
    pair_cfg.fee_bps = 10.0;
    pair_cfg.max_skew_ms = 1000.0;

    pair_arb_result pair_results[64];
    (void)pair_cfg;  // Suppress unused warning
    (void)pair_results;  // Suppress unused warning

    // ==========================================================================
    // STAGE 5: Pair Arb Depth Verification
    // ==========================================================================
    printf("\nStage 5: Pair Arb Depth Verification\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    // Create realistic depth snapshots
    depth_snapshot_t* buy_depth = depth_snapshot_create(20);
    depth_snapshot_t* sell_depth = depth_snapshot_create(20);
    buy_depth->ready = 1;
    sell_depth->ready = 1;

    for (size_t i = 0; i < 20; i++) {
        buy_depth->asks[i] = {3000.0 + i * 0.5, 0.1 + i * 0.05};
        sell_depth->bids[i] = {3050.0 - i * 0.5, 0.1 + i * 0.05};
    }
    buy_depth->n_asks = 20;
    sell_depth->n_bids = 20;

    pair_arb_result test_result{};
    snprintf(test_result.pair, sizeof(test_result.pair), "ETH/USDT");
    test_result.quantity = 0.5;
    test_result.buy_fee_bps = 10.0;
    test_result.sell_fee_bps = 10.0;

    // Warmup
    for (int i = 0; i < WARMUP; i++) {
        test_result.depth_verified = 0;
        verify_pair_arb_depth(&test_result, buy_depth, sell_depth, 5.0, 0.5);
    }

    t0 = std::chrono::high_resolution_clock::now();
    int verified = 0;
    for (int i = 0; i < ITERATIONS; i++) {
        test_result.depth_verified = 0;
        if (verify_pair_arb_depth(&test_result, buy_depth, sell_depth, 5.0, 0.5) == 1) {
            verified++;
        }
    }
    t1 = std::chrono::high_resolution_clock::now();

    double depth_ns = std::chrono::duration<double, std::nano>(t1 - t0).count() / ITERATIONS;
    printf("  Depth verification:         %6.1f ns/call\n", depth_ns);
    printf("  (verified %d/%d)\n", verified, ITERATIONS);

    depth_snapshot_free(buy_depth);
    depth_snapshot_free(sell_depth);

    // ==========================================================================
    // STAGE 6: HMAC Signing (Order Authentication)
    // ==========================================================================
    printf("\nStage 6: HMAC Signing (Order Authentication)\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    // Initialize True IPAD/OPAD HMAC signer (fastest implementation)
    static const char TEST_API_SECRET[] = "your_binance_api_secret_here_32b";
    auth::TrueIpadOpadHmac hmac_signer(TEST_API_SECRET);
    hmac_signer.warmup();

    // Warmup
    for (int i = 0; i < WARMUP; i++) {
        auto sig = hmac_signer.sign_hex(SAMPLE_ORDER_PAYLOAD);
        (void)sig;
    }

    t0 = std::chrono::high_resolution_clock::now();
    volatile const char* sink_sig = nullptr;
    for (int i = 0; i < ITERATIONS; i++) {
        auto sig = hmac_signer.sign_hex(SAMPLE_ORDER_PAYLOAD);
        sink_sig = sig.data();
    }
    t1 = std::chrono::high_resolution_clock::now();
    (void)sink_sig;

    double hmac_ns = std::chrono::duration<double, std::nano>(t1 - t0).count() / ITERATIONS;
    printf("  HMAC-SHA256 (IPAD/OPAD):    %6.1f ns/sign\n", hmac_ns);
    printf("  (payload: %zu bytes)\n", strlen(SAMPLE_ORDER_PAYLOAD));

    // ==========================================================================
    // COMBINED: Full Local Path
    // ==========================================================================
    printf("\nStage 7: COMBINED - Full Local Path\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    // Warmup the combined path
    for (int i = 0; i < WARMUP; i++) {
        size_t offset, len;
        parse_ws_frame_header(ticker_frame.data(), ticker_frame.size(), &offset, &len);
        padded_json.assign((const char*)(ticker_frame.data() + offset), len);
        auto doc = parser.iterate(padded_json);
        double bid = 0, ask = 0;
        std::string_view bid_str, ask_str;
        if (doc["b"].get_string().get(bid_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(bid_str, bid);
        }
        if (doc["a"].get_string().get(ask_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(ask_str, ask);
        }
        runtime_push_tick_sync_by_indices(ctx, btc_usdt.i0, btc_usdt.j0, 1, bid, ask, 0, results, 64, &n_results);
    }

    // Simulate complete path with simdjson: WS decode → JSON parse → Engine update
    t0 = std::chrono::high_resolution_clock::now();
    for (int i = 0; i < ITERATIONS; i++) {
        size_t offset, len;
        parse_ws_frame_header(ticker_frame.data(), ticker_frame.size(), &offset, &len);
        padded_json.assign((const char*)(ticker_frame.data() + offset), len);
        auto doc = parser.iterate(padded_json);
        double bid = 0, ask = 0;
        std::string_view bid_str, ask_str;
        if (doc["b"].get_string().get(bid_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(bid_str, bid);
        }
        if (doc["a"].get_string().get(ask_str) == simdjson::SUCCESS) {
            fast_parse::parse_double(ask_str, ask);
        }
        runtime_push_tick_sync_by_indices(ctx, btc_usdt.i0, btc_usdt.j0, 1, bid, ask, 0, results, 64, &n_results);
    }
    t1 = std::chrono::high_resolution_clock::now();
    double combined_simdjson_ns = std::chrono::duration<double, std::nano>(t1 - t0).count() / ITERATIONS;

    // Warmup for fast path
    for (int i = 0; i < WARMUP; i++) {
        size_t offset, len;
        parse_ws_frame_header(ticker_frame.data(), ticker_frame.size(), &offset, &len);
        double bid = 0, ask = 0;
        extract_bid_ask_fast((const char*)(ticker_frame.data() + offset), len, bid, ask);
        runtime_push_tick_sync_by_indices(ctx, btc_usdt.i0, btc_usdt.j0, 1, bid, ask, 0, results, 64, &n_results);
    }

    // Simulate complete path with FAST parser: WS decode → Direct extract → Engine
    t0 = std::chrono::high_resolution_clock::now();
    for (int i = 0; i < ITERATIONS; i++) {
        size_t offset, len;
        parse_ws_frame_header(ticker_frame.data(), ticker_frame.size(), &offset, &len);
        double bid = 0, ask = 0;
        extract_bid_ask_fast((const char*)(ticker_frame.data() + offset), len, bid, ask);
        runtime_push_tick_sync_by_indices(ctx, btc_usdt.i0, btc_usdt.j0, 1, bid, ask, 0, results, 64, &n_results);
    }
    t1 = std::chrono::high_resolution_clock::now();
    double combined_fast_ns = std::chrono::duration<double, std::nano>(t1 - t0).count() / ITERATIONS;

    // ==========================================================================
    // STAGE 8: FULL T0→T4 PATH WITH PERCENTILES
    // ==========================================================================
    printf("\nStage 8: FULL T0→T4 PATH (with percentile statistics)\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    // Recreate depth snapshots for full path
    buy_depth = depth_snapshot_create(20);
    sell_depth = depth_snapshot_create(20);
    buy_depth->ready = 1;
    sell_depth->ready = 1;
    for (size_t i = 0; i < 20; i++) {
        buy_depth->asks[i] = {3000.0 + i * 0.5, 0.1 + i * 0.05};
        sell_depth->bids[i] = {3050.0 - i * 0.5, 0.1 + i * 0.05};
    }
    buy_depth->n_asks = 20;
    sell_depth->n_bids = 20;

    // Collect individual latencies for percentile calculation
    std::vector<uint64_t> full_path_latencies;
    full_path_latencies.reserve(ITERATIONS);

    // =========================================================================
    // COLD START TEST (first 100 iterations without warmup)
    // =========================================================================
    printf("\n  [Cold Start Test - First 100 iterations]\n");

    // Create fresh signer to simulate cold start
    auth::TrueIpadOpadHmac cold_signer(TEST_API_SECRET);
    // NO warmup!

    std::vector<uint64_t> cold_latencies;
    cold_latencies.reserve(100);

    for (int i = 0; i < 100; i++) {
        uint64_t start_cycles = tsc_cycles();

        // T0: WebSocket frame decode
        size_t offset, len;
        parse_ws_frame_header(ticker_frame.data(), ticker_frame.size(), &offset, &len);

        // T1: JSON parse
        double bid = 0, ask = 0;
        extract_bid_ask_fast((const char*)(ticker_frame.data() + offset), len, bid, ask);

        // T2: Engine evaluation
        runtime_push_tick_sync_by_indices(ctx, btc_usdt.i0, btc_usdt.j0, 1, bid, ask, 0, results, 64, &n_results);

        // T3: Sizing/balance check (pair arb + depth)
        // NOTE: runtime_poll_pair_arb removed - use pair_arb_verify_step in production
        // runtime_poll_pair_arb(ctx, &pair_cfg, pair_results, 64);
        test_result.depth_verified = 0;
        verify_pair_arb_depth(&test_result, buy_depth, sell_depth, 5.0, 0.5);

        // T4: Order payload build + HMAC sign
        auto sig = cold_signer.sign_hex(SAMPLE_ORDER_PAYLOAD);
        (void)sig;

        uint64_t end_cycles = tsc_cycles();
        cold_latencies.push_back(end_cycles - start_cycles);
    }

    auto cold_stats = calculate_percentiles(cold_latencies, ns_per_cycle);
    printf("    Cold p50: %7.1f ns | Cold p99: %7.1f ns | Cold max: %7.1f ns\n",
           cold_stats.p50_ns, cold_stats.p99_ns, cold_stats.max_ns);

    // =========================================================================
    // WARM PATH TEST (full iterations after warmup)
    // =========================================================================
    printf("\n  [Warm Path Test - %d iterations]\n", ITERATIONS);

    // Warmup the full path
    for (int i = 0; i < WARMUP; i++) {
        size_t offset, len;
        parse_ws_frame_header(ticker_frame.data(), ticker_frame.size(), &offset, &len);
        double bid = 0, ask = 0;
        extract_bid_ask_fast((const char*)(ticker_frame.data() + offset), len, bid, ask);
        runtime_push_tick_sync_by_indices(ctx, btc_usdt.i0, btc_usdt.j0, 1, bid, ask, 0, results, 64, &n_results);
        // runtime_poll_pair_arb(ctx, &pair_cfg, pair_results, 64);  // Removed
        test_result.depth_verified = 0;
        verify_pair_arb_depth(&test_result, buy_depth, sell_depth, 5.0, 0.5);
        auto sig = hmac_signer.sign_hex(SAMPLE_ORDER_PAYLOAD);
        (void)sig;
    }

    // Measure full path with TSC cycles for precise percentiles
    for (int i = 0; i < ITERATIONS; i++) {
        uint64_t start_cycles = tsc_cycles();

        // T0: WebSocket frame decode
        size_t offset, len;
        parse_ws_frame_header(ticker_frame.data(), ticker_frame.size(), &offset, &len);

        // T1: JSON parse
        double bid = 0, ask = 0;
        extract_bid_ask_fast((const char*)(ticker_frame.data() + offset), len, bid, ask);

        // T2: Engine evaluation
        runtime_push_tick_sync_by_indices(ctx, btc_usdt.i0, btc_usdt.j0, 1, bid, ask, 0, results, 64, &n_results);

        // T3: Sizing/balance check (pair arb + depth verification)
        // runtime_poll_pair_arb(ctx, &pair_cfg, pair_results, 64);  // Removed
        test_result.depth_verified = 0;
        verify_pair_arb_depth(&test_result, buy_depth, sell_depth, 5.0, 0.5);

        // T4: Order payload build + HMAC sign
        auto sig = hmac_signer.sign_hex(SAMPLE_ORDER_PAYLOAD);
        (void)sig;

        uint64_t end_cycles = tsc_cycles();
        full_path_latencies.push_back(end_cycles - start_cycles);
    }

    auto warm_stats = calculate_percentiles(full_path_latencies, ns_per_cycle);
    printf("    Warm avg: %7.1f ns | p50: %7.1f ns | p99: %7.1f ns\n",
           warm_stats.avg_ns, warm_stats.p50_ns, warm_stats.p99_ns);
    printf("    Warm min: %7.1f ns | max: %7.1f ns\n",
           warm_stats.min_ns, warm_stats.max_ns);

    depth_snapshot_free(buy_depth);
    depth_snapshot_free(sell_depth);

    // ==========================================================================
    // FINAL SUMMARY
    // ==========================================================================
    printf("\n");
    printf("╔════════════════════════════════════════════════════════════════════════╗\n");
    printf("║              END-TO-END LOCAL LATENCY SUMMARY (T0 → T4)                ║\n");
    printf("╠════════════════════════════════════════════════════════════════════════╣\n");
    printf("║  Stage                            │  Latency                           ║\n");
    printf("╠═══════════════════════════════════╪════════════════════════════════════╣\n");
    printf("║  T0: WebSocket frame decode       │  %7.1f ns                         ║\n", ws_ns);
    printf("║  T1: JSON parse (zero-alloc)      │  %7.1f ns                         ║\n", json_zc_ns);
    printf("║  T2: Engine matrix + tri scan     │  %7.1f ns                         ║\n", engine_ns);
    printf("║  T3: Pair arb + depth verify      │  %7.1f ns                         ║\n", pair_ns + depth_ns);
    printf("║  T4: HMAC-SHA256 signing          │  %7.1f ns                         ║\n", hmac_ns);
    printf("╠═══════════════════════════════════╪════════════════════════════════════╣\n");
    printf("║  TOTAL (T0→T4, warm path)         │  %7.1f ns                         ║\n",
           ws_ns + json_zc_ns + engine_ns + pair_ns + depth_ns + hmac_ns);
    printf("╠═══════════════════════════════════╪════════════════════════════════════╣\n");
    printf("║  Full Path Percentiles (warm):                                         ║\n");
    printf("║    avg: %7.1f ns  │  p50: %7.1f ns  │  p99: %7.1f ns              ║\n",
           warm_stats.avg_ns, warm_stats.p50_ns, warm_stats.p99_ns);
    printf("╠═══════════════════════════════════╪════════════════════════════════════╣\n");
    printf("║  Cold Start Comparison:                                                ║\n");
    printf("║    Cold p50: %7.1f ns  │  Warm p50: %7.1f ns                       ║\n",
           cold_stats.p50_ns, warm_stats.p50_ns);
    printf("║    Cold p99: %7.1f ns  │  Warm p99: %7.1f ns                       ║\n",
           cold_stats.p99_ns, warm_stats.p99_ns);
    printf("╠═══════════════════════════════════╧════════════════════════════════════╣\n");
    printf("║  Throughput: %.2f M msgs/sec                                          ║\n",
           1e9 / warm_stats.avg_ns / 1e6);
    printf("╚════════════════════════════════════════════════════════════════════════╝\n");

    // Dry-run readiness check
    printf("\n");
    printf("═══════════════════════════════════════════════════════════════════════════\n");
    if (warm_stats.p99_ns < 5000.0) {  // < 5 microseconds
        printf("✓ DRY-RUN READY: p99 = %.1f ns (< 5μs threshold)\n", warm_stats.p99_ns);
        printf("  Application processing path is optimized for low-latency trading.\n");
    } else if (warm_stats.p99_ns < 10000.0) {  // < 10 microseconds
        printf("⚠ ACCEPTABLE: p99 = %.1f ns (< 10μs but > 5μs)\n", warm_stats.p99_ns);
        printf("  Consider additional optimization for competitive latency.\n");
    } else {
        printf("✗ NEEDS OPTIMIZATION: p99 = %.1f ns (> 10μs)\n", warm_stats.p99_ns);
        printf("  Review hot path for optimization opportunities.\n");
    }
    printf("═══════════════════════════════════════════════════════════════════════════\n");

    printf("\nNote: Network latency (1-50ms) is NOT included.\n");
    printf("      Kernel TCP/IP stack (~1-10μs) is NOT included.\n");
    printf("      This measures pure application-level processing (T0→T4).\n");

    runtime_stop(ctx);
    runtime_destroy(ctx);

    return 0;
}
