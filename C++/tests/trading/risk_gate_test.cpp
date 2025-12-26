// =============================================================================
// RISK GATE TESTS
// Validates daily loss gate and min_notional checks
// =============================================================================

#include <cstdio>
#include <cstring>
#include "risk/risk_controller.h"

static int tests_passed = 0;
static int tests_failed = 0;

#define TEST_PASS(name) do { printf("  [PASS] %s\n", name); tests_passed++; } while (0)
#define TEST_FAIL(name, reason) do { printf("  [FAIL] %s: %s\n", name, reason); tests_failed++; } while (0)

static bool test_daily_loss_gate() {
    printf("\n─────────────────────────────────────────────────────────────────\n");
    printf("TEST 1: Daily loss gate\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    RiskConfig cfg = {};
    cfg.daily_loss_limit = -100.0;  // stop trading after -$100
    cfg.throttle_ns = 0;

    risk_kill_switch_reset();
    risk_ctx* ctx = risk_ctx_create(&cfg);
    if (!ctx) {
        TEST_FAIL("daily_loss_gate", "risk_ctx_create failed");
        return false;
    }

    // Simulate realized loss
    risk_ctx_order_sent(ctx);
    risk_ctx_order_done(ctx, -150.0);

    arb_error_info_t info = {};
    arb_error_t err = risk_ctx_pre_execute_check(ctx, 0, 0, 0, &info);

    if (err == ARB_ERR_KILL_SWITCH && risk_kill_switch_active()) {
        TEST_PASS("daily_loss_gate");
    } else {
        TEST_FAIL("daily_loss_gate", "expected daily loss block");
    }

    risk_ctx_destroy(ctx);
    return err == ARB_ERR_KILL_SWITCH && risk_kill_switch_active();
}

static bool test_min_notional_check() {
    printf("\n─────────────────────────────────────────────────────────────────\n");
    printf("TEST 2: Min notional check\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    RiskConfig cfg = {};
    risk_ctx* ctx = risk_ctx_create(&cfg);
    if (!ctx) {
        TEST_FAIL("min_notional_check", "risk_ctx_create failed");
        return false;
    }

    symbol_limits_t lim = {};
    lim.min_notional = 10.0;
    risk_ctx_set_symbol_limits(ctx, "BTC/USDT", &lim);

    bool ok_low = risk_ctx_check_min_notional(ctx, "BTC/USDT", 0.1, 50.0);   // notional=5
    bool ok_high = risk_ctx_check_min_notional(ctx, "BTC/USDT", 0.1, 200.0); // notional=20

    if (!ok_low && ok_high) {
        TEST_PASS("min_notional_check");
    } else {
        TEST_FAIL("min_notional_check", "min_notional logic incorrect");
    }

    risk_ctx_destroy(ctx);
    return !ok_low && ok_high;
}

static bool test_kill_switch_manual() {
    printf("\n─────────────────────────────────────────────────────────────────\n");
    printf("TEST 3: Kill switch manual trigger\n");
    printf("─────────────────────────────────────────────────────────────────\n");

    risk_kill_switch_reset();
    risk_kill_switch_trigger("manual_test");

    if (risk_kill_switch_active() && strcmp(risk_kill_switch_reason(), "manual_test") == 0) {
        TEST_PASS("kill_switch_manual");
        return true;
    }
    TEST_FAIL("kill_switch_manual", "kill switch not active or reason mismatch");
    return false;
}

int main() {
    printf("========================================\n");
    printf("  RISK GATE TEST SUITE\n");
    printf("========================================\n");

    test_daily_loss_gate();
    test_min_notional_check();
    test_kill_switch_manual();

    printf("\n========================================\n");
    printf("  RESULTS: %d passed, %d failed\n", tests_passed, tests_failed);
    printf("========================================\n");

    return tests_failed > 0 ? 1 : 0;
}
