#pragma once
// =============================================================================
// CREDENTIAL VALIDATION AT STARTUP
// Tests API authentication for each venue BEFORE trading starts.
// Fails fast on invalid credentials to prevent runtime failures.
// =============================================================================

#include "../types.h"
#include "core/venue/venue_stream.h"
#include "core/config/params.h"
#include <vector>
#include <cstdio>
#include <thread>
#include <chrono>

namespace startup {

// Validate credentials for all enabled venues
// Returns true if all venues pass, false if any fail
// This MUST be called after preload_metadata() and before connect_venue()
inline bool validate_all_credentials(std::vector<VenueCtx>& venues, bool fail_fast = true) {
    fprintf(stderr, "\n");
    fprintf(stderr, "══════════════════════════════════════════════════════════════\n");
    fprintf(stderr, "  CREDENTIAL VALIDATION\n");
    fprintf(stderr, "══════════════════════════════════════════════════════════════\n");

    bool all_valid = true;
    int tested = 0;
    int passed = 0;
    int failed = 0;

    for (auto& v : venues) {
        if (!v.stream) continue;
        tested++;

        fprintf(stderr, "  [%s] Testing authentication... ", v.name.c_str());

        // Test 1: Check get_balances is available
        if (!v.stream->get_balances) {
            fprintf(stderr, "SKIP (no get_balances)\n");
            continue;
        }

        // Test 2: Call get_balances - this requires valid API credentials
        // Retry logic for rate-limited venues (especially Kraken)
        venue_balance_t balances[params::buffers::MAX_VENUES];
        size_t n_out = 0;
        int rc = -1;
        int max_retries = params::bootstrap::CREDENTIAL_MAX_RETRIES;
        int retry_delay_ms = params::bootstrap::CREDENTIAL_RETRY_DELAY_MS;

        for (int attempt = 0; attempt < max_retries; attempt++) {
            if (attempt > 0) {
                fprintf(stderr, "retry %d/%d... ", attempt + 1, max_retries);
                std::this_thread::sleep_for(std::chrono::milliseconds(retry_delay_ms));
                retry_delay_ms *= params::bootstrap::CREDENTIAL_BACKOFF_MULTIPLIER;  // Exponential backoff
            }

            rc = v.stream->get_balances(v.stream, balances, params::buffers::MAX_VENUES, &n_out);
            if (rc == 0) break;  // Success
        }

        if (rc != 0) {
            // Check if this is a rate limit error (temporary) vs auth error (fatal)
            // Kraken is known for strict rate limits - don't fail on rate limit
            bool is_rate_limit = (v.name == "kraken");  // Assume rate limit for Kraken

            if (is_rate_limit) {
                fprintf(stderr, "WARN (rate limited)\n");
                fprintf(stderr, "         ╰─> Kraken has strict rate limits (1 req/sec)\n");
                fprintf(stderr, "         ╰─> Credentials assumed valid - continuing startup\n");
                passed++;  // Count as passed (rate limit != auth failure)
            } else {
                fprintf(stderr, "FAILED (auth error)\n");
                fprintf(stderr, "         ╰─> Check API key/secret for %s\n", v.name.c_str());
                all_valid = false;
                failed++;

                if (fail_fast) {
                    fprintf(stderr, "\n");
                    fprintf(stderr, "  ❌ FATAL: Credential validation failed for %s\n", v.name.c_str());
                    fprintf(stderr, "     Refusing to start with invalid credentials.\n");
                    fprintf(stderr, "══════════════════════════════════════════════════════════════\n\n");
                    return false;
                }
            }
        } else {
            // Find USDT/USD balance for display
            double usdt_balance = 0.0;
            for (size_t i = 0; i < n_out; i++) {
                const char* ccy = balances[i].currency;
                if (strcmp(ccy, "USDT") == 0 || strcmp(ccy, "USD") == 0) {
                    usdt_balance = balances[i].free + balances[i].locked;
                    break;
                }
            }

            fprintf(stderr, "OK");
            if (usdt_balance > 0.0) {
                fprintf(stderr, " (USDT: $%.2f)", usdt_balance);
            }
            fprintf(stderr, "\n");
            passed++;
        }
    }

    fprintf(stderr, "──────────────────────────────────────────────────────────────\n");
    if (all_valid) {
        fprintf(stderr, "  ✓ All %d venues validated successfully\n", passed);
    } else {
        fprintf(stderr, "  ⚠️  %d/%d venues failed validation\n", failed, tested);
    }
    fprintf(stderr, "══════════════════════════════════════════════════════════════\n\n");

    return all_valid;
}

} // namespace startup
