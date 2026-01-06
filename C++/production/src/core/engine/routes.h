#pragma once
#include <stddef.h>

#ifdef __cplusplus
extern "C"
{
#endif

    typedef enum routes_kind_t
    {
        ROUTES_KIND_TRI = 1  // routes are (mid,end)
    } routes_kind_t;

    // Interleaved route pair for better cache locality
    typedef struct route_pair_t
    {
        int mid0;
        int end0;
    } route_pair_t;

    typedef struct routes_t
    {
        routes_kind_t kind;
        int n_routes;

        // TRI: interleaved mid/end pairs (better cache locality)
        route_pair_t *pairs;
    } routes_t;

    // --- memory + basic initializers ---
    void routes_free(routes_t *r);

    // Create TRI from mid/end row-major.
    // input_mid_end: length n_routes*2
    int routes_init_tri(routes_t *r, const int *input_mid_end, int n_routes, int one_based);

    // ------------------------------------------------------------
    // NEW: AUTOMATIC TRIANGLE BUILDER (USD-start only)
    // ------------------------------------------------------------
    int build_tri_routes(
        const char **pairs, // "EUR/USD", "USD/JPY", ...
        int n_pairs,
        const char **ccys, // unique currency list
        int n_ccy,
        int start_idx_0,  // 0-based index of USD
        int **out_mid_end // malloc'ed result: [mid, end, mid, end,...]
    );

#ifdef __cplusplus
}
#endif