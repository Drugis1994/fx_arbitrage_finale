#include "engine/routes.h"
#include "core/config/params.h"
#include <cstdlib>
#include <cstring>
#include <cstdio>

// Helper: round up size to multiple of alignment
static inline size_t align_up(size_t size, size_t align) {
    return (size + align - 1) & ~(align - 1);
}

// ======================================================================
//  FREE ROUTES STRUCT
// ======================================================================
void routes_free(routes_t *r)
{
    if (!r)
        return;

    if (r->pairs)
    {
        free(r->pairs);
        r->pairs = NULL;
    }

    r->n_routes = 0;
    r->kind = static_cast<routes_kind_t>(0);
}

// ======================================================================
//  INITIALIZE TRI ROUTES
// ======================================================================
int routes_init_tri(routes_t *r, const int *input_mid_end, int n_routes, int one_based)
{
    if (!r || !input_mid_end || n_routes <= 0)
        return 0;

    memset(r, 0, sizeof(*r));
    r->kind = ROUTES_KIND_TRI;
    r->n_routes = n_routes;

    // Single interleaved allocation for better cache locality (cache-line aligned)
    constexpr size_t ALIGN = params::tuning::CACHE_LINE;
    size_t alloc_size = align_up((size_t)n_routes * sizeof(route_pair_t), ALIGN);
    r->pairs = static_cast<route_pair_t *>(std::aligned_alloc(ALIGN, alloc_size));

    if (!r->pairs)
    {
        routes_free(r);
        return 0;
    }

    for (int k = 0; k < n_routes; ++k)
    {
        int mid = input_mid_end[2 * k + 0];
        int end = input_mid_end[2 * k + 1];

        if (one_based)
        {
            mid--;
            end--;
        }

        r->pairs[k].mid0 = mid;
        r->pairs[k].end0 = end;
    }

    return 1;
}

// ======================================================================
//  AUTOMATIC TRIANGLE ROUTE BUILDER  (NEW FUNCTION YOU ADDED)
// ======================================================================
int build_tri_routes(
    const char **pairs,
    int n_pairs,
    const char **ccys,
    int n_ccy,
    int start_idx_0,
    int **out_mid_end)
{
    if (!pairs || !ccys || !out_mid_end)
        return -1;
    if (n_pairs <= 0 || n_ccy <= 1)
        return -1;

    int *has_edge = static_cast<int *>(std::calloc(static_cast<size_t>(n_ccy) * static_cast<size_t>(n_ccy), sizeof(int)));
    if (!has_edge)
        return -1;

    // Build adjacency matrix
    for (int p = 0; p < n_pairs; p++)
    {

        const char *s = pairs[p];
        const char *slash = strchr(s, '/');
        if (!slash)
            continue;

        char A[params::buffers::CURRENCY_SYMBOL_SIZE], B[params::buffers::CURRENCY_SYMBOL_SIZE];
        int lenA = slash - s;
        int lenB = strlen(s) - lenA - 1;

        if (lenA <= 0 || lenA >= (int)params::buffers::CURRENCY_SYMBOL_SIZE || lenB <= 0 || lenB >= (int)params::buffers::CURRENCY_SYMBOL_SIZE)
            continue;

        memcpy(A, s, lenA);
        A[lenA] = '\0';
        memcpy(B, slash + 1, lenB);
        B[lenB] = '\0';

        int iA = -1, iB = -1;

        for (int k = 0; k < n_ccy; k++)
        {
            if (strcmp(ccys[k], A) == 0)
                iA = k;
            if (strcmp(ccys[k], B) == 0)
                iB = k;
            // Early exit when both found (avoids full scan for n > 50)
            if (iA >= 0 && iB >= 0) [[unlikely]] break;
        }

        if (iA >= 0 && iB >= 0) [[likely]]
        {
            // Mark both directions as reachable; runtime normalization pushes both legs
            has_edge[iA * n_ccy + iB] = 1;
            has_edge[iB * n_ccy + iA] = 1;
        }
    }

    // Count valid routes
    int count = 0;

    for (int mid = 0; mid < n_ccy; mid++)
    {

        if (mid == start_idx_0) [[unlikely]]
            continue;

        if (!has_edge[start_idx_0 * n_ccy + mid]) [[unlikely]]
            continue;

        for (int end = 0; end < n_ccy; end++)
        {

            if (end == start_idx_0 || end == mid) [[unlikely]]
                continue;

            if (has_edge[mid * n_ccy + end] &&
                has_edge[end * n_ccy + start_idx_0])
            {

                count++;
            }
        }
    }

    if (count == 0)
    {
        free(has_edge);
        *out_mid_end = NULL;
        return 0;
    }

    // Cache-line aligned for cache efficiency
    constexpr size_t ALIGN = params::tuning::CACHE_LINE;
    size_t out_size = align_up(sizeof(int) * count * 2, ALIGN);
    int *out = static_cast<int *>(std::aligned_alloc(ALIGN, out_size));
    if (!out)
    {
        free(has_edge);
        return -1;
    }

    // Fill results
    int idx = 0;
    for (int mid = 0; mid < n_ccy; mid++)
    {

        if (mid == start_idx_0) [[unlikely]]
            continue;
        if (!has_edge[start_idx_0 * n_ccy + mid]) [[unlikely]]
            continue;

        for (int end = 0; end < n_ccy; end++)
        {

            if (end == start_idx_0 || end == mid) [[unlikely]]
                continue;

            if (has_edge[mid * n_ccy + end] &&
                has_edge[end * n_ccy + start_idx_0]) [[likely]]
            {

                out[idx++] = mid;
                out[idx++] = end;
            }
        }
    }

    free(has_edge);
    *out_mid_end = out;
    return count;
}
