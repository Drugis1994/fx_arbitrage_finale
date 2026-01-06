#include "engine/matrix.h"
#include "core/config/params.h"
#include <stdlib.h>
#include <string.h>

static void *aligned_malloc_cacheline(size_t bytes)
{
    void *p = NULL;
    // posix_memalign works well on macOS
    // Use cache-line alignment for matrix allocations
    constexpr size_t ALIGNMENT = params::tuning::CACHE_LINE;
    if (posix_memalign(&p, ALIGNMENT, bytes) != 0)
        return NULL;
    return p;
}

int matrix_init(matrix_t *m, int n)
{
    if (!m || n <= 1)
        return 0;
    m->n = n;

    size_t N = (size_t)n * (size_t)n;
    size_t bytes = N * sizeof(double);

    m->BID = (double *)aligned_malloc_cacheline(bytes);
    m->ASK = (double *)aligned_malloc_cacheline(bytes);
    if (!m->BID || !m->ASK)
    {
        matrix_free(m);
        return 0;
    }

    memset(m->BID, 0, bytes);
    memset(m->ASK, 0, bytes);
    return 1;
}

void matrix_free(matrix_t *m)
{
    if (!m)
        return;
    free(m->BID);
    m->BID = NULL;
    free(m->ASK);
    m->ASK = NULL;
    m->n = 0;
}
