#pragma once
/**
 * Logging Utilities
 *
 * Shared helpers for CSV logging (order journal, trade log, etc.)
 */

#include <cstddef>
#include <cstdio>
#include <cstring>
#include <cerrno>
#include <filesystem>

namespace logging {

/**
 * Open a log file for appending, creating parent directories if needed.
 *
 * @param path          Path to the log file
 * @param component     Component name for error messages (e.g., "order_journal")
 * @param needs_header  Output: set to true if file is new/empty and needs header
 * @return              File pointer, or nullptr on failure
 */
inline FILE* open_log_file(const char* path, const char* component, bool& needs_header) noexcept {
    needs_header = false;

    std::filesystem::path p(path);
    if (p.has_parent_path()) {
        std::error_code ec;
        std::filesystem::create_directories(p.parent_path(), ec);
    }

    FILE* f = fopen(path, "a");
    if (!f) {
        fprintf(stderr, "%s: ERROR failed to open '%s': %s\n", component, path, strerror(errno));
        return nullptr;
    }

    {
        std::error_code ec;
        if (!std::filesystem::exists(p, ec) || std::filesystem::file_size(p, ec) == 0)
            needs_header = true;
    }

    return f;
}

/**
 * Sanitize a string for CSV output.
 * Replaces commas, newlines, and carriage returns with spaces.
 *
 * @param out     Output buffer
 * @param out_sz  Size of output buffer
 * @param in      Input string (may be null)
 */
inline void sanitize_for_csv(char* out, size_t out_sz, const char* in) noexcept {
    if (!out || out_sz == 0) return;
    if (!in) {
        out[0] = '\0';
        return;
    }
    size_t w = 0;
    for (size_t r = 0; in[r] && w + 1 < out_sz; ++r) {
        char c = in[r];
        if (c == ',' || c == '\n' || c == '\r')
            c = ' ';
        out[w++] = c;
    }
    out[w] = '\0';
}

} // namespace logging
