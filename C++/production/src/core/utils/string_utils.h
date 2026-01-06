#pragma once
/**
 * string_utils.h - Common String Utilities
 *
 * Consolidates common string functions used by config parsing.
 */

#include <string>
#include <string_view>

namespace string_utils {

/**
 * Trim whitespace from both ends of a string.
 */
[[nodiscard]] inline std::string trim(const std::string& s) {
    size_t start = s.find_first_not_of(" \t\r\n");
    if (start == std::string::npos) return "";
    size_t end = s.find_last_not_of(" \t\r\n");
    return s.substr(start, end - start + 1);
}

/**
 * Strip surrounding quotes (single or double) from a string.
 */
[[nodiscard]] inline std::string strip_quotes(const std::string& s) {
    if (s.size() >= 2) {
        char a = s.front();
        char b = s.back();
        if ((a == '"' && b == '"') || (a == '\'' && b == '\''))
            return s.substr(1, s.size() - 2);
    }
    return s;
}

/**
 * Parse KEY=VALUE assignment line with quote and comment handling.
 * Handles 'export KEY=VALUE' prefix.
 * Returns true if valid assignment parsed.
 */
[[nodiscard]] inline bool parse_env_assignment(const std::string& line, 
                                                std::string& key, 
                                                std::string& value) {
    std::string work = trim(line);
    if (work.empty() || work[0] == '#')
        return false;
    if (work.rfind("export ", 0) == 0)
        work = trim(work.substr(7));

    // Find comment outside quotes
    bool in_single = false;
    bool in_double = false;
    size_t comment_pos = std::string::npos;
    for (size_t i = 0; i < work.size(); ++i) {
        char c = work[i];
        if (c == '\'' && !in_double)
            in_single = !in_single;
        else if (c == '"' && !in_single)
            in_double = !in_double;
        if (!in_single && !in_double && c == '#') {
            comment_pos = i;
            break;
        }
    }
    if (comment_pos != std::string::npos)
        work = trim(work.substr(0, comment_pos));
    if (work.empty())
        return false;

    size_t eq = work.find('=');
    if (eq == std::string::npos)
        return false;

    key = trim(work.substr(0, eq));
    value = trim(work.substr(eq + 1));
    if (key.empty())
        return false;
    value = strip_quotes(value);
    return true;
}

}  // namespace string_utils
