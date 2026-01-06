#include "config/config_dotenv.h"

#include <cstdlib>
#include <fstream>
#include <string>

namespace dotenv {

// =============================================================================
// State
// =============================================================================

static bool g_loaded = false;
static std::string g_path;

// =============================================================================
// String Helpers
// =============================================================================

static std::string trim(const std::string& s) {
    size_t start = s.find_first_not_of(" \t\r\n");
    if (start == std::string::npos)
        return "";
    size_t end = s.find_last_not_of(" \t\r\n");
    return s.substr(start, end - start + 1);
}

static std::string strip_quotes(const std::string& s) {
    if (s.size() >= 2) {
        char a = s.front();
        char b = s.back();
        if ((a == '"' && b == '"') || (a == '\'' && b == '\''))
            return s.substr(1, s.size() - 2);
    }
    return s;
}

// =============================================================================
// Parsing
// =============================================================================

static bool parse_assignment(const std::string& line, std::string& key, std::string& value) {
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

static bool has_unclosed_quote(const std::string& line) {
    std::string work = trim(line);
    if (work.rfind("export ", 0) == 0)
        work = trim(work.substr(7));

    size_t eq = work.find('=');
    if (eq == std::string::npos)
        return false;

    std::string val = work.substr(eq + 1);
    if (val.empty() || val[0] != '"')
        return false;

    // Count unescaped quotes
    int quote_count = 0;
    for (size_t i = 0; i < val.size(); ++i) {
        if (val[i] == '"' && (i == 0 || val[i - 1] != '\\'))
            ++quote_count;
    }
    return (quote_count % 2) != 0;
}

// =============================================================================
// Public API
// =============================================================================

bool load_file(const std::filesystem::path& path) {
    std::ifstream f(path);
    if (!f.is_open())
        return false;

    if (!g_loaded) {
        g_loaded = true;
        g_path = path.string();
    }

    std::string line;
    std::string accumulated;
    bool in_multiline = false;

    while (std::getline(f, line)) {
        if (in_multiline) {
            accumulated += "\n" + line;
            std::string trimmed = trim(line);
            if (!trimmed.empty() && trimmed.back() == '"') {
                in_multiline = false;
                std::string key, value;
                if (parse_assignment(accumulated, key, value))
                    setenv(key.c_str(), value.c_str(), 1);
                accumulated.clear();
            }
            continue;
        }

        if (has_unclosed_quote(line)) {
            in_multiline = true;
            accumulated = line;
            continue;
        }

        std::string key, value;
        if (parse_assignment(line, key, value))
            setenv(key.c_str(), value.c_str(), 1);
    }
    return true;
}

bool load() {
    const char* disable = getenv("DOTENV_DISABLE");
    if (disable && *disable)
        return false;

    return load_file(".env");
}

void load_near_config(const char* config_path) {
    const char* disable = getenv("DOTENV_DISABLE");
    if (disable && *disable)
        return;
    if (g_loaded || !config_path || !*config_path)
        return;

    std::error_code ec;
    std::filesystem::path cfg_path = std::filesystem::weakly_canonical(config_path, ec);
    if (ec || cfg_path.empty())
        cfg_path = std::filesystem::absolute(config_path, ec);

    std::filesystem::path dir = cfg_path.has_parent_path()
        ? cfg_path.parent_path()
        : std::filesystem::current_path();

    std::filesystem::path cur = dir;
    while (!cur.empty()) {
        if (load_file(cur / ".env"))
            return;
        std::filesystem::path parent = cur.parent_path();
        if (parent == cur)
            break;
        cur = parent;
    }
}

bool is_loaded() {
    return g_loaded;
}

const std::string& loaded_path() {
    return g_path;
}

} // namespace dotenv
