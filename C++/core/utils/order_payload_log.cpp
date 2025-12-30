#include "utils/order_payload_log.h"

#include <atomic>
#include <cstdio>
#include <cstring>
#include <filesystem>
#include <mutex>
#include <string>

#include "utils/timer.h"
#include "logging/logging_utils.h"

namespace order_payload_log {
namespace {
std::atomic<bool> g_checked{false};
std::atomic<bool> g_enabled{false};
std::mutex g_mtx;
FILE* g_file = nullptr;
std::string g_path;

bool env_truthy(const char* v) {
    if (!v || !*v) return false;
    return !(v[0] == '0' && v[1] == '\0');
}

void sanitize_tsv_field(std::string& s) {
    for (char& c : s) {
        if (c == '\n' || c == '\r' || c == '\t')
            c = ' ';
    }
}

bool ensure_file_open() {
    if (g_file) return true;
    const char* env_path = getenv("ORDER_PAYLOAD_LOG_PATH");
    g_path = env_path && *env_path ? env_path : "data/order_payloads.log";

    // DRY: Use logging::open_log_file from logging_utils.h
    bool need_header = false;
    g_file = logging::open_log_file(g_path.c_str(), "order_payload_log", need_header);
    if (!g_file) return false;

    if (need_header) {
        fprintf(g_file, "ts_epoch_ms\tvenue\tchannel\tpayload\tnote\n");
        fflush(g_file);
    }
    return true;
}
}  // namespace

bool enabled() {
    if (!g_checked.load(std::memory_order_acquire)) {
        const char* env = getenv("ORDER_PAYLOAD_DEBUG");
        bool on = env_truthy(env);
        g_enabled.store(on, std::memory_order_release);
        g_checked.store(true, std::memory_order_release);
    }
    return g_enabled.load(std::memory_order_relaxed);
}

void log(const char* venue, const char* channel, std::string_view payload, const char* note) {
    if (!enabled()) return;
    if (!venue) venue = "";
    if (!channel) channel = "";
    if (!note) note = "";

    std::string payload_copy(payload);
    std::string note_copy(note);
    sanitize_tsv_field(payload_copy);
    sanitize_tsv_field(note_copy);

    std::lock_guard<std::mutex> lock(g_mtx);
    if (!ensure_file_open())
        return;
    fprintf(g_file, "%llu\t%s\t%s\t%s\t%s\n",
            (unsigned long long)timer::wall_ms(),
            venue,
            channel,
            payload_copy.c_str(),
            note_copy.c_str());
    fflush(g_file);
}

std::string redact_json_fields(std::string_view json, std::initializer_list<const char*> keys) {
    std::string out(json);
    for (const char* key : keys) {
        if (!key || !*key) continue;
        std::string pattern = "\"";
        pattern += key;
        pattern += "\"";
        size_t pos = 0;
        while ((pos = out.find(pattern, pos)) != std::string::npos) {
            size_t colon = out.find(':', pos + pattern.size());
            if (colon == std::string::npos) break;
            size_t start = colon + 1;
            while (start < out.size() && (out[start] == ' ' || out[start] == '\t')) start++;
            if (start >= out.size()) break;
            if (out[start] == '"') {
                size_t end = start + 1;
                while (end < out.size()) {
                    if (out[end] == '\\') {
                        end += 2;
                        continue;
                    }
                    if (out[end] == '"') break;
                    end++;
                }
                if (end >= out.size()) break;
                out.replace(start + 1, end - (start + 1), "***");
                pos = end + 1;
            } else {
                size_t end = start;
                while (end < out.size() && out[end] != ',' && out[end] != '}') end++;
                out.replace(start, end - start, "\"***\"");
                pos = end;
            }
        }
    }
    return out;
}

std::string redact_query_params(std::string_view query, std::initializer_list<const char*> keys) {
    std::string out(query);
    for (const char* key : keys) {
        if (!key || !*key) continue;
        std::string pattern = key;
        pattern += '=';
        size_t pos = 0;
        while ((pos = out.find(pattern, pos)) != std::string::npos) {
            size_t start = pos + pattern.size();
            size_t end = out.find('&', start);
            if (end == std::string::npos) end = out.size();
            out.replace(start, end - start, "***");
            pos = end;
        }
    }
    return out;
}
}  // namespace order_payload_log
