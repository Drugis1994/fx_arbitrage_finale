#pragma once

#include <initializer_list>
#include <string>
#include <string_view>

namespace order_payload_log {
bool enabled();
void log(const char* venue, const char* channel, std::string_view payload, const char* note = nullptr);
std::string redact_json_fields(std::string_view json, std::initializer_list<const char*> keys);
std::string redact_query_params(std::string_view query, std::initializer_list<const char*> keys);
}  // namespace order_payload_log
