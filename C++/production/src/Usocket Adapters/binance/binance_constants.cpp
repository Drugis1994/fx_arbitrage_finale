#include "binance_constants.h"

#include <algorithm>
#include <cctype>

namespace adapter {
namespace binance {

namespace {

std::string to_lower_ascii(std::string_view in) {
    std::string out;
    out.reserve(in.size());
    for (unsigned char c : in) {
        out.push_back(static_cast<char>(std::tolower(c)));
    }
    return out;
}

std::string make_stream(std::string_view symbol, std::string_view suffix) {
    std::string stream = to_lower_ascii(symbol);
    stream.append(suffix.data(), suffix.size());
    return stream;
}

} // namespace

std::string build_ws_stream_url(std::string_view base_url) {
    std::string url(base_url);
    size_t scheme_pos = url.find("://");
    size_t path_pos = (scheme_pos == std::string::npos) ? std::string::npos
                                                        : url.find('/', scheme_pos + 3);
    bool has_path = (path_pos != std::string::npos && (path_pos + 1) < url.size());
    if (!has_path) {
        if (!url.empty() && url.back() != '/') url += '/';
        url += "ws";
    }
    return url;
}

std::string build_ws_api_url(bool use_sbe, uint32_t schema_id, uint32_t schema_version, bool use_alt) {
    std::string url = use_alt ? kWsApiBaseUrlAlt : kWsApiBaseUrl;
    if (!use_sbe) return url;

    url += "?responseFormat=sbe";
    if (schema_id > 0 && schema_version > 0) {
        url += "&sbeSchemaId=";
        url += std::to_string(schema_id);
        url += "&sbeSchemaVersion=";
        url += std::to_string(schema_version);
    }
    return url;
}

std::string make_stream_depth(std::string_view symbol) {
    return make_stream(symbol, kStreamDepth);
}

std::string make_stream_trade(std::string_view symbol) {
    return make_stream(symbol, kStreamTrade);
}

std::string make_stream_best_bid_ask(std::string_view symbol) {
    return make_stream(symbol, kStreamBestBidAsk);
}

std::string make_stream_depth20(std::string_view symbol) {
    return make_stream(symbol, kStreamDepth20);
}

} // namespace binance
} // namespace adapter
