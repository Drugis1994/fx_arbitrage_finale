#include "http/http_client.h"
#include "core/config/params.h"

#include <curl/curl.h>
#include <string>
#include <vector>

namespace
{
    // ==========================================================================
    // Thread-Local CURL Handle Pool (HFT Optimization)
    // ==========================================================================
    // Reusing CURL handles keeps TCP connections alive and avoids:
    // - DNS resolution per request
    // - TCP handshake (~1 RTT)
    // - TLS handshake (~2 RTT)
    // Net savings: 50-150ms per request on cold connections
    //
    // CURL internally manages connection caching per easy handle.
    // By keeping the handle alive, we benefit from HTTP keep-alive.
    // ==========================================================================

    struct ThreadLocalCurl {
        CURL *handle{nullptr};

        ThreadLocalCurl() {
            handle = curl_easy_init();
        }

        ~ThreadLocalCurl() {
            if (handle) {
                curl_easy_cleanup(handle);
            }
        }

        // Non-copyable
        ThreadLocalCurl(const ThreadLocalCurl&) = delete;
        ThreadLocalCurl& operator=(const ThreadLocalCurl&) = delete;
    };

    static CURL* get_thread_curl() {
        thread_local ThreadLocalCurl tl_curl;
        return tl_curl.handle;
    }

    size_t write_cb(char *ptr, size_t size, size_t nmemb, void *userdata)
    {
        std::string *buf = static_cast<std::string *>(userdata);
        buf->append(ptr, size * nmemb);
        return size * nmemb;
    }

    int do_request(const std::string &url, const std::vector<std::string> &headers, const std::string *payload, HttpResponse &resp, const char *method, const HttpOptions &opt)
    {
        // Use thread-local handle for connection reuse
        CURL *curl = get_thread_curl();
        if (!curl)
            return -1;

        // Reset handle state (keeps connection cache intact)
        curl_easy_reset(curl);

        struct curl_slist *hdrs = NULL;
        for (const auto &h : headers)
            hdrs = curl_slist_append(hdrs, h.c_str());

        resp = HttpResponse();
        curl_easy_setopt(curl, CURLOPT_URL, url.c_str());
        curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_cb);
        curl_easy_setopt(curl, CURLOPT_WRITEDATA, &resp.body);
        curl_easy_setopt(curl, CURLOPT_FOLLOWLOCATION, 1L);
        curl_easy_setopt(curl, CURLOPT_HTTPHEADER, hdrs);
        curl_easy_setopt(curl, CURLOPT_CUSTOMREQUEST, method);
        // Timeouts and connection hygiene
        curl_easy_setopt(curl, CURLOPT_CONNECTTIMEOUT_MS, opt.connect_timeout_ms);
        curl_easy_setopt(curl, CURLOPT_TIMEOUT_MS, opt.request_timeout_ms);
        curl_easy_setopt(curl, CURLOPT_TCP_KEEPALIVE, 1L);
        curl_easy_setopt(curl, CURLOPT_TCP_KEEPIDLE, static_cast<long>(params::network::TCP_KEEPIDLE_SEC));
        curl_easy_setopt(curl, CURLOPT_TCP_KEEPINTVL, static_cast<long>(params::network::TCP_KEEPINTVL_SEC));
        curl_easy_setopt(curl, CURLOPT_ACCEPT_ENCODING, "gzip,deflate");
        curl_easy_setopt(curl, CURLOPT_NOSIGNAL, 1L);
        // Low-latency optimizations
        curl_easy_setopt(curl, CURLOPT_TCP_NODELAY, 1L);           // Disable Nagle's algorithm
        // HTTP version: HTTP/2 by default, HTTP/1.1 for Coinbase CDP compatibility
        if (opt.force_http11) {
            curl_easy_setopt(curl, CURLOPT_HTTP_VERSION, CURL_HTTP_VERSION_1_1);
        } else {
            curl_easy_setopt(curl, CURLOPT_HTTP_VERSION, CURL_HTTP_VERSION_2_0);
        }
        curl_easy_setopt(curl, CURLOPT_SSL_VERIFYPEER, opt.verify_tls ? 1L : 0L);
        curl_easy_setopt(curl, CURLOPT_SSL_VERIFYHOST, opt.verify_tls ? 2L : 0L);
        curl_easy_setopt(curl, CURLOPT_USERAGENT, "arb-bot/1.0");
        if (opt.verbose)
            curl_easy_setopt(curl, CURLOPT_VERBOSE, 1L);
        if (payload)
        {
            curl_easy_setopt(curl, CURLOPT_POSTFIELDS, payload->c_str());
            curl_easy_setopt(curl, CURLOPT_POSTFIELDSIZE, (long)payload->size());
        }

        CURLcode res = curl_easy_perform(curl);
        curl_slist_free_all(hdrs);  // Always free headers

        if (res != CURLE_OK)
        {
            // Log curl error for debugging
            fprintf(stderr, "[HTTP] curl error: %s (code=%d) url=%s\n",
                    curl_easy_strerror(res), (int)res, url.c_str());
            // Don't cleanup curl handle - it's thread-local and will be reused
            return (int)res;
        }
        curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &resp.status);
        if (resp.body.empty()) return -1;
        // Don't cleanup curl handle - connection stays in cache for reuse
        return 0;
    }
}

int http_get(const std::string &url, const std::vector<std::string> &headers, HttpResponse &resp, const HttpOptions &opt)
{
    return do_request(url, headers, nullptr, resp, "GET", opt);
}

int http_post(const std::string &url, const std::vector<std::string> &headers, const std::string &payload, HttpResponse &resp, const HttpOptions &opt)
{
    return do_request(url, headers, &payload, resp, "POST", opt);
}

int http_put(const std::string &url, const std::vector<std::string> &headers, const std::string &payload, HttpResponse &resp, const HttpOptions &opt)
{
    return do_request(url, headers, &payload, resp, "PUT", opt);
}

int http_delete(const std::string &url, const std::vector<std::string> &headers, HttpResponse &resp, const HttpOptions &opt)
{
    return do_request(url, headers, nullptr, resp, "DELETE", opt);
}
