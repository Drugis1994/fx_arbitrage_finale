#pragma once
/**
 * signing_utils.h - Shared ultra-fast signing helpers for exchange adapters
 *
 * Centralizes prehash building and HMAC signing to reduce duplicated code paths.
 * Uses thread-local scratch buffers with rare heap fallback for oversized payloads.
 */

#include <cstddef>
#include <cstring>
#include <string>
#include <string_view>

// Suppress OpenSSL 3.0 deprecation warnings for low-level SHA256/SHA512
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wdeprecated-declarations"
#include <openssl/sha.h>
#pragma GCC diagnostic pop

#include "hmac_ultra.h"
#include "hmac_sha512.h"
#include "parsing/fast_format.h"
#include "config/params.h"

namespace auth {

// =============================================================================
// Scratch buffer for building prehash strings (zero-alloc fast path)
// =============================================================================

class ScratchBuffer {
public:
    ScratchBuffer() { reset(); }

    void reset() {
        size_ = 0;
        if (!heap_.empty()) {
            data_ = heap_.data();
            cap_ = heap_.size();
        } else {
            data_ = inline_buf_;
            cap_ = kInlineCap;
        }
    }

    void append(std::string_view sv) { append_bytes(sv.data(), sv.size()); }

    void append_char(char c) {
        ensure(1);
        data_[size_++] = c;
    }

    void append_bytes(const void* data, size_t len) {
        ensure(len);
        std::memcpy(data_ + size_, data, len);
        size_ += len;
    }

    [[nodiscard]] std::string_view view() const { return {data_, size_}; }

private:
    static constexpr size_t kInlineCap = params::buffers::SIGN_SCRATCH_BUFFER;

    void ensure(size_t extra) {
        if (size_ + extra <= cap_) return;
        grow(size_ + extra);
    }

    void grow(size_t min_cap) {
        size_t new_cap = cap_ * 2;
        if (new_cap < min_cap) new_cap = min_cap;

        if (data_ == inline_buf_) {
            heap_.assign(inline_buf_, size_);
        }
        heap_.resize(new_cap);
        data_ = heap_.data();
        cap_ = new_cap;
    }

    char inline_buf_[kInlineCap];
    std::string heap_;
    char* data_{inline_buf_};
    size_t size_{0};
    size_t cap_{kInlineCap};
};

inline ScratchBuffer& scratch_buffer() {
    thread_local ScratchBuffer buf;
    buf.reset();
    return buf;
}

// =============================================================================
// HMAC-SHA256 / HMAC-SHA512 signing helpers
// =============================================================================

[[nodiscard]] inline std::string_view sign_okx(std::string_view secret,
                                               std::string_view timestamp,
                                               std::string_view method,
                                               std::string_view path,
                                               std::string_view body) {
    auto& buf = scratch_buffer();
    buf.append(timestamp);
    buf.append(method);
    buf.append(path);
    buf.append(body);
    return hmac_sha256_b64_ultra(secret, buf.view());
}

[[nodiscard]] inline std::string_view sign_kucoin(std::string_view secret,
                                                  uint64_t timestamp,
                                                  std::string_view method,
                                                  std::string_view path,
                                                  std::string_view body) {
    auto& buf = scratch_buffer();
    buf.append(fast_fmt::u64(timestamp));
    buf.append(method);
    buf.append(path);
    buf.append(body);
    return hmac_sha256_b64_ultra(secret, buf.view());
}

[[nodiscard]] inline std::string_view sign_bybit(std::string_view secret,
                                                 std::string_view api_key,
                                                 uint64_t recv_window,
                                                 uint64_t timestamp,
                                                 std::string_view params) {
    auto& buf = scratch_buffer();
    buf.append(fast_fmt::u64(timestamp));
    buf.append(api_key);
    buf.append(fast_fmt::u64(recv_window));
    buf.append(params);
    return hmac_sha256_hex_ultra(secret, buf.view());
}

[[nodiscard]] inline std::string_view sign_gateio(std::string_view secret,
                                                  std::string_view method,
                                                  std::string_view path,
                                                  std::string_view query,
                                                  std::string_view body,
                                                  std::string_view timestamp) {
    unsigned char body_hash[SHA512_DIGEST_LENGTH];
    SHA512(reinterpret_cast<const unsigned char*>(body.data()), body.size(), body_hash);
    auto body_hash_hex = fast_fmt::sha512_to_hex(body_hash);

    auto& buf = scratch_buffer();
    buf.append(method);
    buf.append_char('\n');
    buf.append(path);
    buf.append_char('\n');
    buf.append(query);
    buf.append_char('\n');
    buf.append(body_hash_hex);
    buf.append_char('\n');
    buf.append(timestamp);
    return hmac_sha512_hex_ultra(secret, buf.view());
}

[[nodiscard]] inline std::string_view sign_kraken(std::string_view secret_raw,
                                                  std::string_view uri,
                                                  std::string_view nonce,
                                                  std::string_view postdata) {
    unsigned char sha256_result[SHA256_DIGEST_LENGTH];
    SHA256_CTX ctx;
    SHA256_Init(&ctx);
    SHA256_Update(&ctx, nonce.data(), nonce.size());
    SHA256_Update(&ctx, postdata.data(), postdata.size());
    SHA256_Final(sha256_result, &ctx);

    auto& buf = scratch_buffer();
    buf.append(uri);
    buf.append_bytes(sha256_result, SHA256_DIGEST_LENGTH);
    return hmac_sha512_b64_ultra(secret_raw, buf.view());
}

} // namespace auth
