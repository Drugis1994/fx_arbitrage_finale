#pragma once
#include <cstdarg>
#include <cstdio>
#include <chrono>
#include <atomic>
#include "async_logger.h"

// =============================================================================
// LOG LEVELS
// =============================================================================
// Set LOG_LEVEL at compile time: -DLOG_LEVEL=LOG_LEVEL_WARN
// Or change the default below for production builds.

#define LOG_LEVEL_DEBUG 0
#define LOG_LEVEL_INFO  1
#define LOG_LEVEL_WARN  2
#define LOG_LEVEL_ERROR 3
#define LOG_LEVEL_OFF   4

#ifndef LOG_LEVEL
#define LOG_LEVEL LOG_LEVEL_INFO  // Default: INFO and above
#endif

// =============================================================================
// ASYNC LOGGING MODE
// =============================================================================
// When USE_ASYNC_LOG is defined, logging uses lock-free ringbuffer (~20ns)
// instead of blocking fprintf (~10µs). Enable for HFT hot paths.
#ifndef USE_ASYNC_LOG
#define USE_ASYNC_LOG 1  // Default: async logging enabled
#endif

// =============================================================================
// CORE LOGGING FUNCTION
// =============================================================================

[[gnu::always_inline]] inline void log_event_impl(const char *level, const char *venue, const char *event, const char *fmt, va_list args)
{
#if USE_ASYNC_LOG
    // Lock-free async logging (~20ns) - messages written by background thread
    async_log::emit(level, venue, event, fmt, args);
#else
    // Blocking sync logging (~10µs) - for debugging only
    uint64_t ts_ms = (uint64_t)(std::chrono::duration_cast<std::chrono::milliseconds>(
                                    std::chrono::system_clock::now().time_since_epoch())
                                    .count());
    fprintf(stderr, "ts=%llu level=%s venue=%s event=%s",
            (unsigned long long)ts_ms,
            level,
            venue ? venue : "?",
            event ? event : "?");
    if (fmt)
    {
        fprintf(stderr, " ");
        vfprintf(stderr, fmt, args);
    }
    fprintf(stderr, "\n");
#endif
}

// =============================================================================
// LEVEL-SPECIFIC LOGGING
// =============================================================================

// DEBUG - verbose, for development only
#if LOG_LEVEL <= LOG_LEVEL_DEBUG
inline void log_debug(const char *venue, const char *event, const char *fmt = nullptr, ...)
{
    va_list args;
    va_start(args, fmt);
    log_event_impl("DEBUG", venue, event, fmt, args);
    va_end(args);
}
#else
inline void log_debug(const char *, const char *, const char * = nullptr, ...) {}
#endif

// INFO - normal operational messages
#if LOG_LEVEL <= LOG_LEVEL_INFO
inline void log_info(const char *venue, const char *event, const char *fmt = nullptr, ...)
{
    va_list args;
    va_start(args, fmt);
    log_event_impl("INFO", venue, event, fmt, args);
    va_end(args);
}
#else
inline void log_info(const char *, const char *, const char * = nullptr, ...) {}
#endif

// WARN - something unexpected but recoverable
#if LOG_LEVEL <= LOG_LEVEL_WARN
inline void log_warn(const char *venue, const char *event, const char *fmt = nullptr, ...)
{
    va_list args;
    va_start(args, fmt);
    log_event_impl("WARN", venue, event, fmt, args);
    va_end(args);
}
#else
inline void log_warn(const char *, const char *, const char * = nullptr, ...) {}
#endif

// ERROR - something went wrong
#if LOG_LEVEL <= LOG_LEVEL_ERROR
inline void log_error(const char *venue, const char *event, const char *fmt = nullptr, ...)
{
    va_list args;
    va_start(args, fmt);
    log_event_impl("ERROR", venue, event, fmt, args);
    va_end(args);
}
#else
inline void log_error(const char *, const char *, const char * = nullptr, ...) {}
#endif

// =============================================================================
// BACKWARDS COMPATIBILITY
// =============================================================================
// log_event() maps to INFO level for existing code

inline void log_event(const char *venue, const char *event, const char *fmt = nullptr, ...)
{
#if LOG_LEVEL <= LOG_LEVEL_INFO
    va_list args;
    va_start(args, fmt);
    log_event_impl("INFO", venue, event, fmt, args);
    va_end(args);
#else
    (void)venue; (void)event; (void)fmt;
#endif
}

// =============================================================================
// TRACE_ONCE - One-time trace marker for runtime coverage audits
// =============================================================================
#if LOG_LEVEL <= LOG_LEVEL_INFO
#define TRACE_ONCE(tag, fmt, ...) \
    do { \
        static std::atomic_flag _trace_once_flag = ATOMIC_FLAG_INIT; \
        if (!_trace_once_flag.test_and_set(std::memory_order_relaxed)) { \
            log_event("trace_once", tag, fmt, ##__VA_ARGS__); \
        } \
    } while (0)
#else
#define TRACE_ONCE(tag, fmt, ...) do { (void)0; } while (0)
#endif
