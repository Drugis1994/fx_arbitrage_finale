#pragma once
#include <cstdarg>
#include <cstdio>
#include <chrono>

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
// CORE LOGGING FUNCTION
// =============================================================================

[[gnu::cold]] inline void log_event_impl(const char *level, const char *venue, const char *event, const char *fmt, va_list args)
{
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