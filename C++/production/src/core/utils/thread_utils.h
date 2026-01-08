#pragma once

#include <cstring>

#if defined(__APPLE__) || defined(__linux__)
#include <pthread.h>
#endif

namespace thread_utils {

inline void set_thread_name(const char* name) {
    if (!name || !*name) return;
#if defined(__APPLE__)
    char buf[64];
    std::strncpy(buf, name, sizeof(buf) - 1);
    buf[sizeof(buf) - 1] = '\0';
    pthread_setname_np(buf);
#elif defined(__linux__)
    char buf[16];
    std::strncpy(buf, name, sizeof(buf) - 1);
    buf[sizeof(buf) - 1] = '\0';
    pthread_setname_np(pthread_self(), buf);
#else
    (void)name;
#endif
}

} // namespace thread_utils
