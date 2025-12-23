cmake_minimum_required(VERSION 3.20)

# =============================================================================
# CMake Policies
# =============================================================================
if(POLICY CMP0167)
    cmake_policy(SET CMP0167 NEW)  # Use new FindBoost behavior
endif()
if(POLICY CMP0135)
    cmake_policy(SET CMP0135 NEW)  # Use extraction time for downloaded archives
endif()

project(engine_v4 LANGUAGES C CXX)

set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)  # For IDE/clangd support

# =============================================================================
# Build Profile Selection
# =============================================================================
set(BUILD_PROFILE "DEV" CACHE STRING "Build profile: DEV, PROFILE, or PRODUCTION")
set_property(CACHE BUILD_PROFILE PROPERTY STRINGS DEV PROFILE PRODUCTION)

option(BUILD_RUN_BOT "Build run_bot executable" OFF)
option(BUILD_TESTS "Build test executables" OFF)
option(BUILD_BENCHMARKS "Build benchmark executables" OFF)
option(ENABLE_PGO_GENERATE "Enable PGO instrumentation (phase 1)" OFF)
option(ENABLE_PGO_USE "Use PGO profile data (phase 2)" OFF)

# Profile-specific configuration
if(BUILD_PROFILE STREQUAL "PRODUCTION")
    add_compile_definitions(LOG_LEVEL=2 NDEBUG)
    set(ENABLE_LTO ON)
    set(ENABLE_FRAME_POINTERS OFF)
    message(STATUS "Build Profile: PRODUCTION (LTO enabled, NDEBUG defined)")
elseif(BUILD_PROFILE STREQUAL "PROFILE")
    add_compile_definitions(LOG_LEVEL=1)
    set(ENABLE_LTO OFF)
    set(ENABLE_FRAME_POINTERS ON)
    message(STATUS "Build Profile: PROFILE (Frame pointers enabled for samply/Instruments)")
else()  # DEV
    add_compile_definitions(LOG_LEVEL=0)
    set(ENABLE_LTO OFF)
    set(ENABLE_FRAME_POINTERS ON)
    message(STATUS "Build Profile: DEV (Debug-friendly, frame pointers enabled)")
endif()

# =============================================================================
# Platform Detection
# =============================================================================
if(CMAKE_SYSTEM_PROCESSOR MATCHES "arm64|aarch64|ARM64")
    set(HFT_PLATFORM_ARM64 TRUE)
    set(HFT_PLATFORM_X86_64 FALSE)
    message(STATUS "Platform: ARM64 (Apple Silicon / ARMv8)")
elseif(CMAKE_SYSTEM_PROCESSOR MATCHES "x86_64|AMD64|x64")
    set(HFT_PLATFORM_ARM64 FALSE)
    set(HFT_PLATFORM_X86_64 TRUE)
    message(STATUS "Platform: x86-64")
else()
    message(WARNING "Unknown platform: ${CMAKE_SYSTEM_PROCESSOR}")
    set(HFT_PLATFORM_ARM64 FALSE)
    set(HFT_PLATFORM_X86_64 FALSE)
endif()

# =============================================================================
# Helper: Apply HFT optimization flags to a target
# =============================================================================
function(hft_apply_optimization_flags TARGET)
    if(NOT CMAKE_CXX_COMPILER_ID MATCHES "Clang|AppleClang|GNU")
        return()
    endif()

    # Optimization level
    if(BUILD_PROFILE STREQUAL "DEV")
        target_compile_options(${TARGET} PRIVATE -O2)
    else()
        target_compile_options(${TARGET} PRIVATE -O3)
    endif()

    # Platform-specific CPU tuning
    if(HFT_PLATFORM_ARM64)
        # Apple Silicon: -mcpu=native (NOT -march=native)
        target_compile_options(${TARGET} PRIVATE -mcpu=native)
    elseif(HFT_PLATFORM_X86_64)
        # x86-64: -march=native enables AVX2, etc.
        target_compile_options(${TARGET} PRIVATE -march=native)
    endif()

    # Frame pointers (for profiling with samply/Instruments)
    if(ENABLE_FRAME_POINTERS)
        target_compile_options(${TARGET} PRIVATE
            -fno-omit-frame-pointer
            -mno-omit-leaf-frame-pointer
        )
    endif()

    # Warnings (always on, no runtime cost)
    target_compile_options(${TARGET} PRIVATE -Wall -Wextra)

    # FMA fusion - enables fused multiply-add (can change bit-for-bit rounding)
    target_compile_options(${TARGET} PRIVATE -ffp-contract=fast)

    # PRODUCTION-only optimizations
    if(BUILD_PROFILE STREQUAL "PRODUCTION")
        # Dead code elimination: place each function/data in its own section
        target_compile_options(${TARGET} PRIVATE -ffunction-sections -fdata-sections)

        # Linker: strip unused sections
        if(APPLE)
            target_link_options(${TARGET} PRIVATE -Wl,-dead_strip)
        else()
            target_link_options(${TARGET} PRIVATE -Wl,--gc-sections)
        endif()

        # GCC only: increase inline threshold for more aggressive inlining
        if(CMAKE_CXX_COMPILER_ID STREQUAL "GNU")
            target_compile_options(${TARGET} PRIVATE -finline-limit=1000)
        endif()
    endif()

    # LTO in PRODUCTION (use thin LTO for faster compile times)
    if(ENABLE_LTO)
        if(CMAKE_CXX_COMPILER_ID MATCHES "Clang|AppleClang")
            target_compile_options(${TARGET} PRIVATE -flto=thin)
            target_link_options(${TARGET} PRIVATE -flto=thin)
        else()
            set_property(TARGET ${TARGET} PROPERTY INTERPROCEDURAL_OPTIMIZATION TRUE)
        endif()
    endif()
endfunction()

# =============================================================================
# Helper: Apply PGO flags to a target (Clang/AppleClang compatible)
# =============================================================================
function(hft_apply_pgo_flags TARGET)
    if(NOT ENABLE_PGO_GENERATE AND NOT ENABLE_PGO_USE)
        return()
    endif()

    set(PGO_DIR "${CMAKE_SOURCE_DIR}/pgo_data")
    file(MAKE_DIRECTORY ${PGO_DIR})

    if(CMAKE_CXX_COMPILER_ID MATCHES "Clang|AppleClang")
        # Clang/AppleClang PGO workflow
        if(ENABLE_PGO_GENERATE)
            target_compile_options(${TARGET} PRIVATE
                -fprofile-instr-generate=${PGO_DIR}/default.profraw
            )
            target_link_options(${TARGET} PRIVATE
                -fprofile-instr-generate=${PGO_DIR}/default.profraw
            )
            message(STATUS "PGO: Instrumentation enabled for ${TARGET}")
            message(STATUS "  After running, merge profiles with:")
            message(STATUS "  llvm-profdata merge -o ${PGO_DIR}/merged.profdata ${PGO_DIR}/*.profraw")
        endif()

        if(ENABLE_PGO_USE)
            set(MERGED_PROFILE "${PGO_DIR}/merged.profdata")
            if(EXISTS ${MERGED_PROFILE})
                target_compile_options(${TARGET} PRIVATE
                    -fprofile-instr-use=${MERGED_PROFILE}
                )
                target_link_options(${TARGET} PRIVATE
                    -fprofile-instr-use=${MERGED_PROFILE}
                )
                message(STATUS "PGO: Using profile data for ${TARGET}")
            else()
                message(WARNING "PGO profile not found: ${MERGED_PROFILE}")
                message(WARNING "Run: llvm-profdata merge -o ${MERGED_PROFILE} ${PGO_DIR}/*.profraw")
            endif()
        endif()

    elseif(CMAKE_CXX_COMPILER_ID STREQUAL "GNU")
        # GCC PGO workflow
        if(ENABLE_PGO_GENERATE)
            target_compile_options(${TARGET} PRIVATE -fprofile-generate=${PGO_DIR})
            target_link_options(${TARGET} PRIVATE -fprofile-generate=${PGO_DIR})
        endif()

        if(ENABLE_PGO_USE)
            target_compile_options(${TARGET} PRIVATE -fprofile-use=${PGO_DIR})
            target_link_options(${TARGET} PRIVATE -fprofile-use=${PGO_DIR})
        endif()
    endif()
endfunction()

# =============================================================================
# Dependencies
# =============================================================================
find_package(CURL REQUIRED)
find_package(OpenSSL REQUIRED)
find_package(Boost 1.78 REQUIRED)

include(FetchContent)

# nlohmann_json: Header-only approach to avoid CMake compatibility issues
# Use SOURCE_SUBDIR to skip their CMakeLists.txt, then create our own interface target
FetchContent_Declare(nlohmann_json
    URL https://github.com/nlohmann/json/releases/download/v3.11.3/json.tar.xz
    DOWNLOAD_EXTRACT_TIMESTAMP TRUE
    SOURCE_SUBDIR "nonexistent"  # Skip their CMakeLists.txt
)
FetchContent_MakeAvailable(nlohmann_json)
add_library(nlohmann_json_iface INTERFACE)
target_include_directories(nlohmann_json_iface INTERFACE
    ${nlohmann_json_SOURCE_DIR}/include
)
add_library(nlohmann_json::nlohmann_json ALIAS nlohmann_json_iface)

# simdjson and fast_float
FetchContent_Declare(simdjson
    GIT_REPOSITORY https://github.com/simdjson/simdjson.git
    GIT_TAG v4.2.2
)
FetchContent_Declare(fast_float
    GIT_REPOSITORY https://github.com/fastfloat/fast_float.git
    GIT_TAG v6.1.1
)
FetchContent_MakeAvailable(simdjson fast_float)

# =============================================================================
# Common Settings
# =============================================================================
set(COMMON_INCLUDES
    ${CMAKE_CURRENT_SOURCE_DIR}
    ${CMAKE_CURRENT_SOURCE_DIR}/core
    ${CMAKE_CURRENT_SOURCE_DIR}/trading
    ${CMAKE_CURRENT_SOURCE_DIR}/optimizations
    ${CMAKE_CURRENT_SOURCE_DIR}/adapters
)

set(COMMON_LIBS nlohmann_json::nlohmann_json simdjson fast_float
    CURL::libcurl OpenSSL::SSL OpenSSL::Crypto Boost::headers)

# =============================================================================
# Core Engine Library
# =============================================================================
add_library(engine_v4 STATIC
    core/engine.cpp core/routes.cpp core/matrix.cpp core/ticks.cpp
    core/runtime.cpp core/venue_symbol_normalizer.cpp core/config.cpp
    core/error_codes.cpp
    trading/risk_controller.cpp trading/pair_arb_planner.cpp
    trading/balance_cache.cpp
    optimizations/instrument_id_registry.cpp optimizations/seqlock.cpp
    optimizations/cpu_affinity.cpp optimizations/tsc_timer.cpp
    optimizations/numa_allocator.cpp optimizations/http_pool.cpp
    optimizations/binance_ws_api.cpp
    optimizations/okx_ws_api.cpp
    optimizations/bybit_ws_api.cpp
    optimizations/kraken_ws_api.cpp
    adapters/common/ws_client_async.cpp adapters/common/http_client.cpp
)
target_include_directories(engine_v4 PUBLIC ${COMMON_INCLUDES})
target_link_libraries(engine_v4 PRIVATE ${COMMON_LIBS})

# Apply HFT optimizations ONLY to our code, not dependencies
hft_apply_optimization_flags(engine_v4)
hft_apply_pgo_flags(engine_v4)

# =============================================================================
# Run Bot
# =============================================================================
if(BUILD_RUN_BOT)
    add_executable(run_bot
        apps/Run.cpp
        trading/trading_bot.cpp trading/arb_coordinator.cpp
        trading/instrument_registry.cpp trading/order_executor.cpp
        adapters/common/ws_client.cpp
        adapters/binance_adapter.cpp adapters/kraken_adapter.cpp
        adapters/coinbase_adapter.cpp adapters/bybit_adapter.cpp
        adapters/okx_adapter.cpp adapters/gateio_adapter.cpp
        adapters/kucoin_adapter.cpp
    )
    target_include_directories(run_bot PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(run_bot PRIVATE engine_v4 ${COMMON_LIBS})

    hft_apply_optimization_flags(run_bot)
    hft_apply_pgo_flags(run_bot)
endif()

# =============================================================================
# Helper: Simple test linked to engine_v4
# =============================================================================
function(add_engine_test NAME)
    add_executable(${NAME} tests/${NAME}.cpp)
    target_include_directories(${NAME} PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(${NAME} PRIVATE engine_v4 pthread)
    hft_apply_optimization_flags(${NAME})
    hft_apply_pgo_flags(${NAME})
endfunction()

# =============================================================================
# Benchmarks
# =============================================================================
if(BUILD_BENCHMARKS)
    add_engine_test(bench_engine)
    add_engine_test(stress_benchmark)
    add_engine_test(single_tick_profile)
    add_engine_test(sync_vs_async_bench)
    # add_engine_test(bench_zero_string)  # Missing test file

    add_executable(json_benchmark tests/json_benchmark.cpp)
    target_include_directories(json_benchmark PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(json_benchmark PRIVATE ${COMMON_LIBS})
    hft_apply_optimization_flags(json_benchmark)

    add_executable(adapter_benchmark tests/adapter_benchmark.cpp
        adapters/binance_adapter.cpp adapters/common/ws_client.cpp)
    target_include_directories(adapter_benchmark PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(adapter_benchmark PRIVATE engine_v4 ${COMMON_LIBS} pthread)
    hft_apply_optimization_flags(adapter_benchmark)
    hft_apply_pgo_flags(adapter_benchmark)

    add_executable(network_latency_bench tests/network_latency_bench.cpp)
    target_include_directories(network_latency_bench PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(network_latency_bench PRIVATE engine_v4 CURL::libcurl OpenSSL::SSL OpenSSL::Crypto pthread)
    hft_apply_optimization_flags(network_latency_bench)
    hft_apply_pgo_flags(network_latency_bench)
endif()

# =============================================================================
# Tests
# =============================================================================
if(BUILD_TESTS)
    # Core tests
    add_engine_test(engine_math_test)
    add_engine_test(comprehensive_engine_validation_test)
    add_engine_test(integration_dataflow_test)

    # Depth & exit tests
    add_engine_test(depth_simulation_test)
    add_engine_test(exit_logic_test)

    # Component tests
    add_engine_test(instrument_id_registry_test)
    add_engine_test(seqlock_test)
    add_engine_test(tsc_timer_test)
    add_engine_test(numa_allocator_test)
    add_engine_test(affected_routes_test)

    # Zero-string hot path tests
    # add_engine_test(zero_string_validation_test)  # Missing test file
    add_engine_test(zero_string_negative_test)

    # Venue safety tests
    add_engine_test(venue_safety_test)

    # SIMD test (standalone, no engine link needed)
    add_executable(simd_validation_test tests/simd_validation_test.cpp)
    target_include_directories(simd_validation_test PRIVATE ${CMAKE_CURRENT_SOURCE_DIR} ${CMAKE_CURRENT_SOURCE_DIR}/core)
    hft_apply_optimization_flags(simd_validation_test)

    # Fast math test (standalone, tests simd_isfinite_4x)
    add_executable(fast_math_test tests/fast_math_test.cpp)
    target_include_directories(fast_math_test PRIVATE ${CMAKE_CURRENT_SOURCE_DIR} ${CMAKE_CURRENT_SOURCE_DIR}/core)
    hft_apply_optimization_flags(fast_math_test)

    # WebSocket tests
    add_executable(ws_client_test tests/ws_client_test.cpp adapters/common/ws_client.cpp)
    target_include_directories(ws_client_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(ws_client_test PRIVATE engine_v4 OpenSSL::SSL OpenSSL::Crypto Boost::headers pthread)
    hft_apply_optimization_flags(ws_client_test)

    add_executable(ws_client_async_test tests/ws_client_async_test.cpp)
    target_include_directories(ws_client_async_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(ws_client_async_test PRIVATE engine_v4 OpenSSL::SSL OpenSSL::Crypto Boost::headers pthread)
    hft_apply_optimization_flags(ws_client_async_test)

    # Coinbase fee test
    add_executable(coinbase_fee_test tests/coinbase_fee_test.cpp)
    target_include_directories(coinbase_fee_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(coinbase_fee_test PRIVATE engine_v4 CURL::libcurl OpenSSL::SSL OpenSSL::Crypto pthread)
    hft_apply_optimization_flags(coinbase_fee_test)

    # Individual stream test (tests each exchange separately for freeze debugging)
    add_executable(individual_stream_test tests/individual_stream_test.cpp
        adapters/binance_adapter.cpp adapters/kraken_adapter.cpp
        adapters/coinbase_adapter.cpp adapters/bybit_adapter.cpp
        adapters/okx_adapter.cpp adapters/gateio_adapter.cpp
        adapters/kucoin_adapter.cpp)
    target_include_directories(individual_stream_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(individual_stream_test PRIVATE engine_v4 ${COMMON_LIBS} pthread)
    hft_apply_optimization_flags(individual_stream_test)

    # Multi-stream test (tests multiple exchanges simultaneously for freeze debugging)
    add_executable(multi_stream_test tests/multi_stream_test.cpp
        adapters/binance_adapter.cpp adapters/kraken_adapter.cpp
        adapters/coinbase_adapter.cpp adapters/bybit_adapter.cpp
        adapters/okx_adapter.cpp adapters/gateio_adapter.cpp
        adapters/kucoin_adapter.cpp)
    target_include_directories(multi_stream_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(multi_stream_test PRIVATE engine_v4 ${COMMON_LIBS} pthread)
    hft_apply_optimization_flags(multi_stream_test)

    # Simdjson parsing tests (all venues)
    foreach(VENUE kraken bybit okx coinbase gateio kucoin)
        add_executable(${VENUE}_simdjson_test tests/${VENUE}_simdjson_test.cpp)
        target_include_directories(${VENUE}_simdjson_test PRIVATE ${COMMON_INCLUDES})
        target_link_libraries(${VENUE}_simdjson_test PRIVATE ${COMMON_LIBS})
        hft_apply_optimization_flags(${VENUE}_simdjson_test)
    endforeach()
endif()
