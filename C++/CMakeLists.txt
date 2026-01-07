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
option(GENERATE_ASM "Generate assembly output for all source files" OFF)

# Profile-specific configuration
if(BUILD_PROFILE STREQUAL "PRODUCTION")
    add_compile_definitions(LOG_LEVEL=4 NDEBUG)
    set(ENABLE_LTO ON)
    set(ENABLE_FRAME_POINTERS OFF)
    message(STATUS "Build Profile: PRODUCTION (LTO enabled, NDEBUG defined)")
elseif(BUILD_PROFILE STREQUAL "PROFILE")
    add_compile_definitions(LOG_LEVEL=1)
    set(ENABLE_LTO OFF)
    set(ENABLE_FRAME_POINTERS ON)
    add_compile_options(-g)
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

        # HFT: Aggressive floating-point optimizations
        # -ffast-math: Enables -fno-math-errno, -funsafe-math-optimizations, -ffinite-math-only, etc.
        # Safe here because: exchange data is pre-validated, NaN/Inf already filtered
        # Our code uses fast_isfinite() instead of std::isfinite() which works with -ffast-math
        target_compile_options(${TARGET} PRIVATE -ffast-math)

        # Suppress third-party library warnings about NaN/Inf (nlohmann_json uses infinity for CBOR)
        target_compile_options(${TARGET} PRIVATE -Wno-nan-infinity-disabled)

        # HFT: Loop unrolling for tight loops (order book walking, SIMD batching)
        target_compile_options(${TARGET} PRIVATE -funroll-loops)

        # HFT: Disable symbol interposition checks (2-3% speedup on function calls)
        # Safe because: we don't use LD_PRELOAD or similar runtime symbol replacement
        # Note: Only supported by GCC and Clang on Linux (not AppleClang)
        if(CMAKE_CXX_COMPILER_ID STREQUAL "GNU" OR
           (CMAKE_CXX_COMPILER_ID STREQUAL "Clang" AND NOT APPLE))
            target_compile_options(${TARGET} PRIVATE -fno-semantic-interposition)
        endif()

        # Linker: strip unused sections
        if(APPLE)
            target_link_options(${TARGET} PRIVATE -Wl,-dead_strip)
        else()
            target_link_options(${TARGET} PRIVATE -Wl,--gc-sections)
        endif()

        # Increase inline threshold for more aggressive inlining in hot paths
        if(CMAKE_CXX_COMPILER_ID STREQUAL "GNU")
            target_compile_options(${TARGET} PRIVATE -finline-limit=2000)
        elseif(CMAKE_CXX_COMPILER_ID MATCHES "Clang|AppleClang")
            target_compile_options(${TARGET} PRIVATE -mllvm -inline-threshold=500)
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

    # Assembly output generation
    if(GENERATE_ASM)
        # -save-temps=obj generates .s files alongside .o files in build directory
        target_compile_options(${TARGET} PRIVATE -save-temps=obj)
        message(STATUS "Assembly output enabled for ${TARGET}")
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
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src
    ${CMAKE_CURRENT_SOURCE_DIR}/production/include
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/core
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/core/engine
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/core/runtime
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/core/utils
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/core/venue
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/core/config
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/trading
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/trading/bot
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/trading/execution
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/trading/risk
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/trading/planning
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/trading/logging
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/trading/registry
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/infra
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/common
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/common/auth
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/common/parsing
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/common/orderbook
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/common/websocket
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/common/ticks
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/common/http
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/common/utilities
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/binance
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/coinbase
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/kraken
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/adapters/okx
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/health
    ${CMAKE_CURRENT_SOURCE_DIR}/production/src/strategies
    ${CMAKE_CURRENT_SOURCE_DIR}/tests/common
)

set(COMMON_LIBS nlohmann_json::nlohmann_json simdjson fast_float
    CURL::libcurl OpenSSL::SSL OpenSSL::Crypto Boost::headers)

# =============================================================================
# Core Engine Library
# =============================================================================
add_library(engine_v4 STATIC
    production/src/core/engine/engine.cpp production/src/core/engine/engine_eval.cpp production/src/core/engine/routes.cpp production/src/core/engine/matrix.cpp
    production/src/core/infra/engine_lifecycle.cpp
    production/src/core/runtime/runtime.cpp production/src/core/runtime/runtime_helpers.cpp production/src/core/runtime/runtime_tick.cpp
    production/src/core/venue/venue_symbol_normalizer.cpp production/src/core/config/config.cpp production/src/core/config/config_dotenv.cpp
    production/src/core/utils/error_codes.cpp production/src/core/utils/order_payload_log.cpp production/src/core/utils/async_logger.cpp
    production/src/trading/risk/risk_controller.cpp production/src/trading/execution/depth_simulator.cpp
    production/src/trading/planning/pair_arb_coordinator.cpp production/src/trading/planning/pair_arb_depth_verifier.cpp
    production/src/trading/execution/pair_arb_executor.cpp
    production/src/trading/execution/order_send_wrappers.cpp
    production/src/strategies/pair_arb/pair_eval.cpp
    production/src/trading/risk/balance_cache.cpp production/src/trading/risk/inventory_ledger.cpp production/src/trading/risk/balance_poller.cpp production/src/trading/logging/trade_log.cpp
    production/src/trading/logging/order_journal.cpp production/src/trading/registry/symbol_limits_registry.cpp
    production/src/apps/loop/statistics.cpp
    production/src/infra/seqlock.cpp
    production/src/infra/cpu_affinity.cpp production/src/infra/tsc_timer.cpp
    production/src/infra/numa_allocator.cpp
    production/src/adapters/binance/binance_ws_api.cpp
    production/src/adapters/kraken/kraken_ws_api.cpp
    production/src/adapters/common/websocket/ws_client_async.cpp production/src/adapters/common/http/http_client.cpp
    production/src/adapters/order_event_bus/order_event_bus_core.cpp
    production/src/health/metrics.cpp production/src/health/metrics_exporter.cpp
    production/src/health/health_check.cpp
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
        production/src/apps/Run.cpp
        production/src/apps/events/order_state.cpp
        production/src/apps/events/order_handler.cpp
        production/src/apps/events/hft_eval.cpp
        production/src/apps/init/venue_init.cpp production/src/apps/init/startup_reconcile.cpp production/src/apps/init/bootstrap.cpp
        production/src/trading/bot/tri_audit.cpp
        production/src/trading/bot/trading_bot.cpp production/src/trading/bot/trading_bot_helpers.cpp production/src/trading/bot/trading_bot_async.cpp
        production/src/trading/planning/arb_coordinator.cpp
        production/src/trading/registry/instrument_registry.cpp production/src/trading/execution/order_executor.cpp
        production/src/adapters/common/websocket/ws_client.cpp
        production/src/adapters/binance/binance_adapter.cpp production/src/adapters/binance/binance_book_snapshot.cpp
        production/src/adapters/binance/binance_user_stream.cpp production/src/adapters/binance/binance_rest_orders.cpp
        production/src/adapters/binance/prebuilt_order.cpp
        production/src/adapters/kraken/kraken_adapter.cpp production/src/adapters/kraken/kraken_book_snapshot.cpp
        production/src/adapters/kraken/kraken_rest_orders.cpp production/src/adapters/kraken/kraken_exchange_info.cpp
        production/src/adapters/kraken/kraken_async_orders.cpp
        production/src/adapters/coinbase/coinbase_adapter.cpp production/src/adapters/coinbase/coinbase_exchange_info.cpp
        production/src/adapters/coinbase/coinbase_adapter_trading.cpp
        production/src/adapters/okx/okx_adapter.cpp production/src/adapters/okx/okx_rest_orders.cpp
        production/src/adapters/okx/okx_async_orders.cpp production/src/adapters/okx/okx_prebuilt.cpp
        production/src/adapters/okx/okx_ws_input.cpp
        production/src/adapters/okx/okx_ws_output.cpp
        production/src/adapters/coinbase/coinbase_ws_input.cpp
        production/src/adapters/coinbase/coinbase_ws_output.cpp
        production/src/adapters/kraken/kraken_ws_input.cpp
        production/src/adapters/kraken/kraken_ws_output.cpp
    )
    target_include_directories(run_bot PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(run_bot PRIVATE engine_v4 ${COMMON_LIBS})

    hft_apply_optimization_flags(run_bot)
    hft_apply_pgo_flags(run_bot)
endif()

# =============================================================================
# Helper: Test macros for organized test folders
# =============================================================================
function(add_core_test NAME)
    add_executable(${NAME} tests/core/${NAME}.cpp)
    target_include_directories(${NAME} PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(${NAME} PRIVATE engine_v4 pthread)
    hft_apply_optimization_flags(${NAME})
    hft_apply_pgo_flags(${NAME})
endfunction()

function(add_trading_test NAME)
    add_executable(${NAME} tests/trading/${NAME}.cpp)
    target_include_directories(${NAME} PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(${NAME} PRIVATE engine_v4 pthread)
    hft_apply_optimization_flags(${NAME})
    hft_apply_pgo_flags(${NAME})
endfunction()

function(add_adapter_test NAME)
    add_executable(${NAME} tests/adapters/${NAME}.cpp)
    target_include_directories(${NAME} PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(${NAME} PRIVATE engine_v4 pthread)
    hft_apply_optimization_flags(${NAME})
    hft_apply_pgo_flags(${NAME})
endfunction()

function(add_infra_test NAME)
    add_executable(${NAME} tests/infra/${NAME}.cpp)
    target_include_directories(${NAME} PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(${NAME} PRIVATE engine_v4 pthread)
    hft_apply_optimization_flags(${NAME})
    hft_apply_pgo_flags(${NAME})
endfunction()

# =============================================================================
# Benchmarks
# =============================================================================
if(BUILD_BENCHMARKS)
    add_executable(bench_engine bench/core/bench_engine.cpp)
    target_include_directories(bench_engine PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(bench_engine PRIVATE engine_v4 pthread)
    hft_apply_optimization_flags(bench_engine)
    hft_apply_pgo_flags(bench_engine)

    add_executable(stress_benchmark bench/core/stress_benchmark.cpp)
    target_include_directories(stress_benchmark PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(stress_benchmark PRIVATE engine_v4 pthread)
    hft_apply_optimization_flags(stress_benchmark)
    hft_apply_pgo_flags(stress_benchmark)

    add_executable(single_tick_profile bench/core/single_tick_profile.cpp)
    target_include_directories(single_tick_profile PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(single_tick_profile PRIVATE engine_v4 pthread)
    hft_apply_optimization_flags(single_tick_profile)
    hft_apply_pgo_flags(single_tick_profile)

    add_executable(sync_vs_async_bench bench/trading/sync_vs_async_bench.cpp)
    target_include_directories(sync_vs_async_bench PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(sync_vs_async_bench PRIVATE engine_v4 pthread)
    hft_apply_optimization_flags(sync_vs_async_bench)
    hft_apply_pgo_flags(sync_vs_async_bench)

    add_executable(json_benchmark bench/infra/json_benchmark.cpp)
    target_include_directories(json_benchmark PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(json_benchmark PRIVATE ${COMMON_LIBS})
    hft_apply_optimization_flags(json_benchmark)

    add_executable(adapter_benchmark bench/adapters/adapter_benchmark.cpp
        production/src/adapters/binance/binance_adapter.cpp production/src/adapters/binance/binance_book_snapshot.cpp
        production/src/adapters/binance/binance_user_stream.cpp production/src/adapters/binance/binance_rest_orders.cpp
        production/src/adapters/binance/prebuilt_order.cpp
        production/src/adapters/common/websocket/ws_client.cpp)
    target_include_directories(adapter_benchmark PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(adapter_benchmark PRIVATE engine_v4 ${COMMON_LIBS} pthread)
    hft_apply_optimization_flags(adapter_benchmark)
    hft_apply_pgo_flags(adapter_benchmark)

    add_executable(network_latency_bench bench/infra/network_latency_bench.cpp)
    target_include_directories(network_latency_bench PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(network_latency_bench PRIVATE engine_v4 CURL::libcurl OpenSSL::SSL OpenSSL::Crypto pthread)
    hft_apply_optimization_flags(network_latency_bench)
    hft_apply_pgo_flags(network_latency_bench)

    # HMAC signing benchmark
    add_executable(hmac_bench bench/core/hmac_bench.cpp production/src/infra/tsc_timer.cpp)
    target_include_directories(hmac_bench PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(hmac_bench PRIVATE OpenSSL::SSL OpenSSL::Crypto)
    hft_apply_optimization_flags(hmac_bench)

    # End-to-end latency benchmark (T0→T4 full path)
    add_executable(end_to_end_latency_bench bench/core/end_to_end_latency_bench.cpp)
    target_include_directories(end_to_end_latency_bench PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(end_to_end_latency_bench PRIVATE engine_v4 ${COMMON_LIBS} OpenSSL::SSL OpenSSL::Crypto pthread)
    hft_apply_optimization_flags(end_to_end_latency_bench)
    hft_apply_pgo_flags(end_to_end_latency_bench)

    # Flat orderbook SIMD benchmark (T3 optimization)
    add_executable(flat_orderbook_bench bench/trading/flat_orderbook_bench.cpp)
    target_include_directories(flat_orderbook_bench PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(flat_orderbook_bench PRIVATE pthread)
    hft_apply_optimization_flags(flat_orderbook_bench)
endif()

# =============================================================================
# Tests
# =============================================================================
if(BUILD_TESTS)
    # Core tests
    add_core_test(engine_math_test)
    add_core_test(comprehensive_engine_validation_test)
    add_core_test(integration_dataflow_test)
    add_trading_test(risk_gate_test)

    add_executable(async_unwind_test tests/trading/async_unwind_test.cpp
        production/src/trading/bot/trading_bot.cpp production/src/trading/bot/trading_bot_helpers.cpp production/src/trading/bot/trading_bot_async.cpp
        production/src/trading/registry/instrument_registry.cpp
        production/src/trading/execution/order_executor.cpp
    )
    target_include_directories(async_unwind_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(async_unwind_test PRIVATE engine_v4 ${COMMON_LIBS} pthread)
    hft_apply_optimization_flags(async_unwind_test)
    hft_apply_pgo_flags(async_unwind_test)

    # Depth & exit tests
    add_trading_test(depth_simulation_test)
    add_trading_test(depth_fee_bench)
    add_trading_test(exit_logic_test)

    # Infra tests
    add_infra_test(instrument_id_registry_test)
    add_infra_test(seqlock_test)
    add_infra_test(tsc_timer_test)
    add_infra_test(numa_allocator_test)

    # Core tests
    add_core_test(affected_routes_test)
    add_core_test(zero_string_negative_test)
    add_core_test(venue_safety_test)
    add_core_test(micro_benchmark_test)

    # SIMD test (standalone, no engine link needed)
    add_executable(simd_validation_test tests/core/simd_validation_test.cpp)
    target_include_directories(simd_validation_test PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}/production/src ${CMAKE_CURRENT_SOURCE_DIR}/production/src/core)
    hft_apply_optimization_flags(simd_validation_test)

    # Fast math test (standalone, tests simd_isfinite_4x)
    add_executable(fast_math_test tests/core/fast_math_test.cpp)
    target_include_directories(fast_math_test PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}/production/src ${CMAKE_CURRENT_SOURCE_DIR}/production/src/core)
    hft_apply_optimization_flags(fast_math_test)

    # WebSocket tests
    add_executable(ws_client_test tests/adapters/ws_client_test.cpp production/src/adapters/common/websocket/ws_client.cpp)
    target_include_directories(ws_client_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(ws_client_test PRIVATE engine_v4 OpenSSL::SSL OpenSSL::Crypto Boost::headers pthread)
    hft_apply_optimization_flags(ws_client_test)

    add_executable(ws_client_async_test tests/adapters/ws_client_async_test.cpp)
    target_include_directories(ws_client_async_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(ws_client_async_test PRIVATE engine_v4 OpenSSL::SSL OpenSSL::Crypto Boost::headers pthread)
    hft_apply_optimization_flags(ws_client_async_test)

    # Coinbase fee test
    add_executable(coinbase_fee_test tests/adapters/coinbase_fee_test.cpp)
    target_include_directories(coinbase_fee_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(coinbase_fee_test PRIVATE engine_v4 CURL::libcurl OpenSSL::SSL OpenSSL::Crypto pthread)
    hft_apply_optimization_flags(coinbase_fee_test)

    # Individual stream test (tests each exchange separately for freeze debugging)
    add_executable(individual_stream_test tests/adapters/individual_stream_test.cpp
        production/src/adapters/binance/binance_adapter.cpp production/src/adapters/binance/binance_book_snapshot.cpp
        production/src/adapters/binance/binance_user_stream.cpp production/src/adapters/binance/binance_rest_orders.cpp
        production/src/adapters/binance/prebuilt_order.cpp
        production/src/adapters/kraken/kraken_adapter.cpp production/src/adapters/kraken/kraken_book_snapshot.cpp
        production/src/adapters/kraken/kraken_rest_orders.cpp production/src/adapters/kraken/kraken_exchange_info.cpp
        production/src/adapters/kraken/kraken_async_orders.cpp
        production/src/adapters/coinbase/coinbase_adapter.cpp production/src/adapters/coinbase/coinbase_exchange_info.cpp
        production/src/adapters/coinbase/coinbase_adapter_trading.cpp
        production/src/adapters/bybit/bybit_adapter.cpp
        production/src/adapters/bybit/bybit_rest_orders.cpp production/src/adapters/bybit/bybit_async_orders.cpp
        production/src/adapters/bybit/bybit_prebuilt.cpp
        production/src/adapters/okx/okx_adapter.cpp production/src/adapters/okx/okx_rest_orders.cpp
        production/src/adapters/okx/okx_async_orders.cpp production/src/adapters/okx/okx_prebuilt.cpp
        production/src/adapters/gateio/gateio_adapter.cpp
        production/src/adapters/gateio/gateio_rest_orders.cpp
        production/src/adapters/kucoin/kucoin_adapter.cpp
        production/src/adapters/kucoin/kucoin_exchange_info.cpp
        production/src/adapters/kucoin/kucoin_rest_orders.cpp
        production/src/adapters/okx/okx_ws_input.cpp
        production/src/adapters/okx/okx_ws_output.cpp
        production/src/adapters/coinbase/coinbase_ws_input.cpp
        production/src/adapters/coinbase/coinbase_ws_output.cpp
        production/src/adapters/kraken/kraken_ws_input.cpp
        production/src/adapters/kraken/kraken_ws_output.cpp
        production/src/adapters/bybit/bybit_ws_input.cpp
        production/src/adapters/bybit/bybit_ws_output.cpp
        production/src/adapters/gateio/gateio_ws_input.cpp
        production/src/adapters/gateio/gateio_ws_output.cpp
        production/src/adapters/kucoin/kucoin_ws_input.cpp
        production/src/adapters/kucoin/kucoin_ws_output.cpp)
    target_include_directories(individual_stream_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(individual_stream_test PRIVATE engine_v4 ${COMMON_LIBS} pthread)
    hft_apply_optimization_flags(individual_stream_test)

    # Multi-stream test (tests multiple exchanges simultaneously for freeze debugging)
    add_executable(multi_stream_test tests/adapters/multi_stream_test.cpp
        production/src/adapters/binance/binance_adapter.cpp production/src/adapters/binance/binance_book_snapshot.cpp
        production/src/adapters/binance/binance_user_stream.cpp production/src/adapters/binance/binance_rest_orders.cpp
        production/src/adapters/binance/prebuilt_order.cpp
        production/src/adapters/kraken/kraken_adapter.cpp production/src/adapters/kraken/kraken_book_snapshot.cpp
        production/src/adapters/kraken/kraken_rest_orders.cpp production/src/adapters/kraken/kraken_exchange_info.cpp
        production/src/adapters/kraken/kraken_async_orders.cpp
        production/src/adapters/coinbase/coinbase_adapter.cpp production/src/adapters/coinbase/coinbase_exchange_info.cpp
        production/src/adapters/coinbase/coinbase_adapter_trading.cpp
        production/src/adapters/bybit/bybit_adapter.cpp
        production/src/adapters/bybit/bybit_rest_orders.cpp production/src/adapters/bybit/bybit_async_orders.cpp
        production/src/adapters/bybit/bybit_prebuilt.cpp
        production/src/adapters/okx/okx_adapter.cpp production/src/adapters/okx/okx_rest_orders.cpp
        production/src/adapters/okx/okx_async_orders.cpp production/src/adapters/okx/okx_prebuilt.cpp
        production/src/adapters/gateio/gateio_adapter.cpp
        production/src/adapters/gateio/gateio_rest_orders.cpp
        production/src/adapters/kucoin/kucoin_adapter.cpp
        production/src/adapters/kucoin/kucoin_exchange_info.cpp
        production/src/adapters/kucoin/kucoin_rest_orders.cpp
        production/src/adapters/okx/okx_ws_input.cpp
        production/src/adapters/okx/okx_ws_output.cpp
        production/src/adapters/coinbase/coinbase_ws_input.cpp
        production/src/adapters/coinbase/coinbase_ws_output.cpp
        production/src/adapters/kraken/kraken_ws_input.cpp
        production/src/adapters/kraken/kraken_ws_output.cpp
        production/src/adapters/bybit/bybit_ws_input.cpp
        production/src/adapters/bybit/bybit_ws_output.cpp
        production/src/adapters/gateio/gateio_ws_input.cpp
        production/src/adapters/gateio/gateio_ws_output.cpp
        production/src/adapters/kucoin/kucoin_ws_input.cpp
        production/src/adapters/kucoin/kucoin_ws_output.cpp)
    target_include_directories(multi_stream_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(multi_stream_test PRIVATE engine_v4 ${COMMON_LIBS} pthread)
    hft_apply_optimization_flags(multi_stream_test)

    # New websocket test (tests adapters/ folder directly)
    add_executable(new_websocket_test tests/adapters/new_websocket_test.cpp
        production/src/adapters/coinbase/coinbase_adapter.cpp production/src/adapters/coinbase/coinbase_exchange_info.cpp
        production/src/adapters/coinbase/coinbase_adapter_trading.cpp
        production/src/adapters/okx/okx_adapter.cpp production/src/adapters/okx/okx_rest_orders.cpp
        production/src/adapters/okx/okx_async_orders.cpp production/src/adapters/okx/okx_prebuilt.cpp
        tests/adapters/binance/binance_ws_input.cpp
        production/src/adapters/okx/okx_ws_input.cpp
        production/src/adapters/okx/okx_ws_output.cpp
        production/src/adapters/coinbase/coinbase_ws_input.cpp
        production/src/adapters/coinbase/coinbase_ws_output.cpp)
    target_include_directories(new_websocket_test PRIVATE ${COMMON_INCLUDES})
    target_link_libraries(new_websocket_test PRIVATE engine_v4 ${COMMON_LIBS} pthread)
    hft_apply_optimization_flags(new_websocket_test)

    # Simdjson parsing tests (all venues)
    foreach(VENUE kraken bybit okx coinbase gateio kucoin)
        add_executable(${VENUE}_simdjson_test tests/adapters/${VENUE}_simdjson_test.cpp)
        target_include_directories(${VENUE}_simdjson_test PRIVATE ${COMMON_INCLUDES})
        target_link_libraries(${VENUE}_simdjson_test PRIVATE ${COMMON_LIBS})
        hft_apply_optimization_flags(${VENUE}_simdjson_test)
    endforeach()
endif()
