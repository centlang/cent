cmake_minimum_required(VERSION 3.25)
project(centc LANGUAGES C CXX)

set(CMAKE_CXX_STANDARD 20)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)

include(FetchContent)
set(FETCHCONTENT_QUIET OFF)

option(CENTC_STATIC "Build static executable" OFF)

option(CENTC_USE_SYSTEM_LLVM "Use system-wide LLVM" OFF)
option(CENTC_USE_SHARED_LLVM "Link with shared LLVM library" OFF)

option(CENTC_USE_SYSTEM_FMT "Use system-wide fmt" OFF)

set(
    CENTC_ARCH
    "${CMAKE_HOST_SYSTEM_PROCESSOR}"
    CACHE STRING "Target architecture"
)

if(CENTC_ARCH STREQUAL "AMD64")
    set(CENTC_ARCH "x86_64")
endif()

set(CENTC_SYSTEM "${CMAKE_SYSTEM_NAME}" CACHE STRING "Target system")
set(CENTC_LLVM_VERSION "20.1.8" CACHE STRING "LLVM version to download")

if(CENTC_USE_SYSTEM_LLVM)
    find_program(LLVM_CONFIG_EXE llvm-config)

    if(LLVM_CONFIG_EXE)
        execute_process(
            COMMAND "${LLVM_CONFIG_EXE}" --cmakedir
            OUTPUT_VARIABLE LLVM_CMAKE_DIR OUTPUT_STRIP_TRAILING_WHITESPACE
        )

        list(APPEND CMAKE_PREFIX_PATH "${LLVM_CMAKE_DIR}")
    endif()
else()
    if(CENTC_SYSTEM STREQUAL "Linux")
        string(
            CONCAT LLVM_URL
            "https://github.com/centlang/llvm-build/releases/download/20.1.8/"
            "llvm-linux-${CENTC_ARCH}.tar.xz"
        )
    elseif(CENTC_SYSTEM STREQUAL "Windows")
        string(TOLOWER "${CMAKE_BUILD_TYPE}" BUILD_TYPE)

        if(BUILD_TYPE STREQUAL "debug")
            string(
                CONCAT LLVM_URL
                "https://github.com/centlang/llvm-build/releases/download/"
                "20.1.8/llvm-windows-${CENTC_ARCH}-debug.tar.xz"
            )
        else()
            string(
                CONCAT LLVM_URL
                "https://github.com/centlang/llvm-build/releases/download/"
                "20.1.8/llvm-windows-${CENTC_ARCH}.tar.xz"
            )
        endif()
    else()
        message(FATAL_ERROR "Unsupported system")
    endif()

    message(STATUS "Downloading LLVM...")

    FetchContent_Declare(
        llvm
        URL "${LLVM_URL}"
    )

    FetchContent_MakeAvailable(llvm)
    list(APPEND CMAKE_PREFIX_PATH "${llvm_SOURCE_DIR}")
endif()

find_package(LLVM REQUIRED CONFIG)

llvm_map_components_to_libnames(
    LLVM_LIBS
    core
    aarch64codegen
    amdgpucodegen
    armcodegen
    avrcodegen
    bpfcodegen
    hexagoncodegen
    lanaicodegen
    loongarchcodegen
    mipscodegen
    msp430codegen
    nvptxcodegen
    powerpccodegen
    riscvcodegen
    sparccodegen
    spirvcodegen
    systemzcodegen
    vecodegen
    webassemblycodegen
    x86codegen
    xcorecodegen
)

string(REPLACE " " ";" LLVM_LIBS "${LLVM_LIBS}")

if(CENTC_STATIC)
    set(BUILD_SHARED_LIBS OFF)
    set(CMAKE_MSVC_RUNTIME_LIBRARY "MultiThreaded$<$<CONFIG:Debug>:Debug>")

    if(NOT MSVC)
        set(CMAKE_EXE_LINKER_FLAGS "-static")
    endif()
endif()

if(MSVC)
    add_compile_options(/W4)
else()
    add_compile_options(-Wall -Wextra -Wpedantic -Wconversion -Werror)
endif()

if(CENTC_USE_SYSTEM_FMT)
    find_package(fmt REQUIRED CONFIG)
else()
    message(STATUS "Fetching fmt...")

    FetchContent_Declare(
        fmt
        GIT_REPOSITORY https://github.com/fmtlib/fmt.git
        GIT_TAG 11.1.4
        GIT_PROGRESS ON
        EXCLUDE_FROM_ALL
        SYSTEM
    )

    FetchContent_MakeAvailable(fmt)
endif()

file(GLOB_RECURSE SOURCES CONFIGURE_DEPENDS src/*.cpp)
add_executable(centc ${SOURCES})

target_include_directories(centc SYSTEM PRIVATE src ${LLVM_INCLUDE_DIRS})

if(CENTC_USE_SHARED_LLVM)
    llvm_config(centc USE_SHARED all)
else()
    target_link_libraries(centc PRIVATE ${LLVM_LIBS})
endif()

target_link_libraries(centc PRIVATE fmt::fmt)

install(TARGETS centc)
install(DIRECTORY lib/ DESTINATION lib/cent)

enable_testing()

find_program(LLVM_OPT_EXE opt PATHS "${LLVM_TOOLS_BINARY_DIR}" NO_DEFAULT_PATH)

if(NOT LLVM_OPT_EXE)
    message(WARNING "`opt` not found: LLVM IR verification tests disabled")
endif()

file(GLOB_RECURSE TEST_SOURCES CONFIGURE_DEPENDS test/*.cn)
set(TEST_OUTPUT_DIR "${CMAKE_CURRENT_BINARY_DIR}/test")

file(MAKE_DIRECTORY ${TEST_OUTPUT_DIR})

foreach(test_source ${TEST_SOURCES})
    get_filename_component(TEST_NAME "${test_source}" NAME_WE)
    get_filename_component(TEST_PATH "${test_source}" ABSOLUTE)

    set(TEST_OUTPUT "${TEST_OUTPUT_DIR}/${TEST_NAME}")

    set(BUILD_TEST "build_${TEST_NAME}")
    set(RUN_TEST "run_${TEST_NAME}")

    add_test(
        NAME "${BUILD_TEST}"
        COMMAND "$<TARGET_FILE:centc>" "${TEST_PATH}" -o "${TEST_OUTPUT}"
    )

    set_property(
        TEST "${BUILD_TEST}" PROPERTY
        ENVIRONMENT "CENTPATH=${CMAKE_SOURCE_DIR}/lib"
    )

    add_test(NAME "${RUN_TEST}" COMMAND "${TEST_OUTPUT}")
    set_tests_properties("${RUN_TEST}" PROPERTIES DEPENDS "${BUILD_TEST}")

    if(LLVM_OPT_EXE)
        set(BUILD_IR_TEST "build_ir_${TEST_NAME}")
        set(VERIFY_TEST "verify_${TEST_NAME}")
        set(TEST_IR_OUTPUT "${TEST_OUTPUT}.ll")

        add_test(
            NAME "${BUILD_IR_TEST}"
            COMMAND "$<TARGET_FILE:centc>" "${TEST_PATH}" -o "${TEST_IR_OUTPUT}"
            --emit llvm-ir
        )

        set_property(
            TEST "${BUILD_IR_TEST}" PROPERTY
            ENVIRONMENT "CENTPATH=${CMAKE_SOURCE_DIR}/lib"
        )

        add_test(
            NAME "${VERIFY_TEST}"
            COMMAND "${LLVM_OPT_EXE}" "${TEST_IR_OUTPUT}" -passes=verify
        )

        set_tests_properties(
            "${VERIFY_TEST}" PROPERTIES DEPENDS "${BUILD_IR_TEST}"
        )
    endif()
endforeach()
