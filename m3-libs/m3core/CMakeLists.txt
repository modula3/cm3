# Needed to compile bootstrap.
add_library(m3core STATIC)
target_include_directories(m3core INTERFACE "${CMAKE_CURRENT_SOURCE_DIR}")
target_link_libraries(m3core PUBLIC ${win32_libs})
# AMD64_LINUX: quadmath for 128-bit EXTENDED, and libunwind for the ex_stack
# runtime's stack walker (RTStackC.c), as SYSTEM_LIBS{"UNWIND"} in the config.
if(M3Target STREQUAL "AMD64_LINUX")
target_link_libraries(m3core quadmath unwind-x86_64 unwind)
endif()
include(sources.lst)
target_sources(m3core PRIVATE ${cm3_SOURCES})
# RTStackC.c uses C++ exceptions (throw) on ex_stack targets; force C++ compilation.
if(M3Target STREQUAL "AMD64_LINUX" OR M3Target STREQUAL "AMD64_DARWIN" OR M3Target STREQUAL "ARM64_DARWIN")
if(EXISTS "${CMAKE_CURRENT_SOURCE_DIR}/RTStackC.c")
set_source_files_properties(RTStackC.c PROPERTIES LANGUAGE CXX)
endif()
endif()
