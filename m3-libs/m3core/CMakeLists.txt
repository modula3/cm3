# Needed to compile bootstrap.
add_library(m3core STATIC)
target_include_directories(m3core INTERFACE "${CMAKE_CURRENT_SOURCE_DIR}")
target_link_libraries(m3core PUBLIC ${win32_libs})
# AMD64_LINUX: quadmath for 128-bit EXTENDED
if(M3Target STREQUAL "AMD64_LINUX")
target_link_libraries(m3core quadmath)
endif()
include(sources.lst)
target_sources(m3core PRIVATE ${cm3_SOURCES})
# RTStackC.c uses C++ exceptions (throw) on ex_stack targets; set C++ compilation.
if(M3Target STREQUAL "AMD64_LINUX" OR M3Target STREQUAL "AMD64_DARWIN" OR M3Target STREQUAL "ARM64_DARWIN")
if(EXISTS "${CMAKE_CURRENT_SOURCE_DIR}/RTStackC.c")
set_source_files_properties(RTStackC.c PROPERTIES LANGUAGE CXX)
endif()
endif()
