# Needed to compile bootstrap.
add_library(m3core STATIC)
target_include_directories(m3core INTERFACE "${CMAKE_CURRENT_SOURCE_DIR}")
target_link_libraries(m3core PUBLIC ${win32_libs})
# m3core's ex_stack runtime (C++ exceptions) has RTExStackCpp.cpp; an
# ex_frame m3core (as in a plain C bootstrap, MSIR-design O24 step 7d) has
# neither it nor the libunwind walker, and its RTStackC.c is the
# _Unwind_Backtrace walker's, in C.
if(EXISTS "${CMAKE_CURRENT_SOURCE_DIR}/RTExStackCpp.cpp")
set(m3core_ex_stack TRUE)
else()
set(m3core_ex_stack FALSE)
endif()
# AMD64_LINUX: quadmath for 128-bit EXTENDED, and libunwind for the ex_stack
# runtime's stack walker (RTStackC.c), as SYSTEM_LIBS{"UNWIND"} in the config.
if(M3Target STREQUAL "AMD64_LINUX")
if(m3core_ex_stack)
target_link_libraries(m3core quadmath unwind-x86_64 unwind)
else()
target_link_libraries(m3core quadmath)
endif()
endif()
# A C-only bootstrap links with the C driver, which, unlike the C++ driver,
# does not bring libm in (MSIR-design O24 step 7d).  The plain signature, as
# AMD64_LINUX's above: CMake refuses the two signatures together.
get_property(m3core_languages GLOBAL PROPERTY ENABLED_LANGUAGES)
if(UNIX AND NOT APPLE AND NOT "CXX" IN_LIST m3core_languages)
target_link_libraries(m3core m)
endif()
include(sources.lst)
target_sources(m3core PRIVATE ${cm3_SOURCES})
# RTStackC.c uses C++ exceptions (throw) on ex_stack targets; force C++ compilation.
if(m3core_ex_stack AND (M3Target STREQUAL "AMD64_LINUX" OR M3Target STREQUAL "AMD64_DARWIN" OR M3Target STREQUAL "ARM64_DARWIN"))
if(EXISTS "${CMAKE_CURRENT_SOURCE_DIR}/RTStackC.c")
set_source_files_properties(RTStackC.c PROPERTIES LANGUAGE CXX)
endif()
endif()
