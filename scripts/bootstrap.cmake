# This file is needed to compile a bootstrap.

# ccache is not strictly necessary for bootstrap or distribution, but
# in saves time in development.
find_program(CCACHE_PROGRAM ccache)
if(CCACHE_PROGRAM)
   set(CMAKE_C_COMPILER_LAUNCHER "${CCACHE_PROGRAM}")
   set(CMAKE_CXX_COMPILER_LAUNCHER "${CCACHE_PROGRAM}")
endif()

# Find system thread libraries.
set(THREADS_PREFER_PTHREAD_FLAG ON)
find_package(Threads REQUIRED)

# Find required system libraries for Windows builds.
if(WIN32)
   find_library(COMCTL32 comctl32 REQUIRED)
   find_library(IPHLPAPI iphlpapi REQUIRED)
   find_library(WS2_32   ws2_32   REQUIRED)
   set(win32_libs "${COMCTL32}" "${IPHLPAPI}" "${WS2_32}")
endif()

# Modula-3 procedures are extern "C".  Under ex_stack (C++ exceptions, as on
# AMD64_NT) a RAISE unwinds through them, but MSVC's default /EHsc assumes
# extern "C" functions never throw; the bootstrap cm3 then hangs unwinding
# its first exception.  Use /EHs, as NT.common does.
if(MSVC)
   string(REPLACE "/EHsc" "/EHs" CMAKE_CXX_FLAGS "${CMAKE_CXX_FLAGS}")
   if(NOT CMAKE_CXX_FLAGS MATCHES "/EHs")
      string(APPEND CMAKE_CXX_FLAGS " /EHs")
   endif()
endif()

# The Windows targets require Windows 10.  The Windows SDK that Visual C++
# uses defaults _WIN32_WINNT to the newest Windows, but mingw-w64's headers
# default lower (MSYS2: Windows 7) and then hide newer declarations, such as
# GetCurrentThreadStackLimits (Windows 8).  The *_MINGW configs' compile_c
# sets the same value for cm3's own builds.
if(MINGW)
   add_definitions(-D_WIN32_WINNT=0x0A00)
endif()
