# Needed to compile bootstrap.
add_library(msir STATIC)
target_link_libraries(msir PUBLIC m3middle)
include(sources.lst)
target_sources(msir PRIVATE ${cm3_SOURCES})
