#if !defined(_MSC_VER) && !defined(__cdecl)
#define __cdecl /* nothing */
#endif

#ifdef __cplusplus
extern "C"
{
#endif

// Written at build time by version.quake.
extern const char Version__CreatedUTC[];

const char*
__cdecl
Version__Created(void); // declare for gcc/clang

// The time cm3 was built, in UTC, as YYYY-MM-DD hh:mm:ssZ.
const char*
__cdecl
Version__Created(void)
{
    return Version__CreatedUTC;
}

#ifdef __cplusplus
} // extern "C"
#endif
