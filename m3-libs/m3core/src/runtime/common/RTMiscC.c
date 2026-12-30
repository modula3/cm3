/* Copyright (C) 1990, Digital Equipment Corporation           */
/* All rights reserved.                                        */
/* See the file COPYRIGHT for a full description.              */

#ifndef INCLUDED_M3CORE_H
#include "m3core.h"
#endif

#ifdef __cplusplus
extern "C" {
#endif

/*------------------------------- byte copying ------------------------------*/

void RTMisc__Copy(ADDRESS src, ADDRESS dest, INTEGER ilen)
{
    WORD_T const len = (WORD_T)ilen; // Modula-3 lacks unsigned types, pass as signed and cast.
    memmove(dest, src, len);
}

/* Copy len bytes, as memmove does, but never part of an element: every access
   is aligned, and as wide as both addresses allow, up to 8 bytes, so that the
   hardware does it whole (a pointer's worth at a time on a 32-bit target).  A
   thread that reads an element while another copies over it then sees the old
   value or the new one.  C says nothing of how memmove moves its bytes, and
   some do move an element a byte at a time: macOS's the last bytes of a
   short block, glibc's a block of 2.  volatile keeps the C compiler from
   making the loops a call of memmove. */

#define M3_MOVE(T) (*(volatile T*)d = *(const volatile T*)s)

#define M3_UP(T)                                        \
    while (n >= sizeof(T))                              \
    {                                                   \
        M3_MOVE(T);                                     \
        s += sizeof(T); d += sizeof(T); n -= sizeof(T); \
    }

#define M3_DOWN(T)                                      \
    while (n >= sizeof(T))                              \
    {                                                   \
        s -= sizeof(T); d -= sizeof(T); n -= sizeof(T); \
        M3_MOVE(T);                                     \
    }

/* one T, if s is at an odd multiple of its size */
#define M3_UP1(T)                                       \
    if (((WORD_T)s & sizeof(T)) && n >= sizeof(T))      \
    {                                                   \
        M3_MOVE(T);                                     \
        s += sizeof(T); d += sizeof(T); n -= sizeof(T); \
    }

#define M3_DOWN1(T)                                     \
    if (((WORD_T)s & sizeof(T)) && n >= sizeof(T))      \
    {                                                   \
        s -= sizeof(T); d -= sizeof(T); n -= sizeof(T); \
        M3_MOVE(T);                                     \
    }

#define M3_ALIGNED(T) ((((WORD_T)s | (WORD_T)d) & (sizeof(T) - 1)) == 0)

void RTMisc__CopyElements(ADDRESS src, ADDRESS dest, INTEGER ilen)
{
    const char* s = (const char*)src;
    char* d = (char*)dest;
    WORD_T n = (WORD_T)ilen;
    WORD_T const x = (WORD_T)s ^ (WORD_T)d; /* how the two are out of step */

    if (x == 0 || n == 0)
        return;
    if ((WORD_T)d - (WORD_T)s >= n)
    {
        if ((x & 1) == 0) M3_UP1(UINT8)
        if ((x & 3) == 0) M3_UP1(UINT16)
        if ((x & 7) == 0) M3_UP1(UINT32)
        if (M3_ALIGNED(UINT64))
        {
            while (n >= 32)
            {
                UINT64 const a = ((const volatile UINT64*)s)[0];
                UINT64 const b = ((const volatile UINT64*)s)[1];
                UINT64 const c = ((const volatile UINT64*)s)[2];
                UINT64 const e = ((const volatile UINT64*)s)[3];
                ((volatile UINT64*)d)[0] = a;
                ((volatile UINT64*)d)[1] = b;
                ((volatile UINT64*)d)[2] = c;
                ((volatile UINT64*)d)[3] = e;
                s += 32; d += 32; n -= 32;
            }
            M3_UP(UINT64)
        }
        if (M3_ALIGNED(UINT32)) M3_UP(UINT32)
        if (M3_ALIGNED(UINT16)) M3_UP(UINT16)
        M3_UP(UINT8)
    }
    else /* dest is within the source: from the end */
    {
        s += n;
        d += n;
        if ((x & 1) == 0) M3_DOWN1(UINT8)
        if ((x & 3) == 0) M3_DOWN1(UINT16)
        if ((x & 7) == 0) M3_DOWN1(UINT32)
        if (M3_ALIGNED(UINT64)) M3_DOWN(UINT64)
        if (M3_ALIGNED(UINT32)) M3_DOWN(UINT32)
        if (M3_ALIGNED(UINT16)) M3_DOWN(UINT16)
        M3_DOWN(UINT8)
    }
}

void RTMisc__Zero(ADDRESS dest, INTEGER ilen)
{
    WORD_T const len = (WORD_T)ilen; // Modula-3 lacks unsigned types, pass as signed and cast.
    memset(dest, 0, len);
}

/*------------------------------- rounded arithmetic ------------------------*/

INTEGER RTMisc__Upper(INTEGER a, INTEGER y);

ADDRESS RTMisc__Align(ADDRESS a, INTEGER y)
{
    return (ADDRESS)RTMisc__Upper((INTEGER)a, y);
}

#ifdef __cplusplus
} /* extern "C" */
#endif
