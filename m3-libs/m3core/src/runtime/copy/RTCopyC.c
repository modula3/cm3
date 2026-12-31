/* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. */

/* RTMisc.CopyElements and RTMisc.ZeroElements */

#ifndef INCLUDED_M3CORE_H
#include "m3core.h"
#endif

#ifdef __cplusplus
extern "C" {
#endif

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

/* The words of a block, s and d both aligned to 8, leaving n < 8.  This is
   the loop for arrays of references.  It is written out where most programs
   run: a C compiler does not pair volatile accesses.  Each 8 bytes of ldp
   and stp are moved whole, as those of ldr and str are. */
#if defined(__aarch64__) && (defined(__GNUC__) || defined(__clang__))
#define M3_UP_WORDS                                     \
    {                                                   \
        UINT64 a, b, c, e;                              \
        __asm__ volatile(                               \
            "subs %2, %2, #32\n\t"                      \
            "b.lo 2f\n"                                 \
            "1:\tldp %3, %4, [%0], #16\n\t"             \
            "ldp %5, %6, [%0], #16\n\t"                 \
            "subs %2, %2, #32\n\t"                      \
            "stp %3, %4, [%1], #16\n\t"                 \
            "stp %5, %6, [%1], #16\n\t"                 \
            "b.hs 1b\n"                                 \
            "2:\ttbz %2, #4, 3f\n\t"                    \
            "ldp %3, %4, [%0], #16\n\t"                 \
            "stp %3, %4, [%1], #16\n"                   \
            "3:\ttbz %2, #3, 4f\n\t"                    \
            "ldr %3, [%0], #8\n\t"                      \
            "str %3, [%1], #8\n"                        \
            "4:\tand %2, %2, #7"                        \
            : "+r"(s), "+r"(d), "+r"(n),                \
              "=&r"(a), "=&r"(b), "=&r"(c), "=&r"(e)    \
            : : "cc", "memory");                        \
    }
#elif defined(__x86_64__) && !defined(__ILP32__) && (defined(__GNUC__) || defined(__clang__))
#define M3_UP_WORDS                                     \
    {                                                   \
        UINT64 a, b;                                    \
        __asm__ volatile(                               \
            "subq $32, %2\n\t"                          \
            "jb 2f\n"                                   \
            "1:\tmovq (%0), %3\n\t"                     \
            "movq 8(%0), %4\n\t"                        \
            "movq %3, (%1)\n\t"                         \
            "movq %4, 8(%1)\n\t"                        \
            "movq 16(%0), %3\n\t"                       \
            "movq 24(%0), %4\n\t"                       \
            "movq %3, 16(%1)\n\t"                       \
            "movq %4, 24(%1)\n\t"                       \
            "addq $32, %0\n\t"                          \
            "addq $32, %1\n\t"                          \
            "subq $32, %2\n\t"                          \
            "jae 1b\n"                                  \
            "2:\taddq $32, %2\n\t"                      \
            "3:\tsubq $8, %2\n\t"                       \
            "jb 4f\n\t"                                 \
            "movq (%0), %3\n\t"                         \
            "movq %3, (%1)\n\t"                         \
            "addq $8, %0\n\t"                           \
            "addq $8, %1\n\t"                           \
            "jmp 3b\n"                                  \
            "4:\taddq $8, %2"                           \
            : "+r"(s), "+r"(d), "+r"(n),                \
              "=&r"(a), "=&r"(b)                        \
            : : "cc", "memory");                        \
    }
#else
#define M3_UP_WORDS                                     \
    while (n >= 32)                                     \
    {                                                   \
        UINT64 const a = ((const volatile UINT64*)s)[0]; \
        UINT64 const b = ((const volatile UINT64*)s)[1]; \
        UINT64 const c = ((const volatile UINT64*)s)[2]; \
        UINT64 const e = ((const volatile UINT64*)s)[3]; \
        ((volatile UINT64*)d)[0] = a;                   \
        ((volatile UINT64*)d)[1] = b;                   \
        ((volatile UINT64*)d)[2] = c;                   \
        ((volatile UINT64*)d)[3] = e;                   \
        s += 32; d += 32; n -= 32;                      \
    }
#endif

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
            M3_UP_WORDS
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

#define M3_ZERO1(T)                                     \
    if (((WORD_T)d & sizeof(T)) && n >= sizeof(T))      \
    {                                                   \
        *(volatile T*)d = 0;                            \
        d += sizeof(T); n -= sizeof(T);                 \
    }

/* Zero len bytes, never part of an element, as above. */
void RTMisc__ZeroElements(ADDRESS dest, INTEGER ilen)
{
    char* d = (char*)dest;
    WORD_T n = (WORD_T)ilen;

    M3_ZERO1(UINT8)
    M3_ZERO1(UINT16)
    M3_ZERO1(UINT32)
    for (; n >= sizeof(UINT64) && ((WORD_T)d & 7) == 0; d += sizeof(UINT64), n -= sizeof(UINT64))
        *(volatile UINT64*)d = 0;
    if (n >= sizeof(UINT32) && ((WORD_T)d & 3) == 0)
    {
        *(volatile UINT32*)d = 0;
        d += sizeof(UINT32); n -= sizeof(UINT32);
    }
    if (n >= sizeof(UINT16) && ((WORD_T)d & 1) == 0)
    {
        *(volatile UINT16*)d = 0;
        d += sizeof(UINT16); n -= sizeof(UINT16);
    }
    for (; n != 0; ++d, --n)
        *(volatile UINT8*)d = 0;
}

#ifdef __cplusplus
} /* extern "C" */
#endif
