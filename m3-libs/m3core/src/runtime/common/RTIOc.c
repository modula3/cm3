#ifdef _WIN32
/* Not printf: the C run time's stdio functions are inline in its headers,
   so using one defines it in this object, and m3core.dll would export it.
   PutLong and PutLongHex format their digits here and write them through
   RTIO.PutChars; PutE, PutF, PutG and PutBytes are not on Windows.  (p227
   and p228, which use the two, did not link.) */

#ifndef INCLUDED_M3CORE_H
#include "m3core.h"
#endif

#ifdef __cplusplus
extern "C" {
#endif

void __cdecl RTIO__PutChars(ADDRESS a, INTEGER n);

void __cdecl RTIO__PutLong(LONGINT i)
{
    char buf[24];
    int j = sizeof (buf);
    UINT64 u = (i < 0) ? (UINT64)0 - (UINT64)i : (UINT64)i;
    do { buf[--j] = (char)('0' + (int)(u % 10)); u /= 10; } while (u);
    if (i < 0) buf[--j] = '-';
    RTIO__PutChars((ADDRESS)(buf + j), (INTEGER)(sizeof (buf) - j));
}

void __cdecl RTIO__PutLongHex(LONGINT i)
{
    static const char digits[] = "0123456789abcdef";
    char buf[24];
    int j = sizeof (buf);
    UINT64 u = (UINT64)i;
    do { buf[--j] = digits[u & 15]; u >>= 4; } while (u);
    buf[--j] = 'x';
    buf[--j] = '0';
    RTIO__PutChars((ADDRESS)(buf + j), (INTEGER)(sizeof (buf) - j));
}

#ifdef __cplusplus
} /* extern C */
#endif

#else

#ifndef INCLUDED_M3CORE_H
#include "m3core.h"
#endif

#ifdef _WIN32
#define I64 "I64"
#else
#define I64 "ll"
#endif

#ifdef __cplusplus
extern "C" {
#endif

void __cdecl RTIO__Flush(void);

void __cdecl RTIO__PutE(double a)
{
    RTIO__Flush();
    printf("%e", a);
    fflush(NULL);
}

void __cdecl RTIO__PutF(double a)
{
    RTIO__Flush();
    printf("%f", a);
    fflush(NULL);
}

void __cdecl RTIO__PutG(double a)
{
    RTIO__Flush();
    printf("%g", a);
    fflush(NULL);
}

void __cdecl RTIO__PutBytes(ADDRESS addr, INTEGER icount)
{
    WORD_T const count = (WORD_T)icount; // Modula-3 lacks unsigned types, pass as signed and cast.
    unsigned char const * const p = (const unsigned char*)addr;
    char buffer[33]; /* size must be odd */
    const static char hex[] = "0123456789ABCDEF";
    WORD_T i = { 0 };
    WORD_T j = { 0 };
    
    RTIO__Flush();
    for (i = 0; i < count; ++i)
    {
        unsigned char c = p[i];
        buffer[j++] = hex[(c >> 4) & 0xF];
        buffer[j++] = hex[c & 0xF];
        if (j == (sizeof(buffer) - 1))
        {
            buffer[j++] = 0;
            printf("%s", buffer);
            j = 0;
        }
    }
    buffer[j++] = 0;
    printf("%s", buffer);
    fflush(NULL);
}

void __cdecl RTIO__PutLong(LONGINT i)
{
    RTIO__Flush();
    printf("%" I64 "d", i);
    fflush(NULL);
}

void __cdecl RTIO__PutLongHex(LONGINT i)
{
    RTIO__Flush();
    printf("0x%" I64 "x", (UINT64)i);
    fflush(NULL);
}

#ifdef __cplusplus
} /* extern C */
#endif

#endif
