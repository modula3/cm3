/* RTIO.PutE, PutF and PutG: C formats the number, and RTIO.PutChars writes it,
   so that it goes where the rest of RTIO's output goes, and in order.

   They are not on Windows.  The C run time's stdio functions are inline in its
   headers there, so using one defines it in this object, and m3core.dll would
   export it. */

#ifndef INCLUDED_M3CORE_H
#include "m3core.h"
#endif

#ifndef _WIN32

#ifdef __cplusplus
extern "C" {
#endif

void RTIO__PutChars(ADDRESS a, INTEGER n);

static void PutDouble(const char* format, double a)
{
    char buf[400]; /* "%f" of the largest double takes 317. */
    int const n = snprintf(buf, sizeof (buf), format, a);
    RTIO__PutChars((ADDRESS)buf, n);
}

void RTIO__PutE(double a)
{
    PutDouble("%e", a);
}

void RTIO__PutF(double a)
{
    PutDouble("%f", a);
}

void RTIO__PutG(double a)
{
    PutDouble("%g", a);
}

#ifdef __cplusplus
} /* extern C */
#endif

#endif
