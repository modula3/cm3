/* Copyright (C) 1989, Digital Equipment Corporation        */
/* All rights reserved.                                     */
/* See the file COPYRIGHT for a full description.           */

/*
Modula-3 Time.T is LONGREAL aka double counting seconds since 1970.

Now reads clock_gettime(CLOCK_REALTIME), which returns seconds and
nanoseconds, where CLOCK_REALTIME exists (every current POSIX target);
otherwise gettimeofday, which returns microseconds (#1666).

Time.T cannot hold nanoseconds: at today's epoch (about 2^31 s) a double
resolves about 2^-22 s, a quarter of a microsecond.  Grain is therefore
the coarser of the clock's resolution (clock_getres) and the spacing of
doubles near Now, so that, as Time.i3 requires, two different values of
Now differ by at least Grain.
*/

#ifndef INCLUDED_M3CORE_H
#include "m3core.h"
#endif

#ifdef __cplusplus
extern "C" {
#endif

#undef THOUSAND /* Support concatenating multiple .c files. */
#undef MILLION  /* Support concatenating multiple .c files. */
#undef BILLION  /* Support concatenating multiple .c files. */
#define THOUSAND ((UINT64)1000)
#define MILLION (THOUSAND * THOUSAND)
#define BILLION (THOUSAND * MILLION)

#if defined(CLOCK_REALTIME)

static
LONGREAL/*Time.T*/
__cdecl
TimePosix__FromNanotime(const struct timespec* ts)
{
    return ((LONGREAL)ts->tv_sec) + ((LONGREAL)ts->tv_nsec) / (LONGREAL)BILLION;
}

LONGREAL/*Time.T*/
__cdecl
TimePosix__Now(void)
{
    struct timespec ts;
    int i;

    ZERO_MEMORY(ts);
    i = clock_gettime(CLOCK_REALTIME, &ts);
    assert(i == 0);
    return TimePosix__FromNanotime(&ts);
}

static
LONGREAL/*Time.T*/
__cdecl
ClockResolution(void)
{
    struct timespec res;
    int i;

    ZERO_MEMORY(res);
    i = clock_getres(CLOCK_REALTIME, &res);
    assert(i == 0);
    return TimePosix__FromNanotime(&res);
}

#else /* no clock_gettime: gettimeofday */

#ifdef _TIME64_T
/* OSF/1 5.1 in particular */
typedef struct timeval64 m3_timeval_t;
#define m3_gettimeofday gettimeofday64
#else
typedef struct timeval m3_timeval_t;
#define m3_gettimeofday gettimeofday
#endif

static
LONGREAL/*Time.T*/
__cdecl
TimePosix__FromMicrotime(const m3_timeval_t* tv)
/* see also TimePosix__ToUtime */
{
    return ((LONGREAL)tv->tv_sec) + ((LONGREAL)tv->tv_usec) / (LONGREAL)MILLION;
}

LONGREAL/*Time.T*/
__cdecl
TimePosix__Now(void)
{
    m3_timeval_t tv;
    int i;

    ZERO_MEMORY(tv);
    i = m3_gettimeofday(&tv, NULL);
    assert(i == 0);
    return TimePosix__FromMicrotime(&tv);
}

static
LONGREAL/*Time.T*/
__cdecl
ClockResolution(void)
{
    return 1.0 / (LONGREAL)MILLION;
}

#endif

static
LONGREAL/*Time.T*/
__cdecl
DoubleSpacingNearNow(void)
/* The difference between Now and the next larger double: the smallest
   difference two values of Now near the present can have.  volatile keeps
   an x87 from comparing in extended precision. */
{
    volatile LONGREAL now = TimePosix__Now();
    volatile LONGREAL next;
    LONGREAL spacing = 1.0 / (LONGREAL)BILLION;

    while (1)
    {
        next = now + spacing;
        if (next != now)
            return next - now;
        spacing *= 2;
    }
}

LONGREAL/*Time.T*/
__cdecl
TimePosix__ComputeGrain(void)
{
    /* Two readings res apart round to doubles that can be one spacing
       closer, so the clock contributes res - spacing; two different doubles
       are at least one spacing apart. */
    LONGREAL res = ClockResolution();
    LONGREAL spacing = DoubleSpacingNearNow();
    LONGREAL grain = res - spacing;

    if (grain < spacing)
        grain = spacing;
    if (grain > 1.0)
        grain = 1.0;
    return grain;
}

#ifdef __cplusplus
} /* extern C */
#endif
