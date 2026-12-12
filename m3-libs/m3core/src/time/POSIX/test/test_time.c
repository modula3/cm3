#include "TimePosixC.c"

int main()
{
    LONGREAL t0 = TimePosix__Now();
    LONGREAL t1 = TimePosix__Now();
    printf("resolution: %e\n", ClockResolution());
    printf("spacing near now: %e\n", DoubleSpacingNearNow());
    printf("grain: %e\n", TimePosix__ComputeGrain());
    printf("now: %.9f, again: %.9f\n", t0, t1);
    return 0;
}
