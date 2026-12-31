/* C side of p430: what #1655's errors leave alone.

   The functions that Modula-3 calls through procedure values, and the
   procedure values C calls, are stated with the C types Modula-3's C back
   ends give them: Ctypes.long as INT64 (long long) or INT32 (int), by its
   width, and an address (a VAR record, an array by value) as ADDRESS
   (char *).  clang's -fsanitize=function checks a call through a pointer
   against the callee's own function type, in which long and long long, or
   P4 * and char *, differ. */
#include <limits.h>
#ifdef __cplusplus
extern "C" {
#endif
#if LONG_MAX > 2147483647
typedef long long m3_long;
#else
typedef int m3_long;
#endif
typedef struct { int x, y; } P4;
m3_long XC_sum4(m3_long k, P4 p) { return p.x * 1000 + p.y + k; }
P4 XC_mk4(int x, int y) { P4 r; r.x = x; r.y = y; return r; }
m3_long XC_sum4c(m3_long k, P4 p) { return p.x * 100 + p.y + k; }
m3_long XC_scalar(m3_long n) { return n * 2; }
m3_long XC_byref(char *a) { P4 *p = (P4 *)a; return p->x + p->y; }
m3_long XC_callback(m3_long (*f)(m3_long)) { return f(20); }
m3_long XC_callback_ref(m3_long (*f)(char *)) { P4 p; p.x = 7; p.y = 8; return f((char *)&p); }
m3_long XC_suma(char *x) { int *a = (int *)x; return a[0] + a[1] * 10 + a[2] * 100 + a[3] * 1000; }
m3_long XC_sums(char *x) { unsigned long *s = (unsigned long *)x; return (m3_long)(s[0] & 0xff); }
m3_long XC_callback_arr(m3_long (*f)(char *)) { int a[4] = { 1, 2, 3, 4 }; return f((char *)a); }
#ifdef __cplusplus
}
#endif
