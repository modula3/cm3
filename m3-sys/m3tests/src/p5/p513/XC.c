/* C side: records with packed fields passed and returned by value.  C has no
   type for a short at an odd byte, or a field of 12 bits: they are bytes. */
#include <string.h>
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { unsigned char a, x[2], b, c, y[2], d; } P;     /* 8 bytes */
typedef struct { unsigned char b[8]; } Q;
typedef struct { double x; unsigned char b; double y; } F;
typedef struct { unsigned char b[8], k, l, m; float r; } S;     /* 16 bytes */
static int two(const unsigned char* b)
{ unsigned short s; memcpy(&s, b, 2); return s; }
int XC_p(int j, P p, int k)
{ return j * 1000000 + k * 100000 + p.a + two(p.x) + p.b + p.c + two(p.y) + p.d; }
double XC_f(int j, F f, F g, int k)
{ return j * 1000 + k * 100 + f.x + 2 * f.y + 4 * g.x + 8 * g.y; }
int XC_s(int j, S s, int k)
{ return j * 1000000 + k * 100000 + s.k + 10 * s.l + 100 * s.m + (int)s.r; }
P XC_swap(P p, int k)
{ P r = p; memcpy(r.x, p.y, 2); memcpy(r.y, p.x, 2); r.d = (unsigned char)k; return r; }
Q XC_same(Q q, int k)
{ Q none; memset(&none, 0, sizeof(none)); return k == 7 ? q : none; }
#ifdef __cplusplus
}
#endif
