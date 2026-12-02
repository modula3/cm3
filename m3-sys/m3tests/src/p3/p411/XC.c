/* C side of the EXTERNAL record test: records passed and returned by value. */
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { short x, y; } P2;            /* 4 bytes, like Win32 COORD */
typedef struct { int x, y; } P4;              /* 8 bytes, like Win32 POINT */
typedef struct { double re, im; } C2;         /* 16 bytes, two doubles */
typedef struct { long a, b, c, d; } Q4;       /* 32 bytes */
long XC_sum2(P2 p, long k) { return p.x * 1000 + p.y + k; }
long XC_sum4(long k, P4 p) { return p.x * 1000 + p.y + k; }
double XC_abs2(C2 z) { return z.re * z.re + z.im * z.im; }
long XC_sumq(Q4 q) { return q.a + q.b * 10 + q.c * 100 + q.d * 1000; }
P2 XC_mk2(short x, short y) { P2 r = { x, y }; return r; }
P4 XC_mk4(int x, int y) { P4 r = { x, y }; return r; }
C2 XC_mkc(double re, double im) { C2 r = { re, im }; return r; }
Q4 XC_mkq(long a) { Q4 r = { a, a + 1, a + 2, a + 3 }; return r; }
#ifdef __cplusplus
}
#endif
