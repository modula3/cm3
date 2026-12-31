/* C side of p426: records by value through EXTERNAL procedures, of the
   shapes the C conventions treat differently. */
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { float a, b, c; } F3;
typedef struct { float a, b, c, d; } F4;
typedef struct { long a; double d; } LD;
typedef struct { float f; int i; } FI;
typedef struct { char a, b, c; } C3;
typedef struct { double d; float f; } DF;
typedef struct { double re, im; } C2;
typedef struct { long a, b, c; } L3;
double XC_all(F3 x, LD y, FI z, C3 w, DF v, F4 u)
{
  return x.a + 2 * x.b + 4 * x.c + 8 * y.a + 16 * y.d + 32 * z.f + 64 * z.i
       + 128 * w.a + 256 * w.b + 512 * w.c + 1024 * v.d + 2048 * v.f
       + 4096 * u.a + 8192 * u.b + 16384 * u.c + 32768 * u.d;
}
LD XC_ld(long a, double d) { LD r = { a, d }; return r; }
C3 XC_c3(int a) { C3 r = { (char)a, (char)(a + 1), (char)(a + 2) }; return r; }
DF XC_df(double d) { DF r = { d, (float)(d / 2) }; return r; }
F3 XC_f3(float a) { F3 r = { a, a + 1, a + 2 }; return r; }
F4 XC_f4(float a) { F4 r = { a, a + 1, a + 2, a + 3 }; return r; }
long XC_ints(long a, long b, long c, long d, long e, LD y)
{ return a + 10 * b + 100 * c + 1000 * d + 10000 * e + 100000 * y.a + (long)y.d; }
double XC_dbls(double a, double b, double c, double d, double e, double f,
               double g, C2 z, double h)
{ return a + 2 * b + 3 * c + 4 * d + 5 * e + 6 * f + 7 * g + 8 * z.re + 9 * z.im + 10 * h; }
L3 XC_l3(L3 x, long k) { L3 r = { x.a + k, x.b + k, x.c + k }; return r; }
int XC_check(L3 x) { return x.a == 1 && x.b == 2 && x.c == 3; }
#ifdef __cplusplus
}
#endif
