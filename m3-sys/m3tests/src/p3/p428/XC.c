/* C side of p428: records with padding, by value. */
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { double d; float f; } DF;
typedef struct { float f; double d; } FD;
typedef struct { DF a; } N;
typedef struct { unsigned char c; double d; } CD;
double XC_sum(DF a, FD b, N n, CD c)
{
  return a.d + 2 * a.f + 4 * b.f + 8 * b.d + 16 * n.a.d + 32 * n.a.f
         + 64 * c.d + c.c;
}
DF XC_mkdf(double d) { DF r = { d, (float)(d / 2) }; return r; }
FD XC_mkfd(double d) { FD r = { (float)(d / 2), d }; return r; }
N XC_mkn(double d) { N r = { { d, (float)(d / 2) } }; return r; }
CD XC_mkcd(double d) { CD r = { 'C', d }; return r; }
#ifdef __cplusplus
}
#endif
