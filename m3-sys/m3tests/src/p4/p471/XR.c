/* C side of p471: records of each size and member class the s390x
   convention places differently, by value through EXTERNAL procedures. */
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { char a; } R1;
typedef struct { short a; } R2;
typedef struct { char a, b, c; } R3;
typedef struct { int a; } R4;
typedef struct { char a[5]; } R5;
typedef struct { short a, b, c; } R6;
typedef struct { int a, b; } R8;
typedef struct { float f; } RF;
typedef struct { double d; } RD;
typedef struct { RF x; } RN;
typedef struct { float a[1]; } RA;
typedef struct { float a, b; } FF;
typedef struct { float f; char c; } FC;
typedef struct { long a, b; } R16;
R1 XR_r1(R1 x, int k) { x.a += k; return x; }
R2 XR_r2(R2 x, int k) { x.a += k; return x; }
R3 XR_r3(R3 x, int k) { x.a += k; x.b += 2 * k; x.c += 3 * k; return x; }
R4 XR_r4(R4 x, int k) { x.a += k; return x; }
R5 XR_r5(R5 x, int k) { int i; for (i = 0; i < 5; i++) x.a[i] += (i + 1) * k; return x; }
R6 XR_r6(R6 x, int k) { x.a += k; x.b += 2 * k; x.c += 3 * k; return x; }
R8 XR_r8(R8 x, int k) { x.a += k; x.b += 2 * k; return x; }
RF XR_rf(RF x, int k) { x.f += k; return x; }
RD XR_rd(RD x, int k) { x.d += k; return x; }
RN XR_rn(RN x, int k) { x.x.f += k; return x; }
RA XR_ra(RA x, int k) { x.a[0] += k; return x; }
FF XR_ff(FF x, int k) { x.a += k; x.b += 2 * k; return x; }
FC XR_fc(FC x, int k) { x.f += k; x.c += 2 * k; return x; }
R16 XR_r16(R16 x, int k) { x.a += k; x.b += 2 * k; return x; }
double XR_many(R1 a, R2 b, signed char i, R3 c, R4 d, R5 e, double x, R6 f,
               R8 g, RF h, RD j, unsigned short u, RN l, RA m, FF n, FC o,
               float y, R16 p)
{
  double s = 0;
  int k;
  s += a.a;  s += 10 * b.a;  s += 100 * i;  s += c.a + 2 * c.b + 3 * c.c;
  s += 1000 * d.a;
  for (k = 0; k < 5; k++) s += (k + 1) * e.a[k];
  s += x;  s += f.a + 2 * f.b + 3 * f.c;  s += g.a + 2 * g.b;  s += h.f;
  s += j.d;  s += u;  s += l.x.f;  s += m.a[0];  s += n.a + 2 * n.b;
  s += o.f + 2 * o.c;  s += y;  s += p.a + 2 * p.b;
  return s;
}
#ifdef __cplusplus
}
#endif
