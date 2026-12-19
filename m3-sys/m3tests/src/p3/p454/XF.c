/* C side of XF.i3: records holding floats in arrays, by value. */
#include <stdint.h>
#ifdef __cplusplus
extern "C" {
#endif

typedef struct { intptr_t n; float v[2]; } V2;
typedef struct { float v[4]; } F4;
typedef struct { float a, b; } AB;
typedef struct { AB p[2]; } PA;
typedef struct { double d[2]; } D2;

double XF_sumv2 (V2 a) { return (double)a.n + a.v[0] + a.v[1]; }
V2 XF_mkv2 (intptr_t n, float x) { V2 r; r.n = n; r.v[0] = x; r.v[1] = x * 2.0f; return r; }
float XF_sumf4 (F4 a) { return a.v[0] + a.v[1] + a.v[2] + a.v[3]; }
PA XF_scalepa (PA a, float k)
{
  int i;
  for (i = 0; i < 2; i++) { a.p[i].a *= k; a.p[i].b *= k; }
  return a;
}
D2 XF_swapd2 (D2 a) { D2 r; r.d[0] = a.d[1]; r.d[1] = a.d[0]; return r; }

static F4 combine (V2 a, F4 b, PA c)
{
  F4 r;
  r.v[0] = (float)a.n + a.v[0];
  r.v[1] = a.v[1] + b.v[0];
  r.v[2] = b.v[3] + c.p[0].a / 10.0f;
  r.v[3] = c.p[1].b / 10.0f;
  return r;
}

F4 XF_roundtrip (V2 a, F4 b, PA c) { return combine (a, b, c); }
#ifdef __cplusplus
}
#endif
