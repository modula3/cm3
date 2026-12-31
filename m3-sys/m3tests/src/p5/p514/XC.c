/* C side: small records with REALs, LONGREALs and packed fields, by value.
   A byte that holds bits is an unsigned char: b's bits in E are the low ones
   on a little-endian machine, the high ones on a big-endian one. */
#ifdef __cplusplus
extern "C" {
#endif
typedef unsigned char U;
typedef struct { double x; U b; } D;
typedef struct { U b; double x; } E;
typedef struct { float r; U b; double x; } G;
typedef struct { U ab, c, d, e; } H;
typedef struct { int n; G h; } N;
typedef struct { U k, l; float r; } I;
typedef struct { I a[2]; } A;
static int one = 1;
static int low(int b, int n) { return *(char*)&one ? b & ((1 << n) - 1) : b >> (8 - n); }
static U put(int v, int n) { return (U)(*(char*)&one ? v : v << (8 - n)); }
double XC_d(D d, int k, double z) { return d.x + 10 * low(d.b, 5) + 1000 * k + 10000 * z; }
double XC_e(int k, E e, double z) { return e.x + 10 * low(e.b, 5) + 1000 * k + 10000 * z; }
double XC_g(G g, int k, double z) { return g.x + 10 * low(g.b, 3) + 100 * g.r + 1000 * k + 10000 * z; }
int XC_h(H h, int k) { return h.c + 1000 * h.d + 1000000 * low(h.e, 3) + 10000000 * k; }
double XC_n(N n, int k) { return n.n + 10 * XC_g(n.h, k, 0.0); }
double XC_a(A a, int k)
{ return a.a[0].k + 10 * low(a.a[0].l, 3) + 100 * a.a[0].r
       + 1000 * a.a[1].k + 10000 * low(a.a[1].l, 3) + 100000 * a.a[1].r + 1000000 * k; }
double XC_many(D a, D b, D c, D d, D e)
{ return a.x + 10 * b.x + 100 * c.x + 1000 * d.x + 10000 * e.x
       + 100000.0 * (low(a.b, 5) + low(b.b, 5) + low(c.b, 5) + low(d.b, 5) + 10 * low(e.b, 5)); }
D XC_mkd(double x, int b) { D d; d.x = x; d.b = put(b, 5); return d; }
E XC_mke(double x, int b) { E e; e.x = x; e.b = put(b, 5); return e; }
G XC_mkg(double x, int b) { G g; g.x = x; g.r = (float)(x + 1); g.b = put(b, 3); return g; }
H XC_mkh(H h, int b) { H r = h; r.c = h.d; r.d = h.c; r.e = put(b, 3); return r; }
A XC_mka(A a) { A r; r.a[0] = a.a[1]; r.a[1] = a.a[0]; return r; }
#ifdef __cplusplus
}
#endif
