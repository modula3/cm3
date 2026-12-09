/* C side of p427. */
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { int x, y; } P4;
int XC_byval(P4 p) { return p.x + p.y; }
P4 XC_mk(int x) { P4 r = { x, x + 1 }; return r; }
int XC_byref(P4 *p) { return p->x * p->y; }
int XC_scalar(int x) { return x + 1; }
int XC_sum4(const int *a) { return a[0] + a[1] + a[2] + a[3]; }
#ifdef __cplusplus
}
#endif
