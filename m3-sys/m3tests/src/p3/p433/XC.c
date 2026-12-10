/* C side of p433.  Only the addresses of these are taken, except mk4. */
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { int x, y; } P4;
long XC_sum4(long k, P4 p) { return p.x * 1000 + p.y + k; }
P4 XC_mk4(int x, int y) { P4 r; r.x = x; r.y = y; return r; }
long XC_suma(int *a) { return a[0] + a[1] * 10 + a[2] * 100 + a[3] * 1000; }
long XC_sums(unsigned long *s) { return (long)(s[0] & 0xff); }
long XC_meth(void *self, P4 p) { (void)self; return p.x + p.y; }
long XC_methok(void *self, P4 *p) { (void)self; return p->x + p->y; }
#ifdef __cplusplus
}
#endif
