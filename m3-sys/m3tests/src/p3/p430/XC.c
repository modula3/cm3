/* C side of p430: what #1655's errors leave alone. */
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { int x, y; } P4;
long XC_sum4(long k, P4 p) { return p.x * 1000 + p.y + k; }
P4 XC_mk4(int x, int y) { P4 r; r.x = x; r.y = y; return r; }
long XC_sum4c(long k, P4 p) { return p.x * 100 + p.y + k; }
long XC_scalar(long n) { return n * 2; }
long XC_byref(P4 *p) { return p->x + p->y; }
long XC_callback(long (*f)(long)) { return f(20); }
long XC_callback_ref(long (*f)(P4 *)) { P4 p; p.x = 7; p.y = 8; return f(&p); }
#ifdef __cplusplus
}
#endif
