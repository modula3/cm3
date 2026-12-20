/* C side of p427.

   The functions that Modula-3 calls through procedure values are stated
   with the C types Modula-3's C back ends give them: an address (a VAR
   record, an array by value) as ADDRESS (char *).  clang's
   -fsanitize=function checks a call through a pointer against the
   callee's own function type, in which P4 * and char * differ. */
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { int x, y; } P4;
int XC_byval(P4 p) { return p.x + p.y; }
P4 XC_mk(int x) { P4 r = { x, x + 1 }; return r; }
int XC_byref(char *a) { P4 *p = (P4 *)a; return p->x * p->y; }
int XC_scalar(int x) { return x + 1; }
int XC_sum4(char *x) { const int *a = (const int *)x; return a[0] + a[1] + a[2] + a[3]; }
#ifdef __cplusplus
}
#endif
