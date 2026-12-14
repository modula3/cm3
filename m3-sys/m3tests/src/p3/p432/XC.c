/* C side of p432: a fixed array and a wide set passed to C, which takes
   them as pointers, and a struct holding an array, which C takes by
   value. */
#include <stddef.h>
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { int e[4]; } A4S;
long XC_suma(const int a[4]) { return a[0] + a[1] * 10 + a[2] * 100 + a[3] * 1000; }
long XC_sumas(A4S a) { return a.e[0] + a.e[1] * 10 + a.e[2] * 100 + a.e[3] * 1000; }
/* A set is an array of words, its element i the bit i MOD n of word i DIV n,
   n the bits in a word, numbered as Word numbers them, so the byte that
   holds elements 0..7 depends on the byte order.  Elements first..first+7. */
static long SetByte(const size_t *s, unsigned first)
{ const unsigned n = 8 * sizeof (size_t); return (long)((s[first / n] >> (first % n)) & 0xFF); }
long XC_sumset(const size_t *s) { return SetByte(s, 0) + SetByte(s, 64) * 1000; }
#ifdef __cplusplus
}
#endif
