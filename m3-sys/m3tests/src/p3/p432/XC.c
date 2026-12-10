/* C side of p432: a fixed array and a wide set passed to C, which takes
   them as pointers, and a struct holding an array, which C takes by
   value. */
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { int e[4]; } A4S;
long XC_suma(const int a[4]) { return a[0] + a[1] * 10 + a[2] * 100 + a[3] * 1000; }
long XC_sumas(A4S a) { return a.e[0] + a.e[1] * 10 + a.e[2] * 100 + a.e[3] * 1000; }
/* The set's bits 0..7 and 64..71, whatever the word size (little-endian). */
long XC_sumset(const unsigned char *s) { return s[0] + s[8] * 1000; }
#ifdef __cplusplus
}
#endif
