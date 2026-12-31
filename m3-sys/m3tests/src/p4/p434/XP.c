#ifndef _WIN32
#define __stdcall
#endif
/* C side of p434: records to and from C with __cdecl and __stdcall. */
#include <stddef.h>
#ifdef __cplusplus
extern "C" {
#endif
typedef struct { unsigned char a; } B1;
typedef struct { unsigned char a, b; } B2;
typedef struct { unsigned char a, b, c; } B3;
typedef struct { short a, b, c; } S6;
typedef struct { short x, y; } P2;
typedef struct { int x, y; } P4;
typedef struct { double d; } D1;
typedef struct { float a, b; } F2;
typedef struct { int i, j; double d; } ID;
B1 XP_mk1(int a) { B1 r; r.a = (unsigned char)a; return r; }
B2 XP_mk2(int a, int b) { B2 r; r.a = (unsigned char)a; r.b = (unsigned char)b; return r; }
B3 XP_mk3(int a) { B3 r; r.a = (unsigned char)a; r.b = (unsigned char)(a + 1); r.c = (unsigned char)(a + 2); return r; }
S6 XP_mk6(int a) { S6 r; r.a = (short)a; r.b = (short)(a + 1); r.c = (short)(a + 2); return r; }
P2 XP_mkp2(int x, int y) { P2 r; r.x = (short)x; r.y = (short)y; return r; }
P4 XP_mkp4(int x, int y) { P4 r; r.x = x; r.y = y; return r; }
D1 XP_mkd(double d) { D1 r; r.d = d; return r; }
F2 XP_mkf(float a, float b) { F2 r; r.a = a; r.b = b; return r; }
ID XP_mkid(int i, double d) { ID r; r.i = i; r.j = i + 1; r.d = d; return r; }
long XP_small(B1 a, B2 b, B3 c, S6 d, int k)
{ return a.a + b.a * 10 + b.b * 100 + c.a * 1000 + c.c * 10000 + d.c * 100000 + k * 1000000; }
double XP_sumid(int k, ID r, int m) { return k + r.i * 10 + r.j * 100 + r.d + m * 1000; }
double XP_sumd(D1 a, F2 b) { return a.d + b.a * 10 + b.b * 100; }
long XP_sump4(P4 p) { return p.x * 1000 + p.y; }
/* A set is an array of words, its element i the bit i MOD n of word i DIV n,
   n the bits in a word, numbered as Word numbers them, whatever the byte
   order.  Elements first..first+7. */
static long SetByte(const size_t *s, unsigned first)
{ const unsigned n = 8 * sizeof (size_t); return (long)((s[first / n] >> (first % n)) & 0xFF); }
long XP_suma(int k, const int a[4], const size_t *s) { return k + a[0] + a[3] * 10 + SetByte(s, 0) * 100 + SetByte(s, 64) * 1000; }
P4 __stdcall XP_mkp4s(int x, int y) { P4 r; r.x = x; r.y = y; return r; }
B1 __stdcall XP_mk1s(int a) { B1 r; r.a = (unsigned char)a; return r; }
long __stdcall XP_sumas(const int a[4], int k) { return a[0] + a[1] * 10 + a[2] * 100 + a[3] * 1000 + k; }
long __stdcall XP_sump4s(int k, P4 p) { return p.x * 1000 + p.y + k; }
#ifdef __cplusplus
}
#endif
