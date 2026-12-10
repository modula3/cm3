/* C side of the record layout test (p431): the size, alignment and field
   offsets of C structs, as this target's C compiler lays them out. */
#include <stddef.h>
#ifndef __cplusplus
#include <stdbool.h>
#endif
#ifdef __cplusplus
extern "C" {
#endif

typedef struct { int size, align, n; int off[8]; } Info;

typedef struct { char c; double d; } S1;
typedef struct { char c; long long l; } S2;
typedef struct { char a; short b; int c; char d; } S3;
typedef struct { float f; double d; char c; } S4;
typedef struct { void *p; char c; } S5;
typedef struct { char a[3]; int i; } S6;
typedef struct { short s; S1 inner; char c; } S7;
typedef struct { float x, y, z; } S8;
typedef struct { long l; char c; } S9;
typedef struct { int (*f)(int); char c; } S10;
typedef struct { unsigned char b[5]; } S11;
typedef struct { double d; int i; } S12;
typedef struct { char c; float f; } S13;
typedef struct { unsigned char a; unsigned long long b; unsigned short c; unsigned int d; } S14;
typedef struct { S8 pts[2]; char c; } S15;
typedef struct { short s; char c; } S16;
typedef struct { char c; bool b; unsigned char x; int i; bool e; } S17;

/* A type's alignment is the offset of a field of that type after a char.
   The helper structs are declared here, as C++ (which may compile this
   file) does not allow a struct to be defined inside offsetof. */
#define AL(T) typedef struct { char c; T t; } A_##T;
AL(S1) AL(S2) AL(S3) AL(S4) AL(S5) AL(S6) AL(S7) AL(S8)
AL(S9) AL(S10) AL(S11) AL(S12) AL(S13) AL(S14) AL(S15) AL(S16) AL(S17)
#define HEAD(T, k) out->size = (int) sizeof (T); \
                   out->align = (int) offsetof (A_##T, t); out->n = k
#define OFF(T, i, f) out->off[i] = (int) offsetof (T, f)

void XL_info (int which, Info *out)
{
  switch (which) {
  case 1:  HEAD (S1, 2);  OFF (S1, 0, c); OFF (S1, 1, d); break;
  case 2:  HEAD (S2, 2);  OFF (S2, 0, c); OFF (S2, 1, l); break;
  case 3:  HEAD (S3, 4);  OFF (S3, 0, a); OFF (S3, 1, b); OFF (S3, 2, c); OFF (S3, 3, d); break;
  case 4:  HEAD (S4, 3);  OFF (S4, 0, f); OFF (S4, 1, d); OFF (S4, 2, c); break;
  case 5:  HEAD (S5, 2);  OFF (S5, 0, p); OFF (S5, 1, c); break;
  case 6:  HEAD (S6, 2);  OFF (S6, 0, a); OFF (S6, 1, i); break;
  case 7:  HEAD (S7, 3);  OFF (S7, 0, s); OFF (S7, 1, inner); OFF (S7, 2, c); break;
  case 8:  HEAD (S8, 3);  OFF (S8, 0, x); OFF (S8, 1, y); OFF (S8, 2, z); break;
  case 9:  HEAD (S9, 2);  OFF (S9, 0, l); OFF (S9, 1, c); break;
  case 10: HEAD (S10, 2); OFF (S10, 0, f); OFF (S10, 1, c); break;
  case 11: HEAD (S11, 1); OFF (S11, 0, b); break;
  case 12: HEAD (S12, 2); OFF (S12, 0, d); OFF (S12, 1, i); break;
  case 13: HEAD (S13, 2); OFF (S13, 0, c); OFF (S13, 1, f); break;
  case 14: HEAD (S14, 4); OFF (S14, 0, a); OFF (S14, 1, b); OFF (S14, 2, c); OFF (S14, 3, d); break;
  case 15: HEAD (S15, 2); OFF (S15, 0, pts); OFF (S15, 1, c); break;
  case 16: HEAD (S16, 2); OFF (S16, 0, s); OFF (S16, 1, c); break;
  case 17: HEAD (S17, 5); OFF (S17, 0, c); OFF (S17, 1, b); OFF (S17, 2, x); OFF (S17, 3, i); OFF (S17, 4, e); break;
  default: out->size = 0; out->align = 0; out->n = 0; break;
  }
}

#ifdef __cplusplus
}
#endif
