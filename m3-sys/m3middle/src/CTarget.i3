(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* CTarget -- what a back end that writes C knows about C compilers and the
   target: the names a C unit must not declare, the preamble every unit
   starts with, how EXTENDED is spelled, C's float literals, the helpers
   whose C depends on the compiler (atomics, conversions of EXTENDED), and
   the alignment C gives a scalar member.  Shared by M3C (M3CG -> C) and
   MSIRToC (MSIR -> C, MSIR-design O24); target knowledge only, no code
   generation. *)

INTERFACE CTarget;

IMPORT M3ID, M3CG, Target;

PROCEDURE ReplaceName (VAR id: M3ID.T);
(* If id is a name a C unit must not declare (C's keywords and common
   macros, the compilers' and system headers' names, the preamble's own),
   replace it with "m3_" & id. *)

PROCEDURE Prefix (): REF ARRAY OF TEXT;
(* The preamble's lines, without newlines, which every unit starts with,
   before ExtendedTypedef.  Read-only. *)

PROCEDURE CPrefix (): REF ARRAY OF TEXT;
(* The part of Prefix that is target knowledge in C, without M3C's helper
   macros and C++ declarations: the preamble of a unit in plain C, which
   MSIRToC writes.  It is also valid C++, and it opens an extern "C" block
   under C++, which Suffix closes.  Read-only. *)

PROCEDURE Suffix (): REF ARRAY OF TEXT;
(* The lines that end every unit.  Read-only. *)

PROCEDURE ExtendedIsFloat128 (): BOOLEAN;
(* TRUE if EXTENDED is IEEE binary128 (_Float128) on the target, FALSE if
   it is double: Target.Extended, as the configuration's EXTENDED_FORMAT
   sets it (Target.SetExtended). *)

PROCEDURE ExtendedTypedef (): REF ARRAY OF TEXT;
(* The declarations of EXTENDED, one per element, each ending in a
   newline.  Read-only. *)

PROCEDURE AbiGuard (): TEXT;
(* The C that makes an object reference m3_abi_msir_v2, the versioned
   marker of the calling convention MSIR fixes, ending in a newline. *)

PROCEDURE CvtIntHelper (op: M3CG.ConvertOp): TEXT;
(* The helper function (m3_round, m3_trunc, m3_floor, m3_ceil) that
   converts an EXTENDED to INT64 by op, guarded so that it is defined once
   per unit. *)

PROCEDURE RoundHelper (op: M3CG.ConvertOp): TEXT;
(* The same (m3_fround, m3_ftrunc, m3_ffloor, m3_fceil) with an EXTENDED
   result, so that it has no range to exceed.  It calls the same functions
   of the C library: floor, ceil and trunc. *)

PROCEDURE SetjmpLines (): TEXT;
(* The C that declares setjmp (#include <setjmp.h>) and defines
   m3_setjmp (env), the setjmp that ex_frame calls, per C library (see
   m3core's CsetjmpC.c), each line ending in a newline. *)

PROCEDURE AtomicsHelper (): REF ARRAY OF TEXT;
(* The lines that define the m3_atomic_* and m3_fence macros.  Read-only. *)

PROCEDURE FloatLiteral (READONLY float: Target.Float): TEXT;
(* float as a C literal of its C type. *)

PROCEDURE ScalarAlign (bytes: INTEGER): INTEGER;
(* The alignment C gives a struct member that is a scalar of this many
   bytes, or a smaller one. *)

(* m3_likely (x) and m3_unlikely (x): x, a condition that usually holds, or
   usually doesn't. *)
CONST LikelyLines = ARRAY OF TEXT {
"#ifndef m3_likely",
"#if defined(__GNUC__) || defined(__clang__)",
"#define m3_likely(x) __builtin_expect(!!(x), 1)",
"#define m3_unlikely(x) __builtin_expect(!!(x), 0)",
"#else",
"#define m3_likely(x) (x)",
"#define m3_unlikely(x) (x)",
"#endif",
"#endif"};

(* m3_once (v): v, a local variable just loaded from memory, keeps its value;
   the C compiler may not load it again in place of v.  Without optimization
   gcc and clang load only where the program does. *)
CONST OnceLines = ARRAY OF TEXT {
"#ifndef m3_once",
"#if (defined(__GNUC__) || defined(__clang__)) && !defined(__OPTIMIZE__)",
"#define m3_once(v) ((void)0)",
"#elif defined(__GNUC__) || defined(__clang__)",
"#define m3_once(v) __asm__ (\"\" : \"+r\" (v))",
"#elif defined(_MSC_VER)",
"#ifdef __cplusplus",
"extern \"C\"",
"#endif",
"void _ReadWriteBarrier (void);",
"#pragma intrinsic (_ReadWriteBarrier)",
"#define m3_once(v) _ReadWriteBarrier ()",
"#else",
"#define m3_once(v) ((void)0)",
"#endif",
"#endif"};

(* For M3C, which knows from M3CG_Once which loads to keep: m3_once (T, p) is
   the T at p, whose value the C compiler must keep, and not load again: another
   thread may have changed it.  The load itself is an ordinary one; the asm,
   which is empty, may change the value for all the compiler knows.  Without
   optimization gcc and clang load only where the program does, and the asm
   would cost time and space.  Other compilers do a volatile load, as gcc and
   clang do for a floating-point type, which may not fit "r". *)
CONST OnceLoadLines = ARRAY OF TEXT {
"#define m3_once_volatile(T, p) (*(volatile T*)(p))",
"#if (defined(__GNUC__) || defined(__clang__)) && !defined(__OPTIMIZE__)",
"#define m3_once(T, p) (*(T*)(p))",
"#elif defined(__GNUC__) || defined(__clang__)",
"#define m3_once(T, p) __extension__ ({ T m3_v = *(T*)(p); __asm__ (\"\" : \"+r\" (m3_v)); m3_v; })",
"#else",
"#define m3_once(T, p) m3_once_volatile(T, p)",
"#endif"};

(* For both: the n bytes at p were just copied from memory, and the C compiler
   must use the copy, and not load from that memory again.  For
   m3_once_copy_n, n is not a constant. *)
CONST OnceCopyLines = ARRAY OF TEXT {
"#ifndef m3_once_copy",
"#if (defined(__GNUC__) || defined(__clang__)) && !defined(__OPTIMIZE__)",
"#define m3_once_copy(p, n) ((void)0)",
"#define m3_once_copy_n(p) ((void)0)",
"#elif defined(__GNUC__) || defined(__clang__)",
"#define m3_once_copy(p, n) __asm__ (\"\" : \"+m\" (*(char(*)[n])(p)))",
"#define m3_once_copy_n(p) __asm__ (\"\" : : \"r\" (p) : \"memory\")",
"#elif defined(_MSC_VER)",
"#ifdef __cplusplus",
"extern \"C\"",
"#endif",
"void _ReadWriteBarrier(void);",
"#pragma intrinsic(_ReadWriteBarrier)",
"#define m3_once_copy_n(p) do { void* volatile m3_p = (p); (void)m3_p; _ReadWriteBarrier(); } while (0)",
"#define m3_once_copy(p, n) m3_once_copy_n(p)",
"#else",
"#define m3_once_copy_n(p) do { void* volatile m3_p = (p); (void)m3_p; } while (0)",
"#define m3_once_copy(p, n) m3_once_copy_n(p)",
"#endif",
"#endif"};

END CTarget.
