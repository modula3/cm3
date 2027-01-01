(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

MODULE CTarget;

IMPORT M3ID, Target, TFloat, Text, IntIntTbl;
FROM M3CG IMPORT ConvertOp;

CONST ReservedWords = ARRAY OF TEXT{
(* avoid using these identifiers for function names, local variables, parameter names, etc. *)
"assert",
"ALPHA",
"AMD64",
"ARM",
"ARM32",
"ARM64",
"CHAR", (* conflicts with windows.h *)
"DBG",
"NDEBUG",
"NULL", (* NULL occurs in elego\m3msh\src\M3MiniShell.m3 *)
"RISCV",
"RISCV32",
"RISCV64",
"STRUCT",
"DOTDOTDOT",
"INT8",
"INT16",
"INT32",
"INT64",
"UINT8",
"UINT16",
"UINT32",
"UINT64",
"_Float128",
(* TODO fill in more strings here like INT8, STRUCT that we use,
so i.e. they can be used for parameter, local, field names *)
(*
"_ANSI_SOURCE",
"_CHAR_UNSIGNED",
"_CLR_VER",
"_CPPRTTI",
"_CPPUNWIND",
"_DARWIN_C_SOURCE",
"_DEBUG",
"_DLL",
"_INTEGRAL_MAX_BITS",
"_MANAGED",
"_MSC_EXTENSIONS",
"_MSC_VER",
"_MT",
"_M_ALPHA",
"_M_CEE",
"_M_CEE_PURE",
"_M_CEE_SAFE",
"_M_IA64",
"_M_IX86",
"_M_IX86_FP",
"_M_MPPC",
"_M_MRX000",
"_M_PPC",
"_M_X64",
"_NATIVE_WCHAR_T_DEFINED",
"_OPENMP",
"_POSIX_C_SOURCE",
"_PTRDIFF_T",
"_SIZE_T",
"_VC_NODEFAULTLIB",
"_WCHAR_T",
"_WCHAR_T_DEFINED",
"_WIN32",
"_WIN64",
"_WINT_T",
"_Wp64",
"__CLR_VER",
"__COUNTER__",
"__DARWIN_NULL",
"__DATE__",
"__FILE__",
"__FUNCDNAME__",
"__FUNCSIG__",
"__FUNCTION__",
"__GNUC_MINOR__",
"__GNUC__",
"__LINE__",
"__MSVC_RUNTIME_CHECKS",
"__STDC__",
"__STDDEF_H__",
"__SUNPRO_C",
"__SUNPRO_CC",
"__TIMESTAMP__",
"__TIME__",
"__VA_ARGS__",
"__amd64",
"__based",
"__builtin_offsetof",
"__cdecl",
"__clrcall",
"__cplusplus",
"__cplusplus_cli",
"__darwin_ptrdiff_t",
"__darwin_size_t",
"__darwin_wchar_t",
"__darwin_wint_t",
"__declspec",
"__except",
"__fastcall",
"__finally",
"__forceinline",
"__i386",
"__inline",
"__int16",
"__int32",
"__int64",
"__int8",
"__need_NULL",
"__need_ptrdiff_t",
"__need_size_t",
"__need_wchar_t",
"__need_wint_t",
"__offsetof",
"__restrict",
"__sparc",
"__sparcv9",
"__sptr",
"__stdcall",
"__sun",
"__thiscall",
"__try",
"__unaligned",
"__uptr",
"__w64",
"__wchar_t",
"_based",
"_cdecl",
"_clrcall",
"_declspec",
"_fastcall",
"_restrict",
"_sptr",
"_stdcall",
"_thiscall",
"_unaligned",
"_uptr",
"_w64",
"sun",
*)
"and",
"and_eq",
"asm",
"assert",
"auto",
"bitand",
"bitor",
"bool",
"break",
"case",
"catch",
"char",
"class",
"compl",
"const",
"const_cast",
"continue",
"default",
"delete",
"do",
"double",
"dynamic_cast",
"else",
"enum",
"except",
"explicit",
"export",
"extern",
"false",
"float",
"for",
"friend",
"goto",
"if",
"inline",
"int",
"long",
"main",
"mutable",
"namespace",
"new",
"not",
"not_eq",
"nullptr",
"offsetof",
"operator",
"or",
"or_eq",
"private",
"protected",
"ptrdiff_t",
"public",
"register",
"reinterpret_cast",
"return",
"s_addr", (* a macro on Solaris *)
"short",
"signed",
"size_t",
"sizeof",
"static",
"static_cast",
"string",
"struct",
"switch",
"template",
"this",
"throw",
"true",
"try",
"typedef",
"typeid",
"typename",
"union",
"unsigned",
"using",
"virtual",
"void",
"volatile",
"wchar_t",
"while",
"wint_t",
"wmain",
"xor",
"xor_eq",

(* hack
The right fix here includes multiple passes.
  - import_procedure is called on unused function
    only declare them if they are otherwise referenced
Cstring.i3 declares strcpy and strcat incorrectly..on purpose.
*)
"strcpy", "strcat",

(* more incorrect declarations *)
"signgam", "cabs", "frexp", "modf",

(* brk, sbrk deprecated on MacOS X 10.10.4, ok on 10.5.8. *)
"brk", "sbrk",

(* st_mtime is a macro on Linux and cannot be used along with #include sys/stat.h *)
"st_mtime",

(* symbols internal to the generated code *)
"M3_HIGH_BITS",
"M3_LOW_BITS",
"m3_set_range",
"m3_set_intersection",
"m3_set_sym_difference",
"m3_set_union",
"WORD_T",
"STRUCT",
"INT8", "UINT8", "INT16", "UINT16", "INT32", "UINT32", "INT64", "UINT64",
"m3_likely",
"m3_unlikely",
"m3_once",
"m3_once_volatile",
"m3_once_copy",
"m3_once_copy_n",
"m3_eq",
"m3_ne",
"m3_gt",
"m3_ge",
"m3_lt",
"m3_le",
"m3_xor",
"m3_check_range",
"GCC_VERSION"
};

VAR replacements: IntIntTbl.T := NIL;  (* M3ID of a reserved word -> its "m3_" name *)

PROCEDURE ReplaceName (VAR id: M3ID.T) =
  VAR replacement := 0;
  BEGIN
    IF replacements = NIL THEN
      (* At the first use, not at initialization: M3ID numbers the front
         end's keywords first, and they must keep the small ids it gives
         a class to (M3ID.Add's class). *)
      replacements := NEW (IntIntTbl.Default).init (NUMBER (ReservedWords));
      FOR i := FIRST (ReservedWords) TO LAST (ReservedWords) DO
        EVAL replacements.put (M3ID.Add (ReservedWords[i]),
                               M3ID.Add ("m3_" & ReservedWords[i]));
      END;
    END;
    IF replacements.get (id, replacement) THEN id := replacement END;
  END ReplaceName;

(* The preamble is in four parts.  The first and third are target knowledge
   in C that is also C++, which every C unit needs: MSIRToC's units
   (CPrefix) are plain C.  The second and fourth are M3C's own: its helper
   macros and C++ templates, and the C++ declarations of its ex_stack
   exceptions. *)
CONST CommonLines1 = ARRAY OF TEXT {
(* It is unfortunate to #include anything -- slows down compilation;
   try to minimize/eliminate it. *)
"#ifdef __SUNPRO_C",
(*"#pragma error_messages(off, E_INIT_DOES_NOT_FIT)",*)
"#pragma error_messages(off, E_STATEMENT_NOT_REACHED)",
"#endif",

(* M3_ALIGNED(n) declares a variable or field n-byte aligned (Var_Align). *)
"#if defined(_MSC_VER)",
"#define M3_ALIGNED(n) __declspec(align(n))",
"#elif defined(__GNUC__) || defined(__clang__)",
"#define M3_ALIGNED(n) __attribute__((aligned(n)))",
"#elif defined(__cplusplus) && __cplusplus >= 201103L",
"#define M3_ALIGNED(n) alignas(n)",
"#else",
"#define M3_ALIGNED(n) /* alignment not expressible */",
"#endif",

(* M3_OFFSETOF(t, f): offsetof, for record_define's layout checks, without
   <stddef.h> where the compiler has it built in. *)
"#if defined(__GNUC__) || defined(__clang__)",
"#define M3_OFFSETOF(t, f) __builtin_offsetof(t, f)",
"#else",
"#include <stddef.h>",
"#define M3_OFFSETOF(t, f) offsetof(t, f)",
"#endif",

(* Modula-3 rounds the result of each floating-point operation to its type:
   the C compiler must not contract a*b+c into a fused multiply-add, which
   clang does by default where the target has one, as on ARM64 (p126). *)
"#if defined(__clang__)",
"#pragma clang fp contract(off)",
"#elif defined(__GNUC__)",
"#pragma GCC optimize (\"fp-contract=off\")",
"#elif defined(_MSC_VER)",
"#pragma fp_contract (off)",
"#endif"

};

CONST M3CLines1 = ARRAY OF TEXT {
"#define m3_eq(T, x, y) (((T)(x)) == ((T)(y)))",
"#define m3_ne(T, x, y) (((T)(x)) != ((T)(y)))",
"#define m3_gt(T, x, y) (((T)(x)) > ((T)(y)))",
"#define m3_ge(T, x, y) (((T)(x)) >= ((T)(y)))",
"#define m3_lt(T, x, y) (((T)(x)) < ((T)(y)))",
"#define m3_le(T, x, y) (((T)(x)) <= ((T)(y)))",
"#define m3_check_range(T, value, low, high) (((T)(value)) < ((T)(low)) || ((T)(high)) < ((T)(value)))",
"#define m3_xor(T, x, y) (((T)(x)) ^ ((T)(y)))",

(* Helper needed by `loophole` because m3front does not guarantee that
 * `u` will be an rvalue.
 * Class vs. typename, C-style cast vs. reinterpret_cast to cater
 * to older compilers. (The main value of targeting C++ instead of C
 * is portable optimized exception handling.)
 * Reading `u` through a T* breaks the strict-aliasing rules, which gcc
 * and clang optimize on, so they copy the bits instead; the copy folds
 * to a register move, with no call even unoptimized.  MSVC does not
 * optimize on type-based aliasing, so it keeps the cast.
 *)
"#if defined(__GNUC__) || defined(__clang__)",
"template<class T, class U> inline T m3_loophole(U u) { T t; __builtin_memcpy(&t, &u, sizeof t); return t; }",
"#else",
"template<class T, class U> inline T m3_loophole(U u) { return *(T*)&u; }",
"#endif",

(* m3_vload_T reads a volatile automatic (Var_Volatile) of scalar type T
 * through a call.  Each read of a volatile object is a side effect, and
 * two unsequenced side effects on one object are undefined (C11 6.5p2;
 * C++ [intro.execution]), so an expression that names such a variable
 * twice is undefined, and a recent clang says so (-Wunsequenced-volatile,
 * #1683).  A called function's body is indeterminately sequenced with the
 * rest of the expression, not unsequenced, so reads through m3_vload_T
 * are defined.  It inlines to the same single load.  Plain C, one function
 * per scalar type, made by M3_VLOAD after EXTENDED's typedef (Prefix_Print).
 *)
(* A unit uses few or none of them, so gcc and clang are told not to warn
 * of the rest (-Wunused-function, an error under Darwin's -Werror).  MSVC
 * does not warn of an unused inline function. *)
"#if defined(__GNUC__) || defined(__clang__)",
"#define M3_VLOAD(T) __attribute__((unused)) static inline T m3_vload_##T(const volatile T* p) { return *p; }",
"#else",
"#define M3_VLOAD(T) static inline T m3_vload_##T(const volatile T* p) { return *p; }",
"#endif"

};

CONST CommonLines2 = ARRAY OF TEXT {
"#ifdef _MSC_VER",
"#define _CRT_SECURE_NO_DEPRECATE 1",
"#define _CRT_NONSTDC_NO_DEPRECATE 1",
"// pragma warming(error) is documented as turning a diagnostic into an error but as of year2022 it does not work.",
"// Error 4739 catches m3front problems. See M3CG_MultiPass.TypeVersusSize.",
"#pragma warning(error:4739)   // reference to variable exceeds its storage space",
"#pragma warning(disable:4616) /* there is no warning x (unavoidable if targeting multiple compiler versions) */",
"#pragma warning(disable:4619) /* there is no warning x (unavoidable if targeting multiple compiler versions) */",
"#pragma warning(disable:4100) /* unused parameter */",
"#pragma warning(disable:4115) /* named type definition in parentheses */",
"#pragma warning(disable:4127) /* conditional expression is constant */",
"#pragma warning(disable:4146) /* unary minus operator applied to unsigned type, result still unsigned */",
"#pragma warning(disable:4201) /* nonstandard extension: nameless struct/union */",
"#pragma warning(disable:4214) /* nonstandard extension: bitfield other than int */",
"#pragma warning(disable:4209) /* nonstandard extension: benign re-typedef */",
"#pragma warning(disable:4226) /* nonstandard extension: __export */",
"#pragma warning(disable:4242) /* 'return': conversion from '' to '', possible loss of data */",
"#pragma warning(disable:4244) /* 'return': conversion from '' to '', possible loss of data */",
"#pragma warning(disable:4255) /* () change to (void) */",
"#pragma warning(disable:4310) /* cast truncates constant value */", (* TODO fix these UINT64/INT64 confusion *)
"#pragma warning(disable:4514) /* unused inline function removed */",
"#pragma warning(disable:4668) /* #if of undefined symbol */",
"#pragma warning(disable:4705) /* statement has no effect for merely using assert() at -W4 */",
"#pragma warning(disable:4715) /* not all control paths return a value */",
"#pragma warning(disable:4716) /* must return a value */",
"#pragma warning(disable:4820) /* padding inserted */",
"#pragma warning(disable:5045) /* Compiler will insert Spectre mitigation for memory load if /Qspectre switch specified */", (* TODO fix *)
"",
"#pragma warning(error:4700)   // unitialized local variable used",
"",
"#endif",
(* TODO ideally these are char* for K&R or ideally absent when strong
   typing and setjmp work done *)
"#define ADDRESS ADDRESS",
"typedef char* ADDRESS;",
"typedef char* STRUCT;",
"typedef signed char INT8;", (* m3core.h is a bit more portable here, via limits.h; TODO: C99 *)
"typedef unsigned char UINT8;",
"typedef short INT16;",
"typedef unsigned short UINT16;",
"typedef int INT32;",
"typedef unsigned int UINT32;",
"#if !defined(_LONGLONG) && (defined(_MSC_VER) || defined(__DECC) || defined(__DECCXX) || defined(__int64))", (* matches m3core.h *)
"typedef __int64 INT64;",
"typedef unsigned __int64 UINT64;",
"#define  INT64_(x) x##I64",
"#define UINT64_(x) x##UI64",
"#else",
"typedef long long INT64;",
"typedef unsigned long long UINT64;",
"#define  INT64_(x) x##LL",
"#define UINT64_(x) x##ULL",
"#endif",

(* This chunk can/should be moved to HelperFunctions i.e. memcmp | memmove |
   memcpy | memset | copy_n | zero | set_compare, esp. to reduce #include
   <stddef.h>.
   NOTE: While the vast majority of systems, except NT and VMS, have unsigned
   long the same size as size_t, size_t could also be unsigned int on 32bit
   systems or unsigned long long on 64bit systems, and the correct type
   should be used, unless we have an intermediate function and cast.
   NOTE: NT and likely VMS are the exception the previous -- 32bit long always.
*)
"#if defined(_WIN64)",
"typedef UINT64 size_t;",
"#elif defined(_WIN32)",
"typedef unsigned size_t;",
"#elif defined(__SIZE_TYPE__)", (* gcc, clang *)
"typedef __SIZE_TYPE__ size_t;",
"#elif defined(__APPLE__) /*|| defined(_LP64) || defined(__LP64__)*/",
"typedef unsigned long size_t;",
"#else",
(*"typedef unsigned int size_t;",*)
"#include <stddef.h>", (* try to remove this, it is slow -- need size_t *)
"#endif",

"/* http://c.knowcoding.com/view/23699-portable-alloca.html */",
"/* Find a good version of alloca. */",
"#ifndef alloca",
"# ifdef __GNUC__",
"#  define alloca __builtin_alloca",
(* This was thought to handle VMS but has never been tested.
"# elif !defined(__osf__) && (defined(__DECC) || defined(__DECCXX))",
"#  define alloca(x) __ALLOCA(x)", VMS?
*)
"# elif defined(_MSC_VER)",

"#ifdef __cplusplus",
"extern \"C\" {",
"#endif",

"   void * _alloca(size_t size);",

"#ifdef __cplusplus",
"} /* extern \"C\" */",
"#endif",

"#  define alloca _alloca",
"# else",
(* This is verified correct for Solaris, Tru64/OSF1, documented correct for AIX. TODO: Irix, HP-UX, etc. *)
"#  include <alloca.h>",
"# endif",
"#endif",

"#define REAL REAL",
"#define LONGREAL LONGREAL",
"#define EXTENDED EXTENDED",

(* Infinity and NaN, as floating-point constants print, are the
   compilers' built-ins where they have them: what
   std::numeric_limits<double> returns on gcc, clang and MSVC, without
   <limits>, which MSVC took more than half its compile time to parse in
   a typical unit.  MSVC has them only in C++; in C, its <math.h> defines
   INFINITY and NAN by these overflowing products. *)
"#if defined(_MSC_VER) && !defined(__clang__) && !defined(__cplusplus)",
"#define INFINITY (1e+300 * 1e+300)",
"#define NAN (-(1e+300 * 1e+300 * 0.0))",
"#elif defined(__GNUC__) || defined(__clang__) || (defined(_MSC_VER) && _MSC_VER >= 1920)",
"#define INFINITY (__builtin_huge_val())",
"#define NAN (__builtin_nan(\"0\"))",
"#else",
"#include <limits>",
"#define INFINITY (std::numeric_limits<double>::infinity() )",
"#define NAN (std::numeric_limits<double>::quiet_NaN() )",
"#endif",
"#define Infinity INFINITY",
"#define NaN NAN",

"typedef float REAL;",
"typedef double LONGREAL;",

"#ifdef __cplusplus",
"extern \"C\" {",
"#endif",

(* see m3core.h for more about cdecl/stdcall *)
"#if !defined(_WIN32) && !defined(__CYGWIN__)",
"#undef __cdecl",
"#undef __stdcall",
"#define __cdecl /* nothing */",
"#define __stdcall /* nothing */",
"#endif",
"#define STRUCT(n) struct_##n##_t", (* TODO prune if not used *)
(* TODO struct1 and struct2 should not be needed.
   struct4 and struct8 can go away when we make open arrays and jmpbufs
   better typed, and then struct can go also *)
"#define STRUCT1(n) typedef struct { volatile char a[n]; }     STRUCT(n);", (* TODO prune if not used *)
"#define STRUCT2(n) typedef struct { volatile short a[n/2]; }  STRUCT(n);", (* TODO prune if not used *)
"#define STRUCT4(n) typedef struct { volatile int a[n/4]; }    STRUCT(n);", (* TODO prune if not used *)
"#define STRUCT8(n) typedef struct { volatile UINT64 a[n/8]; } STRUCT(n);", (* TODO prune if not used *)

(* Optimize memcpy, memset, etc.
* define as a form of forceinline. *)
"#if defined(__GNUC__) || defined(__clang__)",
"#define m3_memcmp __builtin_memcmp",
"#define m3_memcpy __builtin_memcpy",
"#define m3_memmove __builtin_memmove",
"#define m3_memset __builtin_memset",
"#elif defined(_MSC_VER)",
"int   memcmp(const void*, const void*, size_t);",
"void* memcpy(void*, const void* source, size_t);",
"void* memmove(void*, const void* source, size_t);",
"void* memset(void*, int, size_t);",
(* There is no memmove intrinsic. *)
"#pragma intrinsic(memcmp)",
"#pragma intrinsic(memcpy)",
"#pragma intrinsic(memset)",
"#define m3_memcmp memcmp",
"#define m3_memcpy memcpy",
"#define m3_memmove memmove",
"#define m3_memset memset",
"#else",
(* Other compilers. *)
"int  m3_memcmp(const void* a, const void* b, size_t n);",
"void m3_memcpy(void* dest, const void* source, size_t n);",
"void m3_memmove(void* dest, const void* source, size_t n);",
"void m3_memset(void* dest, int fill, size_t count);",
"#endif"
};

CONST M3CLines2 = ARRAY OF TEXT {
"} /* extern \"C\" */",
"struct _M3Exc { void* act; };",
"extern \"C\" {",

""};

CONST SuffixLines = ARRAY OF TEXT {
"\n#ifdef __cplusplus",
"} /* extern \"C\" */",
"#endif"
};

VAR prefix, cprefix, suffix, extended, atomics: REF ARRAY OF TEXT;

PROCEDURE Prefix (): REF ARRAY OF TEXT =
  BEGIN
    RETURN prefix;
  END Prefix;

PROCEDURE CPrefix (): REF ARRAY OF TEXT =
  BEGIN
    RETURN cprefix;
  END CPrefix;

PROCEDURE Suffix (): REF ARRAY OF TEXT =
  BEGIN
    RETURN suffix;
  END Suffix;

PROCEDURE ExtendedIsFloat128 (): BOOLEAN =
  BEGIN
    RETURN Target.Extended.size = 128;
  END ExtendedIsFloat128;

PROCEDURE ExtendedTypedef (): REF ARRAY OF TEXT =
  BEGIN
    IF extended = NIL THEN
      IF ExtendedIsFloat128 () THEN
        (* EXTENDED is the C compiler's long double where that is binary128
           (a 113-bit significand), with the C library's truncl, floorl and
           ceill; otherwise _Float128, with libquadmath's truncq, floorq and
           ceilq.  The choice is the C compiler's, not the target's name.
           M3_EXTENDED_MATH(trunc) names the one or the other.  g++ < 13 and
           clang++ have no _Float128 in C++; __float128 is the same IEEE
           binary128 type on x86-64, and libquadmath's own type. *)
        extended := NEW (REF ARRAY OF TEXT, 3);
        extended[0] := "#if defined(__LDBL_MANT_DIG__) && __LDBL_MANT_DIG__ == 113\n" &
                       "typedef long double EXTENDED;\n" &
                       "#define M3_EXTENDED_MATH(f) f##l\n" &
                       "#else\n";
        extended[1] := "#if defined(__cplusplus)\n" &
                       "#define _Float128 __float128\n" &
                       "#endif\n";
        extended[2] := "typedef _Float128 EXTENDED;\n" &
                       "#define M3_EXTENDED_MATH(f) f##q\n" &
                       "#endif\n";
      ELSE
        extended := NEW (REF ARRAY OF TEXT, 1);
        extended[0] := "typedef double EXTENDED;\n";
      END;
    END;
    RETURN extended;
  END ExtendedTypedef;

(* Every MSIR-route object references the versioned marker of the calling
   convention MSIR fixes (a large result through a hidden pointer first, a
   large VALUE formal by address and copied by the callee), `m3_abi_msir_v2`,
   which every m3core defines (runtime/common/RTAbiMSIR.c).  M3C's C is one
   such object; MSIRToLLVM's are the others, so the two link together, and
   an object of an older convention does not link against this runtime.
   MSVC has no __attribute__((used)); /include forces the linker to resolve
   the symbol, which is the same guard.  x86 C names carry a leading
   underscore. *)
PROCEDURE AbiGuard (): TEXT =
  BEGIN
    RETURN "extern char m3_abi_msir_v2;\n" &
           "#if defined(_MSC_VER)\n" &
           "#if defined(_M_IX86)\n" &
           "#pragma comment(linker, \"/include:_m3_abi_msir_v2\")\n" &
           "#else\n" &
           "#pragma comment(linker, \"/include:m3_abi_msir_v2\")\n" &
           "#endif\n" &
           "#else\n" &
           "static char * const _m3_abi_msir_ref " &
           "__attribute__((used)) = &m3_abi_msir_v2;\n" &
           "#endif\n";
  END AbiGuard;

(* ROUND breaks ties by FloatMode.RoundDefault, NearestElseEven on the
   targets the C backend serves, so halves go to the even neighbour; C's
   round() would take them away from zero.  f - trunc(f) and f / 2 are
   exact, so the tie test is too.

   The helper's name is prefix and op's, and result its result type. *)
PROCEDURE RoundText (op: ConvertOp;  prefix, result: TEXT): TEXT =
VAR text : ARRAY ConvertOp OF TEXT;

  PROCEDURE Guard (name: TEXT): TEXT =
    VAR n := prefix & name;
    BEGIN
      RETURN "#ifndef " & n & "\n#define " & n & " " & n & "\n";
    END Guard;

  PROCEDURE Head (name: TEXT): TEXT =
    BEGIN
      RETURN "static " & result & " __stdcall " & prefix & name
             & "(EXTENDED f) {\n";
    END Head;

BEGIN
    IF ExtendedIsFloat128 () THEN
      text[ConvertOp.Round] :=
        Guard ("round") &
        "EXTENDED M3_EXTENDED_MATH(trunc)(EXTENDED);\n" &
        Head ("round") &
        " EXTENDED t = M3_EXTENDED_MATH(trunc)(f), d = f - t;\n" &
        " int odd = t != 2 * M3_EXTENDED_MATH(trunc)(t / 2);\n" &
        " if (d > 0.5 || (d == 0.5 && odd)) t += 1;\n" &
        " else if (d < -0.5 || (d == -0.5 && odd)) t -= 1;\n" &
        " return (" & result & ")t; }\n" &
        "#endif";
      text[ConvertOp.Trunc] :=
        Guard ("trunc") &
        "EXTENDED M3_EXTENDED_MATH(trunc)(EXTENDED);\n" &
        Head ("trunc") &
        " return (" & result & ")M3_EXTENDED_MATH(trunc)(f); }\n" &
        "#endif";
      text[ConvertOp.Floor] :=
        Guard ("floor") &
        "EXTENDED M3_EXTENDED_MATH(floor)(EXTENDED);\n" &
        Head ("floor") &
        " return (" & result & ")M3_EXTENDED_MATH(floor)(f); }\n" &
        "#endif";
      text[ConvertOp.Ceiling] :=
        Guard ("ceil") &
        "EXTENDED M3_EXTENDED_MATH(ceil)(EXTENDED);\n" &
        Head ("ceil") &
        " return (" & result & ")M3_EXTENDED_MATH(ceil)(f); }\n" &
        "#endif";
    ELSE
      text[ConvertOp.Round] :=
        Guard ("round") &
        "double trunc(double);\n" &
        Head ("round") &
        " EXTENDED t = trunc(f), d = f - t;\n" &
        " int odd = t != 2 * trunc(t / 2);\n" &
        " if (d > 0.5 || (d == 0.5 && odd)) t += 1;\n" &
        " else if (d < -0.5 || (d == -0.5 && odd)) t -= 1;\n" &
        " return (" & result & ")t; }\n" &
        "#endif";
      text[ConvertOp.Trunc] :=
        Guard ("trunc") &
        "double trunc(double);\n" &
        Head ("trunc") &
        " return (" & result & ")trunc(f); }\n" &
        "#endif";
      text[ConvertOp.Floor] :=
        Guard ("floor") &
        "double floor(double);\n" &
        Head ("floor") &
        " return (" & result & ")floor(f); }\n" &
        "#endif";
      text[ConvertOp.Ceiling] :=
        Guard ("ceil") &
        "double ceil(double);\n" &
        Head ("ceil") &
        " return (" & result & ")ceil(f); }\n" &
        "#endif";
    END;

    RETURN text[op];
  END RoundText;

PROCEDURE CvtIntHelper (op: ConvertOp): TEXT =
  BEGIN
    RETURN RoundText (op, "m3_", "INT64");
  END CvtIntHelper;

PROCEDURE RoundHelper (op: ConvertOp): TEXT =
  BEGIN
    RETURN RoundText (op, "m3_f", "EXTENDED");
  END RoundHelper;

(* The C for the atomic operations: GCC and clang have the __atomic builtins,
   which take a memory order; for MSVC, the _Interlocked intrinsics, which are
   full barriers on x86 and x64 and come in _nf, _acq and _rel forms on ARM64.
   No windows.h.  Printed once, for the first atomic operation in the unit. *)
CONST AtomicsLines = ARRAY OF TEXT{
"/* Atomics: m3_atomic_OP(N, T, ...) operates on the N-byte integer type T,",
"   with memory order m3_relaxed .. m3_seq_cst. */",
"#ifndef m3_atomic_load",
"#if defined(_MSC_VER) && !defined(__clang__)",
"/* MSVC: the _Interlocked intrinsics.  On x86 and x64 every locked instruction",
"   is a full barrier, so they ignore the order.  The processor lets only a",
"   load pass an earlier store, so an m3_seq_cst store is an exchange, and every",
"   load and every other store is a plain one, which only the compiler must not",
"   move things past.  On ARM64 the order picks the",
"   _nf (relaxed), _acq, _rel or full-barrier form, loads use ldar and stores",
"   stlr.  A compare-exchange takes the stronger of its two orders. */",
"#include <intrin.h>",
"#define m3_relaxed 0",
"#define m3_acquire 2",
"#define m3_release 3",
"#define m3_acq_rel 4",
"#define m3_seq_cst 5",
"typedef char m3_msvc_t1;",
"typedef short m3_msvc_t2;",
"typedef long m3_msvc_t4;",
"typedef __int64 m3_msvc_t8;",
"#if defined(_M_ARM64) && !defined(_M_ARM64EC)",
"#define M3_MSVC_ARM64 1",
"#endif",
"#if defined(_M_IX86) || (defined(_M_X64) && !defined(_M_ARM64EC))",
"#define M3_MSVC_X86 1",
"#endif",
"/* A full fence, as winnt.h's MemoryBarrier, without windows.h. */",
"#if defined(M3_MSVC_ARM64)",
"#define m3_msvc_fence() __dmb(_ARM64_BARRIER_ISH)",
"#elif defined(_M_X64) && !defined(_M_ARM64EC)",
"#define m3_msvc_fence() __faststorefence()",
"#else",
"static __forceinline void m3_msvc_fence(void) { long b = 0; _InterlockedOr(&b, 0); }",
"#endif",
"#ifdef M3_MSVC_ARM64",
"#define M3_MSVC_ORD(o, lhs, f, args) switch (o) { case m3_relaxed: lhs f##_nf args; break; case m3_acquire: lhs f##_acq args; break; case m3_release: lhs f##_rel args; break; default: lhs f args; break; }",
"#else",
"#define M3_MSVC_ORD(o, lhs, f, args) (void)(o); lhs f args;",
"#endif",
"#define M3_MSVC_CASORD(s, f) ((f) == m3_seq_cst ? m3_seq_cst : (s) == m3_release && (f) == m3_acquire ? m3_acq_rel : (s) == m3_relaxed && (f) == m3_acquire ? m3_acquire : (s))",
"#define M3_MSVC_RMW(N, name, intrin) static __forceinline m3_msvc_t##N m3_msvc_##name##N(volatile void* p, m3_msvc_t##N v, int o) { m3_msvc_t##N r; M3_MSVC_ORD(o, r =, intrin, ((volatile m3_msvc_t##N*)p, v)) return r; }",
"#define M3_MSVC_CAS(N, intrin) static __forceinline int m3_msvc_cas##N(volatile void* p, void* e, m3_msvc_t##N d, int o) { m3_msvc_t##N x = *(m3_msvc_t##N*)e, r; M3_MSVC_ORD(o, r =, intrin, ((volatile m3_msvc_t##N*)p, d, x)) if (r == x) return 1; *(m3_msvc_t##N*)e = r; return 0; }",
"#ifdef M3_MSVC_ARM64",
"#define M3_MSVC_LOAD(N, B) static __forceinline m3_msvc_t##N m3_msvc_load##N(volatile void* p, int o) { if (o == m3_relaxed) return (m3_msvc_t##N)__iso_volatile_load##B((const volatile __int##B*)p); return (m3_msvc_t##N)__load_acquire##B((const volatile unsigned __int##B*)p); }",
"#define M3_MSVC_STORE(N, B) static __forceinline void m3_msvc_store##N(volatile void* p, m3_msvc_t##N v, int o) { if (o == m3_relaxed) __iso_volatile_store##B((volatile __int##B*)p, (__int##B)v); else __stlr##B((volatile unsigned __int##B*)p, (unsigned __int##B)v); }",
"M3_MSVC_STORE(1, 8)",
"M3_MSVC_STORE(2, 16)",
"M3_MSVC_STORE(4, 32)",
"M3_MSVC_STORE(8, 64)",
"#else",
"#ifdef M3_MSVC_X86",
"#define M3_MSVC_ORDER_LOAD(o) (void)(o); _ReadWriteBarrier();",
"#define M3_MSVC_STORE(N, B) static __forceinline void m3_msvc_store##N(volatile void* p, m3_msvc_t##N v, int o) { if (o == m3_seq_cst) (void)m3_msvc_xchg##N(p, v, o); else { _ReadWriteBarrier(); *(volatile m3_msvc_t##N*)p = v; } }",
"#else",
"#define M3_MSVC_ORDER_LOAD(o) (void)(o); m3_msvc_fence();",
"#define M3_MSVC_STORE(N, B) static __forceinline void m3_msvc_store##N(volatile void* p, m3_msvc_t##N v, int o) { (void)m3_msvc_xchg##N(p, v, o); }",
"#endif",
"#define M3_MSVC_LOAD(N, B) static __forceinline m3_msvc_t##N m3_msvc_load##N(volatile void* p, int o) { m3_msvc_t##N v = *(volatile m3_msvc_t##N*)p; M3_MSVC_ORDER_LOAD(o) return v; }",
"#endif",
"M3_MSVC_RMW(1, xchg, _InterlockedExchange8)",
"M3_MSVC_RMW(2, xchg, _InterlockedExchange16)",
"M3_MSVC_RMW(4, xchg, _InterlockedExchange)",
"M3_MSVC_RMW(1, add, _InterlockedExchangeAdd8)",
"M3_MSVC_RMW(2, add, _InterlockedExchangeAdd16)",
"M3_MSVC_RMW(4, add, _InterlockedExchangeAdd)",
"M3_MSVC_RMW(1, or, _InterlockedOr8)",
"M3_MSVC_RMW(2, or, _InterlockedOr16)",
"M3_MSVC_RMW(4, or, _InterlockedOr)",
"M3_MSVC_RMW(1, and, _InterlockedAnd8)",
"M3_MSVC_RMW(2, and, _InterlockedAnd16)",
"M3_MSVC_RMW(4, and, _InterlockedAnd)",
"M3_MSVC_RMW(1, xor, _InterlockedXor8)",
"M3_MSVC_RMW(2, xor, _InterlockedXor16)",
"M3_MSVC_RMW(4, xor, _InterlockedXor)",
"M3_MSVC_CAS(1, _InterlockedCompareExchange8)",
"M3_MSVC_CAS(2, _InterlockedCompareExchange16)",
"M3_MSVC_CAS(4, _InterlockedCompareExchange)",
"M3_MSVC_CAS(8, _InterlockedCompareExchange64)",
"M3_MSVC_LOAD(1, 8)",
"M3_MSVC_LOAD(2, 16)",
"M3_MSVC_LOAD(4, 32)",
"#ifndef M3_MSVC_ARM64",
"M3_MSVC_STORE(1, 8)",
"M3_MSVC_STORE(2, 16)",
"M3_MSVC_STORE(4, 32)",
"#endif",
"#ifdef _M_IX86",
"/* 32-bit x86 has only an 8-byte compare-exchange; the read-modify-writes loop",
"   on it.  An aligned 8-byte load is atomic (SSE2), and unlike the",
"   compare-exchange it does not write, so it works on read-only memory. */",
"#define M3_MSVC_RMW8(name, expr) static m3_msvc_t8 m3_msvc_##name##8(volatile void* p, m3_msvc_t8 v, int o) { m3_msvc_t8 o8 = *(volatile m3_msvc_t8*)p, x; (void)o; for (;;) { x = _InterlockedCompareExchange64((volatile m3_msvc_t8*)p, (expr), o8); if (x == o8) return o8; o8 = x; } }",
"M3_MSVC_RMW8(xchg, v)",
"M3_MSVC_RMW8(add, o8 + v)",
"M3_MSVC_RMW8(or, o8 | v)",
"M3_MSVC_RMW8(and, o8 & v)",
"M3_MSVC_RMW8(xor, o8 ^ v)",
"static __forceinline m3_msvc_t8 m3_msvc_load8(volatile void* p, int o) { m3_msvc_t8 v; _ReadWriteBarrier(); _mm_storel_epi64((__m128i*)&v, _mm_loadl_epi64((const __m128i*)(const void*)p)); M3_MSVC_ORDER_LOAD(o) return v; }",
"static __forceinline void m3_msvc_store8(volatile void* p, m3_msvc_t8 v, int o) { (void)m3_msvc_xchg8(p, v, o); }",
"#else",
"M3_MSVC_RMW(8, xchg, _InterlockedExchange64)",
"M3_MSVC_RMW(8, add, _InterlockedExchangeAdd64)",
"M3_MSVC_RMW(8, or, _InterlockedOr64)",
"M3_MSVC_RMW(8, and, _InterlockedAnd64)",
"M3_MSVC_RMW(8, xor, _InterlockedXor64)",
"M3_MSVC_LOAD(8, 64)",
"#ifndef M3_MSVC_ARM64",
"M3_MSVC_STORE(8, 64)",
"#endif",
"#endif",
"#define m3_atomic_load(N, T, p, o) ((T)m3_msvc_load##N((p), (o)))",
"#define m3_atomic_store(N, T, p, v, o) m3_msvc_store##N((p), (m3_msvc_t##N)(T)(v), (o))",
"#define m3_atomic_exchange(N, T, p, v, o) ((T)m3_msvc_xchg##N((p), (m3_msvc_t##N)(T)(v), (o)))",
"#define m3_atomic_compare_exchange(N, T, p, e, d, s, f) m3_msvc_cas##N((p), (e), (m3_msvc_t##N)(T)(d), M3_MSVC_CASORD((s), (f)))",
"#define m3_atomic_fetch_add(N, T, p, v, o) ((T)m3_msvc_add##N((p), (m3_msvc_t##N)(T)(v), (o)))",
"#define m3_atomic_fetch_sub(N, T, p, v, o) ((T)m3_msvc_add##N((p), (m3_msvc_t##N)(T)(0 - (T)(v)), (o)))",
"#define m3_atomic_fetch_or(N, T, p, v, o) ((T)m3_msvc_or##N((p), (m3_msvc_t##N)(T)(v), (o)))",
"#define m3_atomic_fetch_and(N, T, p, v, o) ((T)m3_msvc_and##N((p), (m3_msvc_t##N)(T)(v), (o)))",
"#define m3_atomic_fetch_xor(N, T, p, v, o) ((T)m3_msvc_xor##N((p), (m3_msvc_t##N)(T)(v), (o)))",
"#define m3_fence(o) m3_msvc_fence()",
"#else",
"#define m3_relaxed __ATOMIC_RELAXED",
"#define m3_release __ATOMIC_RELEASE",
"#define m3_acquire __ATOMIC_ACQUIRE",
"#define m3_acq_rel __ATOMIC_ACQ_REL",
"#define m3_seq_cst __ATOMIC_SEQ_CST",
"#define m3_atomic_load(N, T, p, o) __atomic_load_n((volatile T*)(p), (o))",
"#define m3_atomic_store(N, T, p, v, o) __atomic_store_n((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_exchange(N, T, p, v, o) __atomic_exchange_n((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_compare_exchange(N, T, p, e, d, s, f) __atomic_compare_exchange_n((volatile T*)(p), (T*)(e), (T)(d), 0, (s), (f))",
"#define m3_atomic_fetch_add(N, T, p, v, o) __atomic_fetch_add((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_fetch_sub(N, T, p, v, o) __atomic_fetch_sub((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_fetch_or(N, T, p, v, o) __atomic_fetch_or((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_fetch_and(N, T, p, v, o) __atomic_fetch_and((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_fetch_xor(N, T, p, v, o) __atomic_fetch_xor((volatile T*)(p), (T)(v), (o))",
"#define m3_fence(o) __atomic_thread_fence(o)",
"#endif",
"#endif"
};

PROCEDURE SetjmpLines (): TEXT =
  BEGIN
    RETURN "#include <setjmp.h>\n" &
        "#if defined(__MINGW32__) && defined(__x86_64__)\n" &
        "#define m3_setjmp(env) (_setjmp((env), 0))\n" & (* see M3C.include_setjmp_h *)
        "#elif defined(_WIN32) || defined(__CYGWIN__) || defined(__MINGW__)\n" &
        "#define m3_setjmp(env) (setjmp(env))\n" &
        "#elif defined(__sun) || defined(__DJGPP__)\n" &
        "#define m3_setjmp(env) (sigsetjmp((env), 0))\n" &
        "#else\n" &
        "#define m3_setjmp(env) (_setjmp(env))\n" &
        "#endif\n";
  END SetjmpLines;

PROCEDURE AtomicsHelper (): REF ARRAY OF TEXT =
  BEGIN
    RETURN atomics;
  END AtomicsHelper;

PROCEDURE FloatLiteral(READONLY float: Target.Float): TEXT =
VAR suffix := '\000';
    cBuf, modulaBuf: ARRAY [0..BITSIZE(EXTENDED) + 1] OF CHAR;
    len := TFloat.ToChars(float, modulaBuf);
    j := 0;
    ch: CHAR;
BEGIN
(* 1.2e3 => 1.2e3F float/REAL
   1.2d3 => 1.2e3  double/LONGREAL
   1.2x3 => 1.2e3Q _Float128/EXTENDED, or long double/EXTENDED where
            that is binary128: gcc and clang read the Q suffix there as
            long double's or as a type of the same format
*)
    FOR i := 0 TO len - 1 DO
        ch := modulaBuf[i];
        IF ch = 'e' OR ch = 'E' THEN
            suffix := 'F';
        ELSIF ch = 'd' OR ch = 'D' THEN
            suffix := '\000';
            ch := 'e';
        ELSIF ch = 'x' OR ch = 'X' THEN
            (* suffix := 'L'; if actually using long double *)
            (* suffix := 'Q'; if actually using _Float128 *)
          IF ExtendedIsFloat128 () THEN
            suffix := 'Q';
          END;
          ch := 'e';
        END;
        cBuf[j] := ch;
        INC(j);
    END;
    IF suffix # '\000' THEN
        cBuf[j] := suffix;
        INC(j);
    END;
    RETURN Text.FromChars(SUBARRAY(cBuf, 0, j));
END FloatLiteral;

(* The alignment C gives a struct member of this type, or a smaller one: a
   scalar of 8 bytes is 4-aligned on 32-bit targets (as the i386 System V
   ABI aligns them in structs; Visual C++ aligns them to 8), and EXTENDED
   of 16 bytes 8-aligned.  M3C's CAlign relies on a smaller alignment than
   C's being safe. *)
PROCEDURE ScalarAlign (bytes: INTEGER): INTEGER =
  BEGIN
    IF bytes <= 4 THEN RETURN bytes END;
    IF Target.Word.size = 32 THEN RETURN 4 END;
    RETURN 8;
  END ScalarAlign;

PROCEDURE Lines (READONLY a: ARRAY OF TEXT): REF ARRAY OF TEXT =
  VAR r := NEW (REF ARRAY OF TEXT, NUMBER (a));
  BEGIN
    r^ := a;
    RETURN r;
  END Lines;

(* The lines of the parts, one after another. *)
PROCEDURE Concat (READONLY parts: ARRAY OF REF ARRAY OF TEXT): REF ARRAY OF TEXT =
  VAR n := 0;  r: REF ARRAY OF TEXT;
  BEGIN
    FOR i := FIRST (parts) TO LAST (parts) DO INC (n, NUMBER (parts[i]^)) END;
    r := NEW (REF ARRAY OF TEXT, n);
    n := 0;
    FOR i := FIRST (parts) TO LAST (parts) DO
      SUBARRAY (r^, n, NUMBER (parts[i]^)) := parts[i]^;
      INC (n, NUMBER (parts[i]^));
    END;
    RETURN r;
  END Concat;

BEGIN
  VAR c1 := Lines (CommonLines1);  c2 := Lines (CommonLines2);
  BEGIN
    prefix := Concat (ARRAY OF REF ARRAY OF TEXT {
                c1, Lines (LikelyLines), Lines (OnceLoadLines), Lines (OnceCopyLines),
                Lines (M3CLines1), c2, Lines (M3CLines2) });
    cprefix := Concat (ARRAY OF REF ARRAY OF TEXT { c1, c2 });
  END;
  suffix := Lines (SuffixLines);
  atomics := Lines (AtomicsLines);
END CTarget.
