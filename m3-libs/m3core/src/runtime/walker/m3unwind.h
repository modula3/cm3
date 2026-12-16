/* libunwind Windows implementation to satisfy Modula-3 RTStackC.c.
 * TODO: CaptureStackBackTrace instead. */
#pragma once
/* ARM64 stackwalk can be fast via frame pointer or slow via RtlVirtualUnwind+RtlLookupFunctionEntry.
 * Fast requires Visual C++ -Oy- to keep ABI-mandated frame pointers in extra register,
 * or gcc/clang similar. */
#ifndef _WIN32
#include <libunwind.h>
#else
#include <stddef.h>
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN 1
#endif
#include "windows.h"
#if defined(_ARM64EC_) || defined(_M_ARM64EC)
#define ARM64EC 1
#else
#define ARM64EC 0
#endif
#if defined(_ARM_) || defined(_M_ARM)
#define ARM 1
#else
#define ARM 0
#endif
#if defined(_ARM64_) || defined(_M_ARM64)
#define ARM64 1
#else
#define ARM64 0
#endif
#if defined(_AMD64_) || defined(_M_AMD64)
#define AMD64 1
#else
#define AMD64 0
#endif
#if defined(_X86_) || defined(_M_IX86)
#define M3UNWIND_I386 1
#else
#define M3UNWIND_I386 0
#endif
#if (ARM + ARM64 + AMD64 + M3UNWIND_I386) != 1
#error unknown target
#endif
#if ARM || ARM64
#define INSTRUCTION Pc
#elif AMD64 || ARM64EC
#define INSTRUCTION Rip
#elif M3UNWIND_I386
#define INSTRUCTION Eip
#else
#error unknown target
#endif

#ifdef __cplusplus
extern "C" {
#endif

typedef size_t unw_word_t;

typedef struct _unw_proc_info_t {
  size_t start_ip;
  size_t end_ip;
  size_t lsda;
  size_t handler;
} unw_proc_info_t;

#if defined(_WIN64) || ARM
#define M3_UNWIND_HAS_FUNCTION_ENTRY 1 /* has RtlLookupFunctionEntry, context, RtlVirtualUnwind, sometimes or always slow */
#else
#define M3_UNWIND_HAS_FUNCTION_ENTRY 0
#endif

#define M3_UNWIND_ALWAYS_FAST    M3UNWIND_I386
#define M3_UNWIND_SOMETIMES_FAST ARM || ARM64

/* Config is one atomic global. All implications from it are computed
* and cached in context/cursor instances, not globals. */
extern BOOL volatile m3_unwind_arm64_fast;

/* This is ARM64 ABI-mandated, what frame pointer register points to.
* This is a thread local linked list on the stack, for fast
* stackwalk to recover return addresses and frame pointer and no other registers.
* Also repurposed for 32bit x86. */
typedef struct _unw_context_fast_t {
  size_t Fp; /* Ebp */
  size_t Pc; /* Lr, Eip */
} unw_context_fast_t;

/* This is allocated with an allocator that does not honor 16byte alignment,
 * therefore, it is oversized and dynamically aligned. */
typedef struct _unw_context_t {
#if M3_UNWIND_HAS_FUNCTION_ENTRY
  UINT8 contextBytes[sizeof(CONTEXT) + 16];
  CONTEXT* pcontext; /* Points into contextBytes, for debugging convenience. */
#endif
#if M3_UNWIND_ALWAYS_FAST || M3_UNWIND_SOMETIMES_FAST
  unw_context_fast_t fast;
#endif
#if M3_UNWIND_SOMETIMES_FAST
  BOOL is_fast;
#endif
  UCHAR stack_aligned; /* frame 7, stack 15, switched with is_fast */
} unw_context_t;

/* Cursor is conceptually just context, but it
 * stores stack bounds as an optimization
 * and FunctionEntry to fix a fence post problem,
 * where init_local produces the first result, not step. */
typedef struct _unw_cursor_t {
  unw_context_t unw_context;
  SIZE_T StackLow;         /* to terminate/sanitize unwind at end of stack */
  SIZE_T StackHigh;        /* to terminate unwind at end of stack */
#if M3_UNWIND_HAS_FUNCTION_ENTRY
  PRUNTIME_FUNCTION FunctionEntry;
  size_t ImageBase;
#endif
#if M3_UNWIND_SOMETIMES_FAST
  BOOL is_fast;
#endif
  UCHAR stack_aligned; /* frame 7, stack 15, switched with is_fast */
} unw_cursor_t;

/* unw_getcontext must be a tailcall OR it must unwind its context.
 * Otherwise we will end up later unwinding through a returned stack.
 * Here we take effectively tailcall approach, by force inline, by macro.
 *  void unw_getcontext(unw_context_t* context);
 * RtlCaptureContext does not set LR. This is OK but impacts attempts to do fast
 * walk. */
int unw_getcontext_internal(unw_context_t* context);
PCONTEXT m3_unwind_wincontext(unw_context_t* uc);
#define unw_getcontext(c) (unw_getcontext_internal(c) ? RtlCaptureContext(m3_unwind_wincontext(c)) : 0)

void unw_get_reg(unw_cursor_t*, unsigned short, size_t*);
#define UNW_REG_IP 1
#define UNW_REG_SP 2

void unw_init_local(unw_cursor_t*, unw_context_t*);
int unw_step(unw_cursor_t*);

int unw_get_proc_name(unw_cursor_t*, char*, size_t, size_t*);
int unw_get_proc_info(unw_cursor_t*, unw_proc_info_t*);

#ifdef __cplusplus
}
#endif
#endif
