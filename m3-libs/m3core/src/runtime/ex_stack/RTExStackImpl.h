/* The target-independent part of native C++ exception handling (ex_stack).
   A Modula-3 raise is a C++ throw of _M3Exc carrying the RT0.RaiseActivation;
   the "catch (_M3Exc& ...)" clauses that M3C generates dispatch it.  Only the
   stack dump (RTExStack.PrintStack) needs a target's stack walker
   (RTStackC.c in the target's directory); raising does not. */

#ifndef __cplusplus
#error ex_stack needs C sources compiled as C++ (SYSTEM_CC with -x c++)
#endif

/* _M3Exc is the C++ exception type thrown by RTStack__ThrowM3Exc and caught
   by the "catch (_M3Exc& _m3exc)" clauses that M3C.m3 generates in each
   translation unit.  It must be a proper C++ struct (not inside extern "C")
   so that C++ EH type-matching works correctly.  The identical definition
   appears in the M3C.m3 preamble for generated translation units; ODR is
   satisfied because the layout is the same everywhere. */
struct _M3Exc { void* act; };

/* RTStack__ThrowM3Exc is defined outside any extern "C" block so that the
   C++ compiler's exception-handling machinery is fully engaged.  The
   extern "C" on the definition gives the symbol C linkage so that M3 code
   can call it via the EXTERNAL pragma in RTStack.i3. */
extern "C" void RTStack__ThrowM3Exc(void* act) {
  throw _M3Exc{act};
}

/* RTStack__NoHandler: whether the search phase of a raise from the caller
   would find no handler, so that, by 2.3.7, the RAISE itself is the error,
   to be reported there, before any FINALLY or LOCK clause runs and with the
   stack intact (#1637), as RTExFrame.Raise does under ex_frame.  RTExStack
   asks before it throws, and invokes the backstop if the answer is yes.

   A handler, for the search phase, is a landing pad whose action list
   catches the thrown _M3Exc: a "catch (_M3Exc&)" or "catch (...)" clause
   (M3C's TRY EXCEPT, TRY FINALLY and LOCK, MSIRToLLVM's TRY EXCEPT and
   RAISES check), or an exception specification (it would terminate).  A
   cleanup (MSIRToLLVM's TRY FINALLY and LOCK) is not.  This walks the
   stack as the search phase does, with the base unwind ABI only
   (_Unwind_Backtrace and the context accessors; O22: no C++ runtime), and
   reads each frame's LSDA, the language-specific data in the format the
   C++ personality reads: the call-site table, the action table and the
   type table.

   The answer is 1 only when the walk reached the end of the stack and found
   no handler, every LSDA on the way read in full.  Anything it cannot read
   (an encoding it does not know, a PC outside the call-site table, a type
   that is not _M3Exc's, an exception specification) counts as a handler,
   so that the raise goes ahead as before: the C++ runtime then makes the
   decision, and if it finds no handler, the terminate handler below
   reports.  On Windows (SEH, no _Unwind_Backtrace) and with ARM's EHABI or
   SJLJ unwinding the answer is always 0. */

#if !defined (_WIN32) && !defined (__ARM_EABI_UNWINDER__) && !defined (__USING_SJLJ_EXCEPTIONS__)
#include <unwind.h>
#include <stdint.h>
#include <string.h>

namespace {

/* DWARF exception-header pointer encodings (LSB, DW_EH_PE_*). */
enum {
  M3EH_absptr = 0x00, M3EH_uleb128 = 0x01, M3EH_udata2 = 0x02,
  M3EH_udata4 = 0x03, M3EH_udata8 = 0x04, M3EH_sleb128 = 0x09,
  M3EH_sdata2 = 0x0A, M3EH_sdata4 = 0x0B, M3EH_sdata8 = 0x0C,
  M3EH_pcrel = 0x10, M3EH_indirect = 0x80, M3EH_omit = 0xFF
};

uintptr_t m3eh_uleb (const uint8_t** p) {
  uintptr_t r = 0;  unsigned shift = 0;  uint8_t b;
  do { b = *(*p)++;  r |= (uintptr_t)(b & 0x7F) << shift;  shift += 7; } while (b & 0x80);
  return r;
}

intptr_t m3eh_sleb (const uint8_t** p) {
  uintptr_t r = 0;  unsigned shift = 0;  uint8_t b;
  do { b = *(*p)++;  r |= (uintptr_t)(b & 0x7F) << shift;  shift += 7; } while (b & 0x80);
  if ((b & 0x40) && shift < 8 * sizeof (r)) r |= ~(uintptr_t)0 << shift;
  return (intptr_t)r;
}

/* Read a pointer of encoding enc at *p into *v.  0 if enc is one this
   reader does not know (textrel, datarel, funcrel, aligned). */
int m3eh_read (const uint8_t** p, uint8_t enc, uintptr_t* v) {
  const uint8_t* start = *p;  uintptr_t r;
  if (enc == M3EH_omit) { *v = 0;  return 1; }
  switch (enc & 0x0F) {
  case M3EH_absptr:  memcpy (&r, *p, sizeof (r));  *p += sizeof (r);  break;
  case M3EH_uleb128: r = m3eh_uleb (p);  break;
  case M3EH_sleb128: r = (uintptr_t)m3eh_sleb (p);  break;
  case M3EH_udata2: { uint16_t x;  memcpy (&x, *p, 2);  *p += 2;  r = x;  break; }
  case M3EH_udata4: { uint32_t x;  memcpy (&x, *p, 4);  *p += 4;  r = x;  break; }
  case M3EH_udata8: { uint64_t x;  memcpy (&x, *p, 8);  *p += 8;  r = (uintptr_t)x;  break; }
  case M3EH_sdata2: { int16_t x;  memcpy (&x, *p, 2);  *p += 2;  r = (uintptr_t)(intptr_t)x;  break; }
  case M3EH_sdata4: { int32_t x;  memcpy (&x, *p, 4);  *p += 4;  r = (uintptr_t)(intptr_t)x;  break; }
  case M3EH_sdata8: { int64_t x;  memcpy (&x, *p, 8);  *p += 8;  r = (uintptr_t)x;  break; }
  default: return 0;
  }
  switch (enc & 0x70) {
  case 0: break;
  case M3EH_pcrel: if (r != 0) r += (uintptr_t)start;  break;
  default: return 0;
  }
  if (r != 0 && (enc & M3EH_indirect)) r = *(const uintptr_t*)r;
  *v = r;
  return 1;
}

int m3eh_size (uint8_t enc) {
  switch (enc & 0x0F) {
  case M3EH_absptr: return sizeof (uintptr_t);
  case M3EH_udata2: case M3EH_sdata2: return 2;
  case M3EH_udata4: case M3EH_sdata4: return 4;
  case M3EH_udata8: case M3EH_sdata8: return 8;
  default: return 0;
  }
}

/* Whether type_info ti is _M3Exc's.  Every image may have its own copy, so
   compare the Itanium C++ ABI type names ("6_M3Exc"): the name is the
   type_info's second word.  On arm64 Darwin its top bit marks a type whose
   type_info is not unique and is not part of the address. */
int m3eh_is_m3exc (const void* ti) {
  uintptr_t name = ((const uintptr_t*)ti)[1];
#if defined (__APPLE__) && defined (__aarch64__)
  name &= ~((uintptr_t)1 << 63);
#endif
  return name != 0 && strcmp ((const char*)name, "6_M3Exc") == 0;
}

enum { M3EH_NONE, M3EH_HANDLER, M3EH_UNKNOWN };

/* What the C++ personality's search phase would find in the frame whose
   LSDA is lsda, at pc ip, in the procedure that starts at func. */
int m3eh_scan (const uint8_t* lsda, uintptr_t ip, uintptr_t func) {
  const uint8_t *p = lsda, *ttBase = NULL, *csEnd, *actions;
  uintptr_t lpStart = func, ttOff, csLen;
  uint8_t lpEnc, ttEnc, csEnc;
  lpEnc = *p++;
  if (lpEnc != M3EH_omit && !m3eh_read (&p, lpEnc, &lpStart)) return M3EH_UNKNOWN;
  ttEnc = *p++;
  if (ttEnc != M3EH_omit) { ttOff = m3eh_uleb (&p);  ttBase = p + ttOff; }
  csEnc = *p++;
  csLen = m3eh_uleb (&p);
  csEnd = p + csLen;
  actions = csEnd;
  while (p < csEnd) {
    uintptr_t start, len, lp, action;
    if (!m3eh_read (&p, csEnc, &start) || !m3eh_read (&p, csEnc, &len)
        || !m3eh_read (&p, csEnc, &lp))
      return M3EH_UNKNOWN;
    action = m3eh_uleb (&p);
    if (ip < func + start) break;                  /* the table is sorted */
    if (ip >= func + start + len) continue;
    if (lp == 0) return M3EH_NONE;                 /* no landing pad */
    if (action == 0) return M3EH_NONE;             /* cleanup only */
    {
      const uint8_t* a = actions + action - 1;
      for (;;) {
        intptr_t filter = m3eh_sleb (&a);
        const uint8_t* next = a;
        intptr_t disp = m3eh_sleb (&a);
        if (filter > 0) {                          /* a catch clause */
          int sz = m3eh_size (ttEnc);
          const uint8_t* q;  uintptr_t ti;
          if (ttBase == NULL || sz == 0) return M3EH_UNKNOWN;
          q = ttBase - filter * sz;
          if (!m3eh_read (&q, ttEnc, &ti)) return M3EH_UNKNOWN;
          if (ti == 0 || m3eh_is_m3exc ((const void*)ti)) return M3EH_HANDLER;
        } else if (filter < 0) {                   /* an exception specification */
          return M3EH_UNKNOWN;
        }                                          /* 0: a cleanup */
        if (disp == 0) return M3EH_NONE;
        a = next + disp;
      }
    }
  }
  return M3EH_UNKNOWN;                             /* pc not in the table */
}

/* A frame's verdict depends only on its pc, so it is remembered by pc: the
   LSDA lookups (_Unwind_GetLanguageSpecificData, _Unwind_GetRegionStart)
   cost a search of the unwind tables each, about 1.5 us a frame with the
   nongnu libunwind that AMD64_LINUX links, which made a raise caught one
   frame up 16 times slower on magpie before this cache.  One word an entry,
   (pc << 2) | verdict, read and written atomically, so that threads may
   share it without a lock; a collision only costs a lookup.  64-bit targets
   only (user-space addresses fit in 62 bits).  Code unloaded (dlclose) and
   replaced at the same address would keep its old verdicts; nothing in cm3
   unloads Modula-3 code. */
enum { M3EH_CACHE = 4096 };
uintptr_t m3eh_cache[sizeof (uintptr_t) == 8 ? M3EH_CACHE : 1];

int m3eh_verdict (struct _Unwind_Context* ctx, uintptr_t ip) {
  const uint8_t* lsda = (const uint8_t*)_Unwind_GetLanguageSpecificData (ctx);
  if (lsda == NULL) return M3EH_NONE;
  return m3eh_scan (lsda, ip, _Unwind_GetRegionStart (ctx));
}

struct m3eh_walk { int verdict; };

_Unwind_Reason_Code m3eh_frame (struct _Unwind_Context* ctx, void* arg) {
  m3eh_walk* w = (m3eh_walk*)arg;
  int before = 0;
  uintptr_t ip = _Unwind_GetIPInfo (ctx, &before);
  if (ip == 0) return _URC_NO_REASON;
  if (!before) --ip;                       /* within the call, as the personality does */
  if (sizeof (uintptr_t) == 8 && (ip >> 62) == 0) {
    uintptr_t* e = &m3eh_cache[(ip ^ (ip >> 12)) % M3EH_CACHE];
    uintptr_t v = __atomic_load_n (e, __ATOMIC_RELAXED);
    if (v != 0 && (v >> 2) == ip) {
      w->verdict = (int)(v & 3);
    } else {
      w->verdict = m3eh_verdict (ctx, ip);
      __atomic_store_n (e, (ip << 2) | (uintptr_t)w->verdict, __ATOMIC_RELAXED);
    }
  } else {
    w->verdict = m3eh_verdict (ctx, ip);
  }
  return w->verdict == M3EH_NONE ? _URC_NO_REASON : _URC_NORMAL_STOP;
}

} /* namespace */

extern "C" unsigned char RTStack__NoHandler (void) {
  m3eh_walk w = { M3EH_NONE };
  _Unwind_Reason_Code r = _Unwind_Backtrace (m3eh_frame, &w);
  return r == _URC_END_OF_STACK && w.verdict == M3EH_NONE;
}

#else

extern "C" unsigned char RTStack__NoHandler (void) {
  return 0;
}

#endif

/* An _M3Exc that no handler catches reaches std::terminate, which by default
   prints "terminating due to uncaught exception of type _M3Exc".  RTExStack's
   module body installs a terminate handler that recovers the escaping _M3Exc
   by re-throwing it and hands its activation to RTException.ReportUnhandled,
   which prints the usual "Unhandled exception" report and aborts.  It is
   installed by an explicit call, not by a C++ static initializer, whose
   running is less dependable (e.g. under Visual C++ link-time code
   generation). */
#include <exception>
#include <stdlib.h>
extern "C" void RTException__ReportUnhandled(void* act, void* context /* Windows PCONTEXT */);

static void _m3_terminate_handler(void) {
  try { throw; }
  catch (_M3Exc& e) { RTException__ReportUnhandled(e.act, 0/*context*/); }
  catch (...) { }
  abort();
}

#ifdef _WIN32
/* On Windows a C++ exception that no handler catches does not reach
   std::terminate: the process ends with the exception's code, 0xE06D7363,
   and the report is never printed (m3tests r001 and others on AMD64_NT).
   So a top-level exception filter, which Windows calls before anything is
   unwound when nothing handles an exception, recovers the _M3Exc and
   reports it.  The thrown object and its type are in the exception record:
   ExceptionInformation[1] is the object, [2] its ThrowInfo, and on 64-bit
   targets [3] the image base that the ThrowInfo's fields are offsets
   from.  An exception of another type is left as it was.  RTSignal
   installs its own filter after this one, and hands it C++ exceptions. */
#include <windows.h>
#include <string.h>

static LPTOP_LEVEL_EXCEPTION_FILTER _m3_previous_filter;

static void* _m3_rva(ULONG_PTR base, int v) {
#ifdef _WIN64
  return v ? (void*)(base + (unsigned)v) : NULL;
#else
  (void)base;
  return (void*)(ULONG_PTR)(unsigned)v;
#endif
}

static int _m3_is_m3exc(const EXCEPTION_RECORD* r) {
  ULONG_PTR base;
  const int* throwInfo;      /* attributes, pmfnUnwind, pForwardCompat, pCatchableTypeArray */
  const int* types;          /* count, then that many CatchableType */
  const int* type;           /* properties, pType, ... */
  const char* descriptor;    /* pVFTable, spare, then the decorated name */
  int i;
  if (r->ExceptionCode != 0xE06D7363 || r->NumberParameters < 3)
    return 0;
#ifdef _WIN64
  if (r->NumberParameters < 4) return 0;
  base = r->ExceptionInformation[3];
#else
  base = 0;
#endif
  throwInfo = (const int*)r->ExceptionInformation[2];
  if (!throwInfo) return 0;
  types = (const int*)_m3_rva(base, throwInfo[3]);
  if (!types) return 0;
  for (i = 0; i < types[0]; ++i) {
    type = (const int*)_m3_rva(base, types[1 + i]);
    if (!type) continue;
    descriptor = (const char*)_m3_rva(base, type[1]);
    if (descriptor && strcmp(descriptor + 2 * sizeof(void*), ".?AU_M3Exc@@") == 0)
      return 1;
  }
  return 0;
}

static LONG WINAPI _m3_unhandled_filter(EXCEPTION_POINTERS* info) {
  const EXCEPTION_RECORD* r = info->ExceptionRecord;
  if (_m3_is_m3exc(r) && r->ExceptionInformation[1])
    RTException__ReportUnhandled(((_M3Exc*)r->ExceptionInformation[1])->act, info->ContextRecord);
  return _m3_previous_filter ? _m3_previous_filter(info) : EXCEPTION_CONTINUE_SEARCH;
}
#endif

extern "C" void RTStack__InstallTerminateHandler(void) {
  std::set_terminate(_m3_terminate_handler);
#ifdef _WIN32
  _m3_previous_filter = SetUnhandledExceptionFilter(_m3_unhandled_filter);
#endif
}
