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
