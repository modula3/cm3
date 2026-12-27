#include "m3core.h"
#include <stdlib.h>
#ifndef _WIN32
#include "unwind.h"
#endif
#ifdef __cplusplus
extern "C" {
#endif

M3_NO_INLINE void UnwindInternal_NoTailcall (GCC_ATTRIBUTE_UNUSED ADDRESS a) { }

#if defined (_WIN32) || !(defined (__GNUC__) || defined (__clang__))

/* TODO: Win32 will be provided later, though RTStack is OK there. */
BOOLEAN Unwind_Present (void) { return FALSE; }

ADDRESS Unwind_CFA (/*struct _Unwind_Context* */ADDRESS context) { abort ();return 0;}
ADDRESS Unwind_IP (/*struct _Unwind_Context* */ADDRESS context) { abort ();return 0;}
ADDRESS Unwind_RegionStart (/*struct _Unwind_Context* */ADDRESS context) { abort ();return 0;}

INTEGER/*_Unwind_Reason_Code*/ UnwindInternal_Backtrace(ADDRESS/*_Unwind_Trace_Fn*/ traceFunction, ADDRESS context)
{
abort (); return 0;
}

#else

BOOLEAN Unwind_Present (void) { return TRUE; }

ADDRESS Unwind_CFA (ADDRESS context) { return (ADDRESS)_Unwind_GetCFA ((struct _Unwind_Context*)context); }
ADDRESS Unwind_IP (ADDRESS context) { return (ADDRESS)_Unwind_GetIP ((struct _Unwind_Context*)context); }
ADDRESS Unwind_RegionStart (ADDRESS context) { return (ADDRESS)_Unwind_GetRegionStart ((struct _Unwind_Context*)context); }

/* An extra callback layer is provided in C because
* - We want to skip internal frames.
*   For Unwind and RTUnwind to skip frames seems redundant and unnecessary.
*   RTUnwind skipping is enough (really, these two layers could be combined),
* - We cannot place a nested function into a record,
*   therefore having a record be the context to the Modula-3 flat callback, to bundle
*   the user callback and the ignore state.
*/
typedef struct _UnwindInternal_Backtrace_Context {
  _Unwind_Trace_Fn Closure; /* Modula-3 nested function, assumed to fit in a pointer */
  BOOLEAN Ignore;
} UnwindInternal_Backtrace_Context;

void Unwind__Backtrace(void);
_Unwind_Reason_Code UnwindInternal__FlatBacktraceCallback (struct _Unwind_Context* context, _Unwind_Trace_Fn voidContext);

static _Unwind_Reason_Code UnwindInternal_BacktraceCallback (struct _Unwind_Context* context, void* voidContext)
{
  /* Ignore frames until our known caller. */
  UnwindInternal_Backtrace_Context* userContext = (UnwindInternal_Backtrace_Context*)voidContext;
  if (userContext->Ignore)
  {
    userContext->Ignore = (Unwind_RegionStart ((ADDRESS)context) != (ADDRESS)Unwind__Backtrace);
    return _URC_NO_REASON;
  }
  return UnwindInternal__FlatBacktraceCallback (context, userContext->Closure);
}

INTEGER/*_Unwind_Reason_Code*/ UnwindInternal_Backtrace (_Unwind_Trace_Fn closure)
{
  UnwindInternal_Backtrace_Context userContext = {closure, TRUE};
  return _Unwind_Backtrace(UnwindInternal_BacktraceCallback, &userContext);
}

#endif

#ifdef __cplusplus
}
#endif
