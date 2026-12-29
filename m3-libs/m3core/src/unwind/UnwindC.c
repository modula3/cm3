#include "m3core.h"
#include <stdlib.h>

/* TODO: Win32 will be provided later, though RTStack is OK there. */

#if !defined(_WIN32) && (defined(__GNUC__) || defined(__clang__))
# if defined(__has_include)
#  if __has_include(<unwind.h>)
#   define M3_HAS_UNWIND_BACKTRACE 1
#  endif
# else
#  define M3_HAS_UNWIND_BACKTRACE 1
# endif
#endif
#ifdef M3_HAS_UNWIND_BACKTRACE
#include "unwind.h"
#endif

M3_NO_INLINE void UnwindInternal_NoTailcall (GCC_ATTRIBUTE_UNUSED ADDRESS a) { }

#ifdef __cplusplus
extern "C" {
#endif

typedef ADDRESS (*UnwindFunctionType1)(/*struct _Unwind_Context* */ADDRESS context);
typedef INTEGER (*UnwindFunctionType2)(ADDRESS/*_Unwind_Trace_Fn*/ traceFunction, ADDRESS context);

#ifndef M3_HAS_UNWIND_BACKTRACE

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
  BOOLEAN First;
} UnwindInternal_Backtrace_Context;

void Unwind__Backtrace(void);

_Unwind_Reason_Code UnwindInternal__FlatBacktraceCallback (struct _Unwind_Context* context, _Unwind_Trace_Fn voidContext);

static _Unwind_Reason_Code UnwindInternal_BacktraceCallback (struct _Unwind_Context* context, void* voidContext)
{
  UnwindInternal_Backtrace_Context* userContext = (UnwindInternal_Backtrace_Context*)voidContext;

  /* Skip one frame.
  * It would be nice to skip frames until known address but "descriptor platforms"
  * such as IA64 preclude that.
  */
  if (userContext->First)
  {
    userContext->First = FALSE;
    return _URC_NO_REASON;
  }

  return UnwindInternal__FlatBacktraceCallback (context, userContext->Closure);
}

M3_NO_INLINE INTEGER/*_Unwind_Reason_Code*/ GCC_ATTRIBUTE_NO_OPT
Unwind_Backtrace (_Unwind_Trace_Fn closure) CLANG_ATTRIBUTE_NO_OPT
{
  UnwindInternal_Backtrace_Context userContext = {closure, TRUE};
  return UnwindInternal_Backtrace(UnwindInternal_BacktraceCallback, &userContext);
}

#endif

#ifdef __cplusplus
}
#endif
