#include "m3core.h"
#include <stdlib.h>

/* TODO: Win32 will be provided later, though RTStack is OK there. */

#if !defined(_WIN32) && !defined(__USING_SJLJ_EXCEPTIONS__) && (defined(__GNUC__) || defined(__clang__))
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

struct _Unwind_Context;
typedef struct _Unwind_Context _Unwind_Context;

#ifdef __cplusplus
extern "C" {
#endif

#ifndef M3_HAS_UNWIND_BACKTRACE

BOOLEAN Unwind_Present(void) { return FALSE; }

ADDRESS Unwind_CFA(/*_Unwind_Context* */ADDRESS context) { abort();return 0;}
ADDRESS Unwind_IP(/*_Unwind_Context* */ADDRESS context) { abort();return 0;}
ADDRESS Unwind_RegionStart(/*_Unwind_Context* */ADDRESS context) { abort();return 0;}

INTEGER/*_Unwind_Reason_Code*/ Unwind_Backtrace(ADDRESS/*_Unwind_Trace_Fn*/ traceFunction)
{
abort(); return 0;
}

#else

BOOLEAN Unwind_Present(void) { return TRUE; }

ADDRESS Unwind_CFA(ADDRESS context) { return (ADDRESS)_Unwind_GetCFA((_Unwind_Context*)context); }
ADDRESS Unwind_IP(ADDRESS context) { return (ADDRESS)_Unwind_GetIP((_Unwind_Context*)context); }
ADDRESS Unwind_RegionStart(ADDRESS context) { return (ADDRESS)_Unwind_GetRegionStart((_Unwind_Context*)context); }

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

unsigned char UnwindInternal__FlatBacktraceCallback(_Unwind_Context* context, _Unwind_Trace_Fn closure);

static _Unwind_Reason_Code UnwindInternal_BacktraceCallback(_Unwind_Context* context, void* voidUserContext)
{
  UnwindInternal_Backtrace_Context* userContext = (UnwindInternal_Backtrace_Context*)voidUserContext;

  /* Skip one frame.
  * It would be nice to skip frames until known address but "descriptor platforms"
  * such as IA64 preclude that, when function pointer is pointer to struct{pointers to code bytes, environment}.
  */
  if (userContext->First)
  {
    userContext->First = FALSE;
    return _URC_NO_REASON;
  }

  return (_Unwind_Reason_Code)UnwindInternal__FlatBacktraceCallback(context, userContext->Closure);
}

M3_NO_INLINE INTEGER/*_Unwind_Reason_Code*/ GCC_ATTRIBUTE_NO_OPT
Unwind_Backtrace(_Unwind_Trace_Fn closure) CLANG_ATTRIBUTE_NO_OPT
{
  UnwindInternal_Backtrace_Context userContext = {closure, TRUE};
  return _Unwind_Backtrace(UnwindInternal_BacktraceCallback, &userContext);
}

#endif

#ifdef __cplusplus
}
#endif
