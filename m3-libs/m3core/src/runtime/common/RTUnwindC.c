/*
* RTUnwind provides diagnostic stack walk over libgcc _Unwind_Backtrace, and
* (future) Darwin libunwind, (future) NT RtlVirtualUnwind/RtlLookupFunctionEntry,
* (future) NT/x86 Ebp.
* (future) Potentially exception dispatch with Modula-3 personality routine for non-C ex_stack.
*
* NT ARM(64) could use frame pointer, but that fails to walk past some functions, e.g. KiUserExceptionDispatcher.
*
* Modula-3 cannot fully match the C types (i.e. at the level of clang -fsanitize=function)
* _Unwind_Reason_Code and _Unwind_Context cannot be matched, therefore _Unwind_Trace_Fn also cannot be matched.
*
* Therefore M3_Unwind_Trace_Fn is a poorly typed _Unwind_Trace_Fn, that can match between RTUnwindC.c and M3C.
*
* RTUnwind aims to replace RTStack which cannot be simply efficienty implemented over _Unwind_Backtrace,
* but can be efficiently implemented over libunwind and on NT. Libunwind is not "builtin" enough on non-Darwin Unix.
*
* READONLY provides indirection so C does not know closure layout.
*
* TODO: Win32 will be provided later, though RTStack is OK there.
* TODO: Darwin and NT (non-leaves) will provide RTUnwind_RegionEnd.
*/
#include "m3core.h"
#include <stdlib.h>
#include <assert.h>

#if !defined(_WIN32) && !defined(__USING_SJLJ_EXCEPTIONS__)
# if defined(__has_include)
#  if __has_include("unwind.h")
#   define M3_HAS_UNWIND_BACKTRACE 1
#  endif
# elif defined(__GNUC__) || defined(__clang__)
#   define M3_HAS_UNWIND_BACKTRACE 1
# endif
#endif

#ifdef M3_HAS_UNWIND_BACKTRACE
#include "unwind.h"
#endif

#ifdef __cplusplus
extern "C" {
#endif

struct _Unwind_Context;
typedef struct _Unwind_Context _Unwind_Context;

typedef INTEGER M3_Unwind_Reason_Code;
typedef ADDRESS M3_Unwind_Context;
typedef M3_Unwind_Reason_Code (*M3_Unwind_Trace_Fn)(M3_Unwind_Context, ADDRESS);
#define M3_READONLY const *

/* The two allocas must be in different functions, and those not inlined: a
* compiler can place the allocas of one function in either order.  (Apple's
* clang for x86_64 has the second above the first, optimized.) */
M3_NO_INLINE static int GCC_ATTRIBUTE_NO_OPT GetStackDirection_2(char* stack1) CLANG_ATTRIBUTE_NO_OPT
{
  char* volatile stack2 = (char*)alloca(1);
  int stackDirection = ((stack2 < stack1) ? -1 : 1);
  assert(stack1 != stack2);
#if defined(__hppa__) || defined(__hppa) || defined(__hppa64__)
  assert(stackDirection > 0);
#else
  assert(stackDirection < 0);
#endif
  return stackDirection;
}

M3_NO_INLINE static int GCC_ATTRIBUTE_NO_OPT GetStackDirection(void) CLANG_ATTRIBUTE_NO_OPT
{
  return GetStackDirection_2((char*)alloca(1));
}

BOOLEAN RTUnwind_StackGrowsDown(void)
{
  return GetStackDirection() < 0;
}

ADDRESS RTUnwind_RegionEnd(M3_Unwind_Context context)
{
  return 0;
}

#ifndef M3_HAS_UNWIND_BACKTRACE

BOOLEAN RTUnwind_Present(void) { return FALSE; }

ADDRESS RTUnwind_CFA(M3_Unwind_Context context) { abort();return 0;}
ADDRESS RTUnwind_IP(M3_Unwind_Context context) { abort();return 0;}
ADDRESS RTUnwind_RegionStart(M3_Unwind_Context context) { abort();return 0;}
M3_Unwind_Reason_Code RTUnwind_Backtrace(M3_Unwind_Trace_Fn M3_READONLY Closure) { abort(); return 0; }
ADDRESS RTUnwind_IPInfo(M3_Unwind_Context context, BOOLEAN* var_ip_before_insn) { abort(); return 0; }

#else

BOOLEAN RTUnwind_Present(void) { return TRUE; }

ADDRESS RTUnwind_CFA(M3_Unwind_Context context) { return (ADDRESS)_Unwind_GetCFA((_Unwind_Context*)context); }

ADDRESS RTUnwind_IP(M3_Unwind_Context context) { return (ADDRESS)_Unwind_GetIP((_Unwind_Context*)context); }

ADDRESS RTUnwind_IPInfo(M3_Unwind_Context context, BOOLEAN* var_ip_before_insn)
{
  int ip_before_insn = 0;
  ADDRESS ip = (ADDRESS)_Unwind_GetIPInfo((_Unwind_Context*)context, &ip_before_insn);
  *var_ip_before_insn = !!ip_before_insn;
  return ip;
}

ADDRESS RTUnwind_RegionStart(M3_Unwind_Context context) { return (ADDRESS)_Unwind_GetRegionStart((_Unwind_Context*)context); }

M3_Unwind_Reason_Code RTUnwind__InternalCallback(M3_Unwind_Context, M3_Unwind_Trace_Fn M3_READONLY Closure);

typedef struct _RTUnwindInternal_Backtrace_Context {
  M3_Unwind_Trace_Fn M3_READONLY Closure;
  BOOLEAN First;
} RTUnwindInternal_Backtrace_Context;

static _Unwind_Reason_Code RTUnwind_Callback(_Unwind_Context* context, void* voidUserContext)
{
  RTUnwindInternal_Backtrace_Context* userContext = (RTUnwindInternal_Backtrace_Context*)voidUserContext;

  /* Skip one frame.
  * It would be nice to skip frames until known address but "descriptor platforms"
  * such as IA64 preclude that, when function pointer is pointer to struct{pointers to code bytes, environment}.
  */
  if (userContext->First)
  {
    userContext->First = FALSE;
    return _URC_NO_REASON;
  }

  return (_Unwind_Reason_Code)RTUnwind__InternalCallback((M3_Unwind_Context)context, userContext->Closure);
}

/* Inlining this breaks the skipping of one frame. */
M3_NO_INLINE void GCC_ATTRIBUTE_NO_OPT
RTUnwind_Backtrace (M3_Unwind_Trace_Fn M3_READONLY Closure) CLANG_ATTRIBUTE_NO_OPT
{
  RTUnwindInternal_Backtrace_Context context = {Closure, TRUE};

  /* returned _Unwind_Reason_Code is not very useful and varies across implementations, ignore */
  (void)_Unwind_Backtrace(RTUnwind_Callback, &context);
}

#endif

#ifdef __cplusplus
}
#endif
