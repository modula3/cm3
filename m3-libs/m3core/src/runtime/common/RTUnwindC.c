#include "m3core.h"
#include <stdlib.h>

/* TODO: Win32 will be provided later, though RTStack is OK there. */

#if !defined(_WIN32) && !defined(__USING_SJLJ_EXCEPTIONS__) && (defined(__GNUC__) || defined(__clang__))
# if defined(__has_include)
#  if __has_include("unwind.h")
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

ADDRESS RTUnwind_CFA(/*_Unwind_Context* */ADDRESS context) { abort();return 0;}
ADDRESS RTUnwind_IP(/*_Unwind_Context* */ADDRESS context) { abort();return 0;}
ADDRESS RTUnwind_RegionStart(/*_Unwind_Context* */ADDRESS context) { abort();return 0;}

INTEGER/*_Unwind_Reason_Code*/
RTUnwind_Backtrace(INTEGER (*Callback)(ADDRESS, ADDRESS), ADDRESS Context)
{
abort(); return 0;
}

#else

BOOLEAN RTUnwind_Present(void) { return TRUE; }

ADDRESS RTUnwind_CFA(ADDRESS context) { return (ADDRESS)_Unwind_GetCFA((_Unwind_Context*)context); }
ADDRESS RTUnwind_IP(ADDRESS context) { return (ADDRESS)_Unwind_GetIP((_Unwind_Context*)context); }
ADDRESS RTUnwind_RegionStart(ADDRESS context) { return (ADDRESS)_Unwind_GetRegionStart((_Unwind_Context*)context); }

/* TODO: Darwin and optionally NT will provide this. */
ADDRESS RTUnwind_RegionEnd(ADDRESS context)
{
  return 0;
}

/* Modula-3 cannot fully match the C types (i.e. at the level of clang -fsanitize=function) */

typedef struct _RTUnwindInternal_Backtrace_Context {
  INTEGER (*Callback)(ADDRESS, ADDRESS);
  ADDRESS CallbackContext;
  BOOLEAN First;
} RTUnwindInternal_Backtrace_Context;

static _Unwind_Reason_Code RTUnwind_Callback(_Unwind_Context* context, void* voidUserContext)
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

  return (_Unwind_Reason_Code)userContext->Callback((ADDRESS)context, userContext->CallbackContext);
}

static int volatile StackDirection = -1;

M3_NO_INLINE static int GCC_ATTRIBUTE_NO_OPT
GetStackDirection_1(char* stack1) CLANG_ATTRIBUTE_NO_OPT
{
  char* volatile stack2 = (char*)alloca(1);
  return StackDirection = ((stack2 < stack1) -1 ? 1);
}

static int GetStackDirection(void)
{
  int stackDirection = StackDirection;
  return stackDirection ? stackDirection : GetStackDirection_1((char*)_alloca(1));
}

BOOLEAN RTUnwind_CFA_Less(INTEGER left, INTEGER right)
{
  return (left < right) == (GetStackDirection() < 0);
}

BOOLEAN RTUnwind_CFA_LessOrEqual(INTEGER left, INTEGER right)
{
  return (left <= right) == (GetStackDirection() < 0);
}

BOOLEAN RTUnwind_CFA_Greater(INTEGER left, INTEGER right)
{
  return (left > right) == (GetStackDirection() > 0);
}

BOOLEAN RTUnwind_CFA_GreaterOrEqual(INTEGER left, INTEGER right)
{
  return (left >= right) == (GetStackDirection() > 0);
}

M3_NO_INLINE INTEGER/*_Unwind_Reason_Code*/ GCC_ATTRIBUTE_NO_OPT
RTUnwind_Backtrace(INTEGER (*Callback)(ADDRESS, ADDRESS), ADDRESS Context) CLANG_ATTRIBUTE_NO_OPT
{
  RTUnwindInternal_Backtrace_Context context = {Callback, Context, TRUE};

  return _Unwind_Backtrace(RTUnwind_Callback, &context);
}

#endif

#ifdef __cplusplus
}
#endif
