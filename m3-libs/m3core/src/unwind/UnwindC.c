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

static ADDRESS Unwind_abort_1 (/*struct _Unwind_Context* */ADDRESS context) { abort ();return 0;}
static INTEGER Unwind_abort_2 (ADDRESS/*_Unwind_Trace_Fn*/ traceFunction, ADDRESS context) { abort ();return 0;}

extern const UnwindFunctionType1 Unwind_CFA = Unwind_abort_1;
extern const UnwindFunctionType1 Unwind_IP = Unwind_abort_1;
extern const UnwindFunctionType1 Unwind_RegionStart = Unwind_abort_1;
extern const UnwindFunctionType2 UnwindInternal_Backtrace= Unwind_abort_2;

#else

BOOLEAN Unwind_Present (void) { return TRUE; }

extern const UnwindFunctionType1 Unwind_CFA = (UnwindFunctionType1)_Unwind_GetCFA;
extern const UnwindFunctionType1 Unwind_IP = (UnwindFunctionType1)_Unwind_GetIP;
extern const UnwindFunctionType1 Unwind_RegionStart = (UnwindFunctionType1)_Unwind_GetRegionStart;
extern const UnwindFunctionType2 UnwindInternal_Backtrace = (UnwindFunctionType2)_Unwind_Backtrace;

#endif

#ifdef __cplusplus
}
#endif
