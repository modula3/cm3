#include "m3core.h"
#ifdef __cplusplus
extern "C" {
#endif

M3_NO_INLINE ADDRESS UnwindTest_NoOpt (ADDRESS a) { return a; }
M3_NO_INLINE void UnwindTest_NoTailcall (void) { }

#ifdef __cplusplus
}
#endif
