#include "m3core.h"
#ifdef __cplusplus
extern "C" {
#endif

M3_NO_INLINE
ADDRESS UnwindTest_NoOpt(ADDRESS a)
{
  return a;
}

#ifdef __cplusplus
}
#endif
