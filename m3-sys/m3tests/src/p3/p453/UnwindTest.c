#include "m3core.h"
#ifdef __cplusplus
extern "C" {
#endif

M3_NO_INLINE INTEGER UnwindTest_NoOpt (ADDRESS a)
{
  return *(volatile unsigned char*)&a;
}

#ifdef __cplusplus
}
#endif
