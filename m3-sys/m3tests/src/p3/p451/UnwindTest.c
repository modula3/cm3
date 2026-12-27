#include "m3core.h"
#ifdef __cplusplus
extern "C" {
#endif

M3_NO_INLINE INTEGER GCC_ATTRIBUTE_NO_OPT UnwindTest_NoOpt (ADDRESS a) CLANG_ATTRIBUTE_NO_OPT
{
  return *(volatile unsigned char*)&a;
}

#ifdef __cplusplus
}
#endif
