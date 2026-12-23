#include "m3core.h"
#include <assert.h>

#ifdef __cplusplus
extern "C" {
#endif

static int volatile stack_growth_direction;

M3_NO_INLINE
static INTEGER get_stack_growth_direction_1 (char* stack1)
{
    char* volatile stack2 = (char*)alloca (1);
    assert (stack1 != stack2);
    return (stack2 < stack1) ? -1 : 1;
}

INTEGER RTStackGrows__Get (void)
{
    int result = stack_growth_direction;
    char* volatile stack1;
    if (!result)
    {
       stack1 = (char*)alloca (1);
       result = stack_growth_direction = get_stack_growth_direction_1 (stack1);
    }
    /* We know the direction in many cases and can check it. */
#if defined (__aarch64__) \
 || defined (__alpha__)   \
 || defined (__amd64)     \
 || defined (__arm__)     \
 || defined (__arm64__)   \
 || defined (__i386)      \
 || defined (__i386__)    \
 || defined (__ia64__)    \
 || defined (__powerpc)   \
 || defined (__ppc64__)   \
 || defined (__sparc)     \
 || defined (__x86_64__)
    assert (result == -1);
#elif defined (__hppa__) || defined (__hppa) || defined (__hppa64__)
    assert (result == 1);
#endif
    return result;
}

#ifdef __cplusplus
} /* extern "C" */
#endif
