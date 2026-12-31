/* Copyright (C) 2005, Purdue Research Foundation                  */
/* All rights reserved.                                            */
/* See the file COPYRIGHT-PURDUE for a full description.           */

#ifndef INCLUDED_M3CORE_H
#include "m3core.h"
#endif
#ifdef __APPLE__
#include <mach/mach.h>
#include <mach/thread_act.h>
#if defined(__ppc__) || defined(__ppc64__)
#include <architecture/ppc/cframe.h>
#endif
#endif /* Apple */

M3_EXTERNC_BEGIN

#ifndef __APPLE__

void ThreadApple__Dummy(void) { } /* avoid empty file */

#else /* Apple */

BOOLEAN
ThreadPThread__SuspendThread (m3_pthread_t mt)
{
  kern_return_t status = { 0 };
  mach_port_t mach_thread = PTHREAD_FROM_M3(mt);
  status = thread_suspend(mach_thread);
  if (status != KERN_SUCCESS)
  {
    fprintf(stderr, "thread_suspend returned %d instead of %d\n",
            (int)status, (int)KERN_SUCCESS);
    return FALSE;
  }
  status = thread_abort_safely(mach_thread);
  if (status != KERN_SUCCESS)
  {
    fprintf(stderr, "thread_abort_safely returned %d instead of %d\n",
            (int)status, (int)KERN_SUCCESS);
    status = thread_resume(mach_thread);
    if (status != KERN_SUCCESS)
    {
      fprintf(stderr, "thread_resume returned %d instead of %d\n",
              (int)status, (int)KERN_SUCCESS);
      abort();
    }
    return FALSE;
  }
  return TRUE;
}

BOOLEAN
ThreadPThread__RestartThread (m3_pthread_t mt)
{
  mach_port_t mach_thread = PTHREAD_FROM_M3(mt);
  return thread_resume(mach_thread) == KERN_SUCCESS;
}

#ifdef __ppc__
typedef ppc_thread_state_t m3_thread_state_t;
#define M3_THREAD_STATE       PPC_THREAD_STATE
#define M3_THREAD_STATE_COUNT PPC_THREAD_STATE_COUNT
#define M3_STACK_REGISTER     r1
#define M3_STACK_ADJUST       C_RED_ZONE
#endif /* ppc */

#ifdef __ppc64__
typedef ppc_thread_state64_t m3_thread_state_t;
#define M3_THREAD_STATE       PPC_THREAD_STATE64
#define M3_THREAD_STATE_COUNT PPC_THREAD_STATE64_COUNT
#define M3_STACK_REGISTER     r1
#define M3_STACK_ADJUST       C_RED_ZONE
#endif /* ppc64 */

#ifdef __i386__
typedef i386_thread_state_t m3_thread_state_t;
#define M3_THREAD_STATE       i386_THREAD_STATE
#define M3_THREAD_STATE_COUNT i386_THREAD_STATE_COUNT
#define M3_STACK_REGISTER     esp
#define M3_STACK_ADJUST       0
#endif /* i386 */

#ifdef __x86_64__
typedef x86_thread_state64_t  m3_thread_state_t;
#define M3_THREAD_STATE       x86_THREAD_STATE64
#define M3_THREAD_STATE_COUNT x86_THREAD_STATE64_COUNT
#define M3_STACK_REGISTER     rsp
#define M3_STACK_ADJUST       128
/* ZMM, YMM or XMM: the first that the processor has */
#define M3_VECTOR_STATES      { x86_AVX512_STATE64, x86_AVX512_STATE64_COUNT }, \
                              { x86_AVX_STATE64,    x86_AVX_STATE64_COUNT    }, \
                              { x86_FLOAT_STATE64,  x86_FLOAT_STATE64_COUNT  }
typedef x86_avx512_state64_t  m3_vector_state_t; /* the largest */
#endif /* amd64 */

#ifdef __arm__
typedef struct arm_thread_state m3_thread_state_t;
#define M3_THREAD_STATE         ARM_THREAD_STATE
#define M3_THREAD_STATE_COUNT   ARM_THREAD_STATE_COUNT
#define M3_STACK_ADJUST         0
#endif /* arm */

#ifdef __arm64__
/* TODO ARM ARM_UNIFIED ARM64? */
typedef _STRUCT_ARM_THREAD_STATE64 m3_thread_state_t;
#define M3_THREAD_STATE            ARM_THREAD_STATE64
#define M3_THREAD_STATE_COUNT      ARM_THREAD_STATE64_COUNT
#define M3_STACK_ADJUST            0
#define M3_VECTOR_STATES           { ARM_NEON_STATE64, ARM_NEON_STATE64_COUNT }
typedef arm_neon_state64_t         m3_vector_state_t;
#endif /* arm64 */

void
ThreadPThread__ProcessStopped (m3_pthread_t mt, ADDRESS top, ADDRESS context,
                               ADDRESS regbottom, ADDRESS bsp, void (*p)(ADDRESS start, ADDRESS limit))
{
  char *sp = { 0 };
  m3_thread_state_t state = { 0 };
  kern_return_t status = { 0 };
  mach_msg_type_number_t thread_state_count = M3_THREAD_STATE_COUNT;

  if (!top) return;
  status = thread_get_state(PTHREAD_FROM_M3(mt),
                            M3_THREAD_STATE, (thread_state_t)&state,
                            &thread_state_count);
  if (status != KERN_SUCCESS)
  {
    fprintf(stderr, "thread_get_state returned %d instead of %d\n",
            (int)status, (int)KERN_SUCCESS);
    abort();
  }
  if (thread_state_count != M3_THREAD_STATE_COUNT)
  {
    fprintf(stderr,
            "thread_get_state returned thread_state_count %d instead of %d\n",
            (int)thread_state_count, (int)M3_THREAD_STATE_COUNT);
    abort();
  }
#if defined(__arm__) || defined(__arm64__)
  sp = (char*)__darwin_arm_thread_state64_get_sp(state);
#else
  sp = (char*)(state.M3_STACK_REGISTER);
#endif
  sp -= M3_STACK_ADJUST;
  /* process the stack */
  assert(context == 0);
  if (sp < top)
      p(sp, top);
  else if (sp > top)
      p(top, sp);
  /* process the registers */
  p((ADDRESS)&state, (ADDRESS)(&state + 1));

#ifdef M3_VECTOR_STATES
  /* And the vector registers: memmove copies through them, so a thread
     stopped while it copies an array of references may have some there and
     nowhere else.  The union aligns them for the scan. */
  {
    static const struct { thread_state_flavor_t flavor; mach_msg_type_number_t count; }
      states[] = { M3_VECTOR_STATES };
    union { m3_vector_state_t state; void* align; } vector;
    size_t i = { 0 };
    status = KERN_FAILURE;
    for (i = 0; status != KERN_SUCCESS && i < sizeof(states) / sizeof(states[0]); ++i)
    {
      mach_msg_type_number_t count = states[i].count;
      memset(&vector, 0, sizeof(vector));
      status = thread_get_state(PTHREAD_FROM_M3(mt), states[i].flavor,
                                (thread_state_t)&vector.state, &count);
    }
    if (status != KERN_SUCCESS)
    {
      fprintf(stderr, "thread_get_state returned %d instead of %d\n",
              (int)status, (int)KERN_SUCCESS);
      abort();
    }
    p((ADDRESS)&vector, (ADDRESS)(&vector + 1));
#if defined(__x86_64__)
    /* x86_avx_state64_t and x86_avx512_state64_t have what is beyond XMM 4
       bytes past a multiple of 8, where that scan did not look. */
    memmove(&vector, (char*)&vector + 4, sizeof(vector) - 4);
    p((ADDRESS)&vector, (ADDRESS)(&vector + 1));
#endif
  }
#endif
}

#endif /* Apple */

M3_EXTERNC_END
