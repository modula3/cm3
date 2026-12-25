/* Copyright (C) 1990, Digital Equipment Corporation           */
/* All rights reserved.                                        */
/* See the file COPYRIGHT for a full description.              */
/* Last modified on Thu May  4 09:34:11 PDT 1995 by kalsow     */
/*      modified on Tue May 18 13:21:11 PDT 1993 by muller     */
/*      modified on Tue Jan 19 15:20:48 PST 1993 by burrows    */

/* This file implements the stack walking functions of
   the RTStack interface. */

#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <setjmp.h>
#include <signal.h>
#if defined (_WIN32) || defined (__CYGWIN__)
#include "m3unwind.h"
#else
#include <libunwind.h>
#endif
#include "m3core.h"

#ifdef __cplusplus
extern "C" {
#endif

INTEGER RTStack_Has_walker (void)
{
    return TRUE;
}

/* External M3 allocator, avoids a memory leak in CurFrame. */
char * RTException__AllocBuf (INTEGER size);

/* Frame must match RTStack.Frame. */
typedef struct {
  WORD_T pc;
  WORD_T sp;
  INTEGER lock;
  WORD_T exceptionRef;
  INTEGER tTypeIndex;
  unw_cursor_t *cursor;
  unw_word_t start_ip;
  unw_word_t end_ip;
  unw_word_t lsda;
  unw_word_t persFn;
  unw_word_t landingPad;
} Frame;

#define FrameLock ((INTEGER)((sizeof(size_t) >= 8) ? 0x1234567890 : 0x12345678))

/*---------------------------------------------------------------------------*/
/*
 * Populate proc_info fields (start_ip, end_ip, lsda, persFn) for the
 * frame identified by the libunwind cursor in *f.
 */

void RTStack__GetProcInfo(Frame *f) {
  int res = 0;
  unw_proc_info_t info = {0};

  res = unw_get_proc_info(f->cursor, &info);
  if (res < 0) {
    printf("unw_get_proc_info error\n");
    abort();
  }
  f->start_ip = info.start_ip;
  f->end_ip   = info.end_ip;
  f->lsda     = info.lsda;
  f->persFn   = info.handler;
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE ProcName (READONLY f: Frame): ADDRESS;
   Return the null-terminated constant string that names the procedure
   corresponding to the stack frame "f".  Returns NIL if no name is
   known. */

char* RTStack__ProcName (Frame *f)
{
  int res = 0;
  char *name = 0;
  long name_len = 50;
  unw_word_t ofp = 0;

  /* Small leak is acceptable, only called for debug/diagnostic output. */
  name = (char *) calloc (1, name_len);

  res = unw_get_proc_name (f->cursor, name, name_len, &ofp);
  if (res == 0)
    return name;

  free (name);
  return 0;
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE CurrentFrame (VAR(*OUT*) f: Frame)
 * PROCEDURE FrameFromContext (VAR(*OUT*) f: Frame; context: ADDRESS)
 * Returns the frame that corresponds to the caller of this function,
 * or corresponding to context if provided (skips past KiUserExceptionDispatch on Windows).
 *
 * Carefully structured so CurFrame is still its callers frame, and mostly share code with FrameFromContext.
 */
static
void RTStack__FrameInternal (Frame *f, unw_context_t *uc, ADDRESS context)
{
  unw_cursor_t *cursor = 0;
  unw_word_t ip = 0, sp = 0;

  /* Allocate from the M3 heap so the cursor lifetime is managed there. */
  cursor = (unw_cursor_t *)  RTException__AllocBuf(sizeof(unw_cursor_t));

  f->lock = FrameLock;
#if defined (_WIN32) || defined (__CYGWIN__)
  if (context)
  {
#if M3UNWIND_I386
    uc->fast.Fp = ((PCONTEXT)context)->Ebp;
    uc->fast.Pc = ((PCONTEXT)context)->Eip;
#else
    *m3_unwind_wincontext (uc) = *(PCONTEXT)context;
    uc->is_fast = FALSE;
#endif
  }
#endif
  unw_init_local(cursor, uc);

  /* Step out of this frame so cursor remains valid,
  * unless Win32 gave a specific start, presumed above this frame. */
#if defined (_WIN32) || defined (__CYGWIN__)
  if (!context)
#endif
    unw_step(cursor);

  unw_get_reg(cursor, UNW_REG_IP, &ip);
  unw_get_reg(cursor, UNW_REG_SP, &sp);

  f->cursor = cursor;
  f->pc     = ip;
  f->sp     = sp;
  RTStack__GetProcInfo(f);

  if (f->lock != FrameLock) abort();
}

void RTStack__FrameFromContext (Frame *f, ADDRESS context)
{
#define RTSTACK_FRAME_FROM_CONTEXT                                          \
  /* Allocate from the M3 heap so the cursor lifetime is managed there. */  \
  unw_context_t *uc = (unw_context_t*)RTException__AllocBuf (sizeof (*uc)); \
  unw_getcontext (uc);                                                      \
  RTStack__FrameInternal (f, uc, context);                                  \
  if (f->lock != FrameLock) abort(); /* and not a tail call */              \

  RTSTACK_FRAME_FROM_CONTEXT
}

void RTStack__CurFrame (Frame *f)
{
  ADDRESS context = 0;
  RTSTACK_FRAME_FROM_CONTEXT
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE PreviousFrame (READONLY callee: Frame;  VAR(*OUT*) caller: Frame)
   Return the stack frame that called "callee".  Returns with pc = NIL if
   "callee" is the first frame on the stack or its predecessor is ill-formed.
   */

void RTStack__PrevFrame (Frame* callee, Frame* caller)
{
  unw_word_t ip = 0, sp = 0;
  int res = 0;

  if (!callee->cursor)           abort();
  if (callee->lock != FrameLock) abort();

  *caller = *callee;

  res = unw_step(caller->cursor);
  if (res > 0) {
    unw_get_reg(caller->cursor, UNW_REG_IP, &ip);
    unw_get_reg(caller->cursor, UNW_REG_SP, &sp);

    caller->pc = ip;
    caller->sp = sp;
    RTStack__GetProcInfo(caller);
  } else {
    caller->pc = 0;
    caller->sp = 0;
  }

  if (caller->lock != FrameLock) abort();
}

/*
//a test of generating a backtrace with libunwind.
//
void show_backtrace (void) {
  unw_cursor_t cursor; unw_context_t uc;
  unw_word_t ip, sp;

  int ret;
  char name[50];
  size_t name_len = 50;
  unw_word_t ofp;

  unw_getcontext(&uc);
  unw_init_local(&cursor, &uc);
  while (unw_step(&cursor) > 0) {
    unw_get_reg(&cursor, UNW_REG_IP, &ip);
    unw_get_reg(&cursor, UNW_REG_SP, &sp);
    printf ("ip = %llx, sp = %llx\n", (long long) ip, (long long) sp);

    ret = unw_get_proc_name(&cursor, name, name_len, &ofp);
    printf("name %s\n",name);
  }
}
*/

#ifdef __cplusplus
} /* extern "C" */
#endif

