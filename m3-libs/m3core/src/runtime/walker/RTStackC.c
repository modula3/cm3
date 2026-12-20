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

#define Closure      RTStack_Closure
#define FlatCallback RTStack_FlatCallback
#define Frame        RTStack_Frame

#ifdef __cplusplus
extern "C" {
#endif

INTEGER RTStack_Has_walker (void)
{
    return TRUE;
}

/* Frame prefix must match RTStack.Frame. Modula-3 uses pc, sp, start_ip, end_ip. */
typedef struct {
  WORD_T pc;
  WORD_T sp;
  unw_word_t start_ip;
  unw_word_t end_ip;
/* After this is private to this file. */
  INTEGER lock;
  unw_cursor_t cursor;
  unw_context_t uc;
} Frame;

typedef void (*Closure)(Frame* frame);
typedef void (*FlatCallback)(Closure closure, Frame* frame);

#define FrameLock ((INTEGER)((sizeof(size_t) >= 8) ? 0x1234567890 : 0x12345678))

/*---------------------------------------------------------------------------*/
/*
 * Populate proc_info fields (start_ip, end_ip, lsda, persFn) for the
 * frame identified by the libunwind cursor in *f.
 */

void RTStack__GetProcInfo(Frame *f) {
  int res = 0;
  unw_proc_info_t info = {0};

  res = unw_get_proc_info(&f->cursor, &info);
  if (res < 0) {
    printf("unw_get_proc_info error\n");
    abort();
  }
  f->start_ip = info.start_ip;
  f->end_ip   = info.end_ip;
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

  res = unw_get_proc_name (&f->cursor, name, name_len, &ofp);
  if (res == 0)
    return name;

  free (name);
  return 0;
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE CallWithCurrentFrame (closure: Closure; PROCEDURE flatCallback(closure; frame: Frame)
* This function serves to hide the size and alignment of Frame
* from Modula-3. In practise Closure is a nested function that C/C++ cannot directly call.
*
* The current frame is passed to flatCallback and on to closure.
*/
M3_NO_INLINE
void RTStackC__CallWithCurrentFrame (Closure closure, FlatCallback flatCallback)
{
  Frame f = {0};

  f.lock = FrameLock;
  unw_getcontext(&f.uc);
  unw_init_local(&f.cursor, &f.uc);

  /* Step out of this frame to honor contract. */
  /* Twice because of the closure wrapper. */
  unw_step(&f.cursor);
  unw_step(&f.cursor);

  unw_get_reg(&f.cursor, UNW_REG_IP, &f.pc);
  unw_get_reg(&f.cursor, UNW_REG_SP, &f.sp);

  RTStack__GetProcInfo(&f);

  flatCallback (closure, &f);

  if (f.lock != FrameLock) abort(); /* avoid tail call (passing address of local makes that already unlikely) */
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE PreviousFrame (frame: Frame)
   Return the stack frame that called "frame".  Returns with pc = NIL if
   "frame" is the first frame on the stack or its predecessor is ill-formed.
   */
M3_NO_INLINE
void RTStack__PreviousFrame (Frame* frame)
{
  if (frame->lock != FrameLock) abort();

  int res = unw_step(&frame->cursor);
  if (res > 0) {
    unw_get_reg(&frame->cursor, UNW_REG_IP, &frame->pc);
    unw_get_reg(&frame->cursor, UNW_REG_SP, &frame->sp);
    RTStack__GetProcInfo(frame);
  } else {
    frame->pc = 0;
    frame->sp = 0;
  }

  if (frame->lock != FrameLock) abort();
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

#undef Closure
#undef FlatCallback
#undef Frame