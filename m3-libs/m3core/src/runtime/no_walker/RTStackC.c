/* Copyright (C) 1995, Digital Equipment Corporation           */
/* All rights reserved.                                        */
/* See the file COPYRIGHT for a full description.              */
/* Last modified on Thu May  4 09:13:59 PDT 1995 by kalsow     */

/* This file implements the default stack walking functions of
   the RTStack interface for platforms that don't support stack
   walking. */

#ifdef _MSC_VER
#pragma warning(disable:4514) /* unused inline function */
#pragma warning(disable:4100) /* unused parameter */
#pragma warning(disable:4255) /* () converted to (void) */
#endif

#ifndef INCLUDED_M3CORE_H
#include "m3core.h"
#endif

#define Closure      RTStack_Closure
#define FlatCallback RTStack_FlatCallback
#define Frame        RTStack_Frame

/* Frame prefix must match RTStack.Frame. Modula-3 uses pc, sp, start_ip, end_ip. */
typedef struct {
  WORD_T pc;
  WORD_T sp;
  WORD_T start_ip;
  WORD_T end_ip;
} Frame;

typedef void (*Closure)(Frame* frame);
typedef void (*FlatCallback)(Closure closure, Frame* frame);

#ifdef __cplusplus
extern "C" {
#endif

INTEGER RTStack_Has_walker (void)
{
    return FALSE;
}

/*---------------------------------------------------------------------------
* PROCEDURE CallWithCurrentFrame (closure: Closure; PROCEDURE flatCallback(closure; frame: Frame)
*/
void RTStackC__CallWithCurrentFrame (Closure closure, FlatCallback flatCallback)
{
  /* Some callers might chose to go ahead with CallWithCurrentFrame before
  * checking Has_walker, and also terminate on the NIL pc/sp. */
  Frame frame = {0};
  flatCallback (closure, &frame);
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE PreviousFrame (f: Frame);
   Return the stack frame that called "f".  Returns with pc = NIL if
   "f" is the first frame on the stack or its predecessor is ill-formed. */
void RTStack__PreviousFrame (Frame* frame)
{
  abort ();
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE ProcName (READONLY f: Frame): ADDRESS;
   Return the null-terminated constant string that names the procedure
   corresponding to the stack frame "f".  Returns NIL if no name is
   known. */
ADDRESS RTStack__ProcName (Frame* f)
{
  return 0;
}

#ifdef __cplusplus
} /* extern "C" */
#endif
