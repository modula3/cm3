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

#ifdef __cplusplus
extern "C" {
#endif

INTEGER RTStack_Has_walker (void)
{
    return FALSE;
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE CurrentFrame (VAR(*OUT*) f: Frame)
 * PROCEDURE FrameFromContext (VAR(*OUT*) f: Frame; context: ADDRESS)
 * Return in "f" the frame of its caller or for specified context.  Returns with pc = NIL on failure.
 */
void RTStack__CurFrame (RTStack__Frame* f)
{
  abort ();
}

void RTStack__FrameFromContext (RTStack__Frame* f, ADDRESS context)
{
  abort ();
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE PreviousFrame (READONLY f: Frame): Frame;
   Return the stack frame that called "f".  Returns with pc = NIL if
   "f" is the first frame on the stack or its predecessor is ill-formed. */
void RTStack__PrevFrame (RTStack__Frame* callee, RTStack__Frame* caller)
{
  abort ();
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE ProcName (READONLY f: Frame): ADDRESS;
   Return the null-terminated constant string that names the procedure
   corresponding to the stack frame "f".  Returns NIL if no name is
   known. */
ADDRESS RTStack__ProcName (RTStack__Frame* f)
{
  return 0;
}

#ifdef __cplusplus
} /* extern "C" */
#endif
