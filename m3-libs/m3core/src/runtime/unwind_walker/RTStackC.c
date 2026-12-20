/* The RTStack walker over the base ABI's unwinder: _Unwind_Backtrace, with
   _Unwind_GetIP and _Unwind_GetCFA for each frame (<unwind.h>).  That is
   the unwinder raising an exception uses: libgcc_s with gcc, LLVM's
   libunwind with clang, libSystem on Darwin.  It needs nothing in
   SYSTEM_LIBS.

   It gives each frame's pc and stack pointer.  (_Unwind_GetCFA in a
   frame's context is the CFA of the frame it called, which is this frame's
   stack pointer at that call.)  It gives no procedure names, no LSDA and no
   saved registers; the libunwind walker (walker/) does, where it is built.

   _Unwind_Backtrace walks the whole stack with a callback, and RTStack
   steps a frame at a time with no call to end a walk.  So each step walks
   again from here and takes the first frame whose stack pointer is above
   the one it was given: with the stack growing down, that is its caller.
   The first frame, RTStack__CurFrame's caller's (as RTStack.i3 says and the
   libunwind walker gives), is the one after RTStack__CurFrame's own.  No
   state is kept outside the frame record and nothing is allocated; a step
   costs a walk to that depth, which suits stack dumps and allocation-site
   traces.

   The m3makefile builds this on every POSIX target without the libunwind
   walker, so the file decides for itself whether the walker can work here.
   It needs a compiler that speaks GNU C (for __builtin_frame_address and
   the base ABI's <unwind.h>), <unwind.h> itself where the compiler can say
   (__has_include), and a stack that grows down: not HPPA's, which grows up.
   (IA64's memory stack grows down; _Unwind_GetCFA reports it, not the
   register backing store, which grows up.)  Elsewhere, such as a vendor cc
   without gcc's runtime, it is the stubs of no_walker/: Has_walker is FALSE,
   as it was there before. */

#if (defined (__GNUC__) || defined (__clang__)) \
    && !defined (__hppa__) && !defined (__hppa) && !defined (__hppa64__)
#  if defined (__has_include)
#    if __has_include (<unwind.h>)
#      define M3_UNWIND_WALKER 1
#    endif
#  else
#    define M3_UNWIND_WALKER 1
#  endif
#endif

#ifdef M3_UNWIND_WALKER
#include <unwind.h>
#endif
#include "m3core.h"

#define Closure      RTStack_Closure
#define FlatCallback RTStack_FlatCallback
#define Frame        RTStack_Frame

#ifdef __cplusplus
extern "C" {
#endif

/* Frame prefix must match RTStack.Frame. Modula-3 uses pc, sp, start_ip, end_ip. */
typedef struct {
  WORD_T pc;
  WORD_T sp;
  WORD_T start_ip;
  WORD_T end_ip;
/* After this is private to this file. */
  INTEGER lock;
  WORD_T cursor;
} Frame;

typedef void (*Closure)(Frame* frame);
typedef void (*FlatCallback)(Closure closure, Frame* frame);

#ifdef M3_UNWIND_WALKER

#define FrameLock ((INTEGER)((sizeof(size_t) >= 8) ? 0x1234567890 : 0x12345678))

INTEGER RTStack_Has_walker (void)
{
    return TRUE;
}

typedef struct {
  WORD_T above;  /* take the first frame whose stack pointer is above this */
  int skip;      /* and pass over this many of those first */
  Frame *out;
} Walk;

static _Unwind_Reason_Code Step (struct _Unwind_Context *c, void *arg)
{
  Walk *w = (Walk *) arg;
  WORD_T pc = (WORD_T) _Unwind_GetIP (c);
  WORD_T sp = (WORD_T) _Unwind_GetCFA (c);

  if (sp <= w->above) return _URC_NO_REASON;  /* not out that far yet */
  if (w->skip > 0) { w->skip--; return _URC_NO_REASON; }
  if (pc == 0) return _URC_END_OF_STACK;
  w->out->pc = pc;
  w->out->sp = sp;
  return _URC_END_OF_STACK;  /* found: stop the walk */
}

/*---------------------------------------------------------------------------
* PROCEDURE CallWithCurrentFrame (closure: Closure; PROCEDURE flatCallback(closure; frame: Frame)
*
* Call with CallWithCurrentFrame's caller, as the libunwind walker gives:
* the second the unwinder reports, since this calls it directly and the
* first is this one's own.
*
* Size and alignment of Frame is hidden from Modula-3.
* In practise Closure is a nested function that C/C++ cannot directly call.
*
* The current frame is passed to flatCallback and on to closure.
*/
M3_NO_INLINE
void RTStackC__CallWithCurrentFrame (Closure closure, FlatCallback flatCallback)
{
  Walk w = {0};
  Frame f = {0};

  ZeroMemory (&f, sizeof (f));
  ZeroMemory (&w, sizeof (w));
  f.lock = FrameLock;
  w.above = 0;
  w.skip = 2;  /* our own frame and the closure wrapper */
  w.out = &f;
  _Unwind_Backtrace (Step, &w);
  flatCallback (closure, &f);
  if (f.lock != FrameLock) abort(); /* avoid tail call (passing address of local makes that already unlikely) */
}

/*---------------------------------------------------------------------------*/
/* PROCEDURE PreviousFrame (frame: Frame)
   Move frame to it caller. Returns with pc = NIL if
   "frame" is the first frame on the stack or has pc = NIL. */
M3_NO_INLINE
void RTStack__PreviousFrame (Frame *frame)
{
  Walk w = {0};
  WORD_T self = (WORD_T) __builtin_frame_address (0);
  WORD_T sp = frame->sp;
  WORD_T pc = frame->pc;

  if (frame->lock != FrameLock) abort ();
  if (pc == 0) return;
  frame->pc = 0;
  frame->sp = 0;
  /* Above this frame too: when the callee is frame 0, which has returned,
     this frame may lie above where it was. */
  w.above = (sp > self) ? sp : self;
  w.out = frame;
  _Unwind_Backtrace (Step, &w);
  if (frame->lock != FrameLock) abort ();  /* and not a tail call */
}

#else /* no walker here: the stubs of no_walker/ */

INTEGER RTStack_Has_walker (void)
{
    return FALSE;
}

void RTStackC__CallWithCurrentFrame (Closure closure, FlatCallback flatCallback)
{
  abort ();
}

void RTStack__PreviousFrame (Frame *frame)
{
  abort ();
}

#endif /* M3_UNWIND_WALKER */

/*---------------------------------------------------------------------------*/
/* PROCEDURE ProcName (READONLY f: Frame): ADDRESS;
   No names from the base ABI; callers that want one use RTProcedureSRC. */

ADDRESS RTStack__ProcName (Frame *f)
{
  return 0;
}

#ifdef __cplusplus
} /* extern "C" */
#endif

#undef Closure
#undef FlatCallback
#undef Frame
