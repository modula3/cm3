/* The RTStack walker over the base ABI's unwinder: _Unwind_Backtrace, with
   _Unwind_GetIP and _Unwind_GetCFA for each frame (<unwind.h>).  That is
   the unwinder raising an exception uses: libgcc_s with gcc, LLVM's
   libunwind with clang, libSystem on Darwin.  It needs nothing in
   SYSTEM_LIBS.

   It gives each frame's pc and stack pointer.  (_Unwind_GetCFA in a
   frame's context is the CFA of the frame it called, which is this frame's
   stack pointer at that call.)  It gives no procedure names, no LSDA and no
   saved registers; the libunwind walker (walker/) does, where it is built.

   _Unwind_Backtrace walks the whole stack with a callback, from its
   caller out; RTStack steps a frame at a time, and has no call to end a
   walk.  A step that walked from here each time to find its frame would
   cost O(depth), and a whole walk O(depth^2) (#1800).  So steps share
   walks, through a cache:

   - Each CurrentFrame begins a walk, with a number of its own (in the
     frame's "cursor"; "lsda" holds the frame's position in the walk).

   - The first PreviousFrame of a walk walks from here and keeps the frames
     it passes in a slot of the cache: the first whose stack pointer is above
     the callee's (with the stack growing down, its caller), then the first
     above that one's, and so on, FirstFill of them.  Later steps take their
     frame from the slot; a step past its end walks again and fills it
     afresh with twice as many frames, up to Entries.  Steps then cost
     O(1) each, but for a short walk from here to the slot's anchor
     (below), and a whole walk O(depth), up to Entries frames deep; deeper, each
     further Entries frames cost one walk to that depth.

   - A slot also holds an anchor: the first frame its first fill kept,
     which for a walk stepped from CurrentFrame's frame is that frame's
     caller.  Matching the callee's pc and sp
     against the slot does not show that the stack has not changed since:
     the callee may have returned, and another frame have come to stand at
     the same place.  But the frames outward of a frame that is still
     there, the caller's and those beyond, are as they were.  So every
     step taken from the slot first walks from here to the anchor and
     checks that it is still there, with its pc and sp; it is a few frames
     away when, as usual, the walk is stepped by the procedure that began
     it.  When the anchor has gone, or the callee lies at or below this
     frame, or is not in the slot, the step walks afresh, as it always did.
     The frames a step gives are, then, the frames that walking from here
     would give.  (An anchor that a different activation of the same
     procedure has replaced, at the same pc and sp, cannot be told from
     the original without walking the whole stack.  That needs a frame kept
     beyond the return of the procedure that called its walk's
     CurrentFrame, which nothing does.)

   - The cache has Slots slots, for all threads.  A step takes a slot with
     a compare-and-swap and puts it back before it returns; nothing waits.
     A step that finds every slot taken (by other threads, or by the walk
     that a signal handler interrupted) walks from here.  The cache is
     static storage: nothing is allocated, nor locked, so the walker still
     serves a signal handler (ex_stack's SIGSEGV report) and
     RTAllocator.callback (RTAllocStats).  Without lock-free atomics there
     is no cache, and each step walks from here.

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

#ifdef __cplusplus
extern "C" {
#endif

/* Frame must match RTStack.Frame.  This walker uses pc, sp and lock, and
   cursor and lsda for its walk and the frame's position in it. */
typedef M3Unwind_Frame Frame;

#ifdef M3_UNWIND_WALKER

#define FrameLock ((INTEGER)((sizeof(size_t) >= 8) ? 0x1234567890 : 0x12345678))

INTEGER RTStack_Has_walker (void)
{
    return TRUE;
}

/* The cache needs atomics that are lock-free (no lock a signal handler could
   wait on): gcc 4.7 and later, and clang, say so.  Without them each step
   walks from here, as this walker always did. */
#if defined (__ATOMIC_ACQUIRE) && defined (__GCC_ATOMIC_INT_LOCK_FREE) \
    && defined (__GCC_ATOMIC_POINTER_LOCK_FREE)
#  if __GCC_ATOMIC_INT_LOCK_FREE == 2 && __GCC_ATOMIC_POINTER_LOCK_FREE == 2
#    define M3_UNWIND_CACHE 1
#  endif
#endif

typedef struct { WORD_T pc, sp; } PcSp;

#define Slots 8         /* walks cached at once, across all threads */
#define Entries 256     /* frames a slot holds */
#define FirstFill 5     /* frames a walk's first fill takes; then doubling.
                           RTAllocStats' traces take 5 steps (skip 2,
                           siteDepth 3): one fill. */

/* A slot of the cache: frames Base .. Base+count-1 of one walk, and what
   checks that they still describe the stack.  Only the thread that owns the
   slot (busy) reads or writes it. */
typedef struct {
  int busy;              /* owned: taken by compare-and-swap */
  WORD_T walk;           /* the walk whose frames these are; 0: none */
  WORD_T anchor_above;   /* the anchor: the first frame above this, */
  PcSp anchor;           /* which must be this one */
  WORD_T base;           /* position in the walk of entries[0] */
  PcSp pred;             /* the frame at position base - 1 */
  unsigned count;        /* entries filled */
  int complete;          /* and the stack ends after them */
  PcSp entries[Entries];
} Slot;

#ifdef M3_UNWIND_CACHE
static Slot slots[Slots];
static WORD_T walks;     /* walks begun, for their identities */
static unsigned victim;  /* where to look first for a slot to take */
#endif

/* One walk over the stack from here, with _Unwind_Backtrace.  It records
   into out[0 .. cap-1] the frames that PreviousFrame gives, starting from
   a callee whose frame lies at or below "above": the first frame whose
   stack pointer is above "above", then the first after that one whose stack
   pointer is above its own, and so on.  On the way, if check is set, it
   checks the anchor: that the first frame whose stack pointer is above
   anchor_above is anchor.  With cap = 0 it only checks the anchor. */
typedef struct {
  WORD_T above;          /* the last recorded frame's sp, or the start */
  PcSp *out;
  unsigned cap, n;
  int skip;              /* frames above "above" to pass over first */
  int end;               /* reached the end of the stack */
  int check;             /* the anchor is yet to be checked */
  int bad;               /* the anchor was not as expected */
  WORD_T anchor_above;
  PcSp anchor;
} Walk;

static _Unwind_Reason_Code Step (struct _Unwind_Context *c, void *arg)
{
  Walk *w = (Walk *) arg;
  WORD_T pc = (WORD_T) _Unwind_GetIP (c);
  WORD_T sp = (WORD_T) _Unwind_GetCFA (c);

  if (w->check && sp > w->anchor_above) {
    w->check = 0;
    if (pc != w->anchor.pc || sp != w->anchor.sp) {
      w->bad = 1;
      if (w->cap == 0) return _URC_END_OF_STACK;
    }
  }
  if (w->cap == 0) return w->check ? _URC_NO_REASON : _URC_END_OF_STACK;
  if (sp <= w->above) return _URC_NO_REASON;  /* not out that far yet */
  if (w->skip > 0) { w->skip--; return _URC_NO_REASON; }
  if (pc == 0) { w->end = 1; return _URC_END_OF_STACK; }
  w->out[w->n].pc = pc;
  w->out[w->n].sp = sp;
  w->n++;
  w->above = sp;
  if (w->n == w->cap) return _URC_END_OF_STACK;  /* full: stop the walk */
  return _URC_NO_REASON;
}

static void WalkInit (Walk *w, WORD_T above, PcSp *out, unsigned cap)
{
  ZeroMemory (w, sizeof (*w));
  w->above = above;
  w->out = out;
  w->cap = cap;
}

#ifdef M3_UNWIND_CACHE

/* After the walk: it reached the end of the stack if it stopped short of
   cap.  (_Unwind_Backtrace's result does not say: it reports the end of
   the stack, an error, or our callback's stop, the same way here.)  The
   walks are begun in RTStack__PrevFrame itself, not in a function of
   their own, which would be one more frame for each to pass where the C
   compiler does not inline it, as m3core's C is compiled, at -O0. */
static void Walked (Walk *w)
{
  if (w->n < w->cap) w->end = 1;
  if (w->check) w->bad = 1;  /* the stack ended before the anchor */
}

#endif /* M3_UNWIND_CACHE */

/*---------------------------------------------------------------------------*/
/* PROCEDURE CurrentFrame (VAR(*OUT*) f: Frame)
 * PROCEDURE FrameFromContext (VAR(*OUT*) f: Frame; context: ADDRESS)
   The frame of RTStack__CurFrame's caller, as the libunwind walker gives:
   the second the unwinder reports, since this calls it directly and the
   first is this one's own.  Each call begins a walk, named in f.cursor;
   f.lsda is the frame's position in it, 0.

   In this implementation FrameFromContext ignores context and returns current frame.
   Generally this is "quality of service" to hide implementation details in callstack.
*/

M3_NO_INLINE
void RTStack__CurFrame (Frame *f)
{
  Walk w = {0};
  PcSp out = {0};

  ZeroMemory (f, sizeof (*f));
  f->lock = FrameLock;
  WalkInit (&w, 0, &out, 1);
  w.skip = 1;  /* our own frame */
  _Unwind_Backtrace (Step, &w);
  if (w.n == 1) {
    f->pc = out.pc;
    f->sp = out.sp;
  }
#ifdef M3_UNWIND_CACHE
  f->cursor = __atomic_add_fetch (&walks, 1, __ATOMIC_RELAXED);
  if (f->cursor == 0)  /* wrapped: 0 names no walk */
    f->cursor = __atomic_add_fetch (&walks, 1, __ATOMIC_RELAXED);
#endif
  f->lsda = 0;
  if (f->lock != FrameLock) abort ();  /* and not a tail call */
}

void RTStack__PrevFrame (Frame *callee, Frame *caller);

M3_NO_INLINE
void RTStack__FrameFromContext (Frame *f, ADDRESS context)
{
  /* Ignore context and return CurrentFrame instead. This is
 * "quality of service" and not "incorrect", failing to hide
 * noisy implementation details but otherwise successfully
 * showing stack trace.
 */
  RTStack__CurFrame (f);
  RTStack__PrevFrame (f, f);
}

#ifdef M3_UNWIND_CACHE

static int Take (Slot *s)
{
  int expected = 0;
  return __atomic_compare_exchange_n (&s->busy, &expected, 1, 0,
                                      __ATOMIC_ACQUIRE, __ATOMIC_RELAXED);
}

static void Give (Slot *s)
{
  __atomic_store_n (&s->busy, 0, __ATOMIC_RELEASE);
}

/* Others read a slot's walk unowned, to find their own: the owner writes
   it whole. */
static void SetWalk (Slot *s, WORD_T walk)
{
  __atomic_store_n (&s->walk, walk, __ATOMIC_RELAXED);
}

/* The slot holding walk "walk", taken; else another slot, taken, with its
   walk cleared; else NIL, when another thread or an interrupted walk (a
   signal handler's caller) holds every one. */
static Slot *TakeSlot (WORD_T walk)
{
  unsigned i, first;
  Slot *s;

  for (i = 0; i < Slots; i++) {
    s = &slots[i];
    if (__atomic_load_n (&s->walk, __ATOMIC_RELAXED) == walk && Take (s)) {
      if (s->walk == walk) return s;
      Give (s);
    }
  }
  first = __atomic_fetch_add (&victim, 1, __ATOMIC_RELAXED);
  for (i = 0; i < Slots; i++) {
    s = &slots[(first + i) % Slots];
    if (Take (s)) {
      SetWalk (s, 0);
      return s;
    }
  }
  return 0;
}

static int Same (PcSp a, WORD_T pc, WORD_T sp)
{
  return a.pc == pc && a.sp == sp;
}

#endif /* M3_UNWIND_CACHE */

/*---------------------------------------------------------------------------*/
/* PROCEDURE PreviousFrame (READONLY callee: Frame;  VAR(*OUT*) caller: Frame)
   Return the stack frame that called "callee".  Returns with pc = NIL if
   "callee" is the first frame on the stack or has pc = NIL. */

void RTStack__PrevFrame (Frame *callee, Frame *caller)
{
  WORD_T self = (WORD_T) __builtin_frame_address (0);
  WORD_T callee_pc, callee_sp, walk, pos, above;
  PcSp result;
  Walk w;
#ifdef M3_UNWIND_CACHE
  Slot *s;
  unsigned cap;
  int keep;
#endif

  if (callee->lock != FrameLock) abort ();
  if (callee->pc == 0) { *caller = *callee; return; }
  /* Read before writing *caller, which may be *callee: RTExStack.PrintStack
     steps with PreviousFrame (f, f). */
  callee_pc = callee->pc;
  callee_sp = callee->sp;
  walk = callee->cursor;
  pos = callee->lsda;
  /* Above this frame too: when the callee has returned (a procedure that
     called CurrentFrame and passed the frame back), this frame may lie above
     where it was. */
  above = (callee_sp > self) ? callee_sp : self;
  result.pc = 0;
  result.sp = 0;

#ifdef M3_UNWIND_CACHE
  s = walk ? TakeSlot (walk) : 0;
  if (s && s->walk == walk && callee_sp > self && callee_sp >= s->anchor_above
      && pos + 1 >= s->base
      && (pos + 1 < s->base + s->count
          || (pos + 1 == s->base + s->count && s->complete))
      && Same (pos + 1 == s->base ? s->pred : s->entries[pos - s->base],
               callee_pc, callee_sp)) {
    /* The cache has the caller.  The anchor still in place says that the
       stack outward of it, where the callee and caller lie, is as it was. */
    WalkInit (&w, 0, 0, 0);
    w.check = 1;
    w.anchor_above = s->anchor_above;
    w.anchor = s->anchor;
    _Unwind_Backtrace (Step, &w);
    Walked (&w);
    if (!w.bad) {
      if (pos + 1 < s->base + s->count) result = s->entries[pos + 1 - s->base];
      goto done;
    }
    SetWalk (s, 0);  /* the stack has changed under it: walk afresh */
  }
  if (s) {
    /* Fill the slot from the callee outward, by walking from here.  Keep
       the anchor if the slot is this walk's and its frames lie outward of
       the anchor; the walk checks it, and else these frames are anchored
       afresh, on the first of them. */
    keep = (s->walk == walk && above >= s->anchor_above);
    cap = keep ? 2 * s->count : FirstFill;
    if (cap < FirstFill) cap = FirstFill;
    if (cap > Entries) cap = Entries;
    WalkInit (&w, above, s->entries, cap);
    if (keep) {
      w.check = 1;
      w.anchor_above = s->anchor_above;
      w.anchor = s->anchor;
    }
    _Unwind_Backtrace (Step, &w);
    Walked (&w);
    SetWalk (s, walk);
    s->base = pos + 1;
    s->pred.pc = callee_pc;
    s->pred.sp = callee_sp;
    s->count = w.n;
    s->complete = w.end;
    if (!keep || w.bad) {
      s->anchor_above = above;
      s->anchor.pc = w.n ? s->entries[0].pc : 0;
      s->anchor.sp = w.n ? s->entries[0].sp : 0;
      if (w.n == 0) SetWalk (s, 0);  /* nothing to anchor on, nor to step to */
    }
    if (w.n) result = s->entries[0];
    goto done;
  }
#endif /* M3_UNWIND_CACHE */

  /* No cache: walk from here to the caller. */
  WalkInit (&w, above, &result, 1);
  _Unwind_Backtrace (Step, &w);

#ifdef M3_UNWIND_CACHE
done:
  if (s) Give (s);
#endif
  *caller = *callee;
  caller->pc = result.pc;
  caller->sp = result.sp;
  caller->cursor = walk;
  caller->lsda = pos + 1;
  if (caller->lock != FrameLock) abort ();  /* and not a tail call */
}

#else /* no walker here: the stubs of no_walker/ */

INTEGER RTStack_Has_walker (void)
{
    return FALSE;
}

void RTStack__CurFrame (Frame *f)
{
  abort ();
}

void RTStack__FrameFromContext (Frame *f, ADDRESS context)
{
  abort ();
}

void RTStack__PrevFrame (Frame *callee, Frame *caller)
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
