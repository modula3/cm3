(* RTStack walks of deep stacks.  Rec nests 1 to 2000 deep and walks the
   stack from the innermost frame, on the main thread and on threads that
   walk at once, while another thread allocates with allocation-site
   tracing (RTAllocStats) on, which walks a few frames at each allocation.

   Each walk must reach every frame of Rec (a local of each lies between
   the frames' "sp"s), with "sp" growing toward the caller.  Stepping in
   place, PreviousFrame (f, f), as RTExStack's stack dump does, must give
   the same frames as stepping into another variable; so must two walks
   interleaved on one thread.  The walker over _Unwind_Backtrace
   (unwind_walker/) keeps each walk's frames in a cache (#1800), and the
   depths straddle the sizes of its fills.

   Without a stack walker the program only prints OK. *)

UNSAFE MODULE Main;
IMPORT AtomicBoolean, IO, Fmt, RTAllocStats, RTStack, Thread;

CONST
  MaxDepth = 2000;
  MaxFrames = MaxDepth + 200;  (* and the runtime's frames below Rec *)
  Depths = ARRAY OF INTEGER {1, 2, 3, 7, 8, 9, 31, 100, 255, 256, 257,
                             300, 513, 1000, 1500, MaxDepth};
  ThreadDepths = ARRAY OF INTEGER {120, 260, 520, 1100};

TYPE
  PcSp = RECORD pc, sp: ADDRESS END;
  State = REF RECORD
    name: TEXT;
    depth := 0;
    local: ARRAY [0 .. MaxDepth] OF ADDRESS;  (* a local in each Rec *)
    seen: ARRAY [0 .. MaxFrames - 1] OF PcSp;  (* the frames of a walk *)
    n := 0;                                    (* how many *)
  END;

VAR
  failures := 0;
  mu := NEW (MUTEX);

PROCEDURE Fail (s: State;  what: TEXT) =
  BEGIN
    LOCK mu DO
      INC (failures);
      IF failures <= 20 THEN
        IO.Put ("FAIL: " & s.name & ", depth " & Fmt.Int (s.depth) & ": "
                & what & "\n");
      END;
    END;
  END Fail;

(* Walk from here, stepping into another variable, into s.seen; then
   again in place, and then twice at once.  Every walk starts here, in
   Walk, so that they give the same frames but for the first, Walk's own,
   whose pc differs.  (Should the compiler inline Walk into Rec, they all
   start there instead, as alike.)  The walks are compared from their
   third frame, Rec's caller, in case a walker gives CurrentFrame's own
   frame first. *)
PROCEDURE Walk (s: State) =
  VAR
    f, g, a, b: RTStack.Frame;  n, m := 0;  i := s.depth;  found := 0;
    more_a, more_b: BOOLEAN;
  BEGIN
    RTStack.CurrentFrame (f);
    WHILE f.pc # NIL AND n < NUMBER (s.seen) DO
      s.seen[n].pc := f.pc;  s.seen[n].sp := f.sp;
      RTStack.PreviousFrame (f, g);
      IF g.pc # NIL THEN
        IF NOT f.sp < g.sp THEN
          Fail (s, "frame " & Fmt.Int (n) & "'s sp does not grow");
        END;
        (* the locals of Rec, innermost first, that lie below g's sp *)
        WHILE i >= 0 AND s.local[i] < g.sp DO
          IF f.sp <= s.local[i] THEN INC (found) END;
          DEC (i);
        END;
      END;
      f := g;  INC (n);
    END;
    s.n := n;
    IF n <= s.depth THEN Fail (s, Fmt.Int (n) & " frames") END;
    IF found # s.depth + 1 THEN
      Fail (s, Fmt.Int (found) & " of the frames of Rec");
    END;

    (* In place, as RTExStack's stack dump steps. *)
    RTStack.CurrentFrame (f);
    WHILE f.pc # NIL AND m < NUMBER (s.seen) DO
      IF m > 1 AND m < n
         AND (f.pc # s.seen[m].pc OR f.sp # s.seen[m].sp) THEN
        Fail (s, "in place, frame " & Fmt.Int (m) & " differs");
      END;
      RTStack.PreviousFrame (f, f);  INC (m);
    END;
    IF m # n THEN
      Fail (s, "in place, " & Fmt.Int (m) & " frames, not " & Fmt.Int (n));
    END;

    (* Two walks at once, both from frame 2, "a" ahead of "b". *)
    RTStack.CurrentFrame (a);
    RTStack.PreviousFrame (a, a);
    RTStack.PreviousFrame (a, a);
    RTStack.CurrentFrame (b);
    RTStack.PreviousFrame (b, b);
    RTStack.PreviousFrame (b, b);
    i := 2;  m := 2;
    WHILE i <= n DIV 3 AND Step (s, a, i, "a") DO END;
    WHILE i + m < 2 * NUMBER (s.seen) DO
      more_a := Step (s, a, i, "a");
      more_b := Step (s, b, m, "b");
      IF NOT (more_a OR more_b) THEN EXIT END;
    END;
    IF i # n OR m # n THEN
      Fail (s, "interleaved, " & Fmt.Int (i) & " and " & Fmt.Int (m)
               & " frames, not " & Fmt.Int (n));
    END;
  END Walk;

(* Check that f is frame k of s.seen, and step it; FALSE at the end. *)
PROCEDURE Step (s: State;  VAR f: RTStack.Frame;  VAR k: INTEGER;
                which: TEXT): BOOLEAN =
  BEGIN
    IF f.pc = NIL THEN RETURN FALSE END;
    IF k >= s.n OR f.pc # s.seen[k].pc OR f.sp # s.seen[k].sp THEN
      Fail (s, "interleaved, frame " & Fmt.Int (k) & " of " & which
               & " differs");
      f.pc := NIL;
      k := -NUMBER (s.seen);
      RETURN FALSE;
    END;
    RTStack.PreviousFrame (f, f);  INC (k);
    RETURN TRUE;
  END Step;

PROCEDURE Rec (s: State;  VAR n: INTEGER) =
  VAR here := n;
  BEGIN
    s.local[here] := ADR (here);
    INC (here);
    IF here > s.depth THEN Walk (s) ELSE Rec (s, here) END;
    n := here;  (* not a tail call *)
  END Rec;

PROCEDURE WalkAt (s: State;  depth: INTEGER) =
  VAR n := 0;
  BEGIN
    s.depth := depth;
    Rec (s, n);
  END WalkAt;

TYPE
  Walker = Thread.SizedClosure OBJECT
    s: State;
    depth: INTEGER;
  OVERRIDES
    apply := ApplyWalker;
  END;

PROCEDURE ApplyWalker (self: Walker): REFANY =
  BEGIN
    FOR k := 1 TO 3 DO WalkAt (self.s, self.depth + k) END;
    RETURN NIL;
  END ApplyWalker;

TYPE
  T = REF RECORD a: INTEGER END;
  Allocator = Thread.Closure OBJECT
    done := AtomicBoolean.T {FALSE};
  OVERRIDES
    apply := ApplyAllocator;
  END;

VAR sink: T;

PROCEDURE Allocate (self: Allocator;  d: INTEGER) =
  BEGIN
    IF d > 0 THEN Allocate (self, d - 1);  RETURN END;
    REPEAT
      FOR i := 1 TO 1000 DO sink := NEW (T, a := i) END;
    UNTIL AtomicBoolean.Load (self.done);
  END Allocate;

PROCEDURE ApplyAllocator (self: Allocator): REFANY =
  BEGIN
    Allocate (self, 40);
    RETURN NIL;
  END ApplyAllocator;

VAR
  s := NEW (State, name := "main thread");
  walkers: ARRAY [0 .. LAST (ThreadDepths)] OF Thread.T;
  alloc: Allocator;
  allocator: Thread.T;
  n: INTEGER;

BEGIN
  IF RTStack.Has_walker () THEN
    FOR i := FIRST (Depths) TO LAST (Depths) DO WalkAt (s, Depths[i]) END;

    RTAllocStats.EnableTrace (TYPECODE (T));
    alloc := NEW (Allocator);
    allocator := Thread.Fork (alloc);
    FOR i := FIRST (ThreadDepths) TO LAST (ThreadDepths) DO
      walkers[i] := Thread.Fork (NEW (Walker, stackSize := 1024 * 1024,
                                      depth := ThreadDepths[i],
                                      s := NEW (State, name := "thread "
                                                  & Fmt.Int (i))));
    END;
    FOR i := 1 TO 20 DO WalkAt (s, 37 * i) END;
    FOR i := FIRST (walkers) TO LAST (walkers) DO
      EVAL Thread.Join (walkers[i]);
    END;
    AtomicBoolean.Store (alloc.done, TRUE);
    EVAL Thread.Join (allocator);
    n := RTAllocStats.NSites (TYPECODE (T));
    IF n < 1 THEN
      INC (failures);
      IO.Put ("FAIL: traced allocations have " & Fmt.Int (n) & " sites\n");
    END;
  END;
  IF failures = 0 THEN IO.Put ("OK\n") END;
END Main.
