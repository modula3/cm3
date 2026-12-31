(* RTUnwind walks of deep stacks.  Rec nests 1 to 2000 deep and walks the
   stack from the innermost frame, on the main thread and on threads that
   walk at once, while another thread allocates with allocation-site
   tracing (RTAllocStats) on, which walks a few frames at each allocation.

   Each walk must reach every frame of Rec (a local of each lies between
   the frames' "sp"s), with "sp" growing toward the caller.

   This is based on p464 which tests RTStack.
   This part is not relevant and removed: "Stepping in place, PreviousFrame(f, f)."
   TODO: This part would be testing the reentrance of _Wunwind_Backtrace, which we assume, and is removed:
     "so must two walks interleaved on one thread"
*)
UNSAFE MODULE Main;
IMPORT AtomicBoolean, IO, Fmt, RTAllocStats, RTParams, RTStack, Thread;
FROM UnwindTest IMPORT Init, Rec;
FROM RTStack IMPORT Frame;
FROM RTUnwind IMPORT CFA_Less, CFA_LessOrEqual,
  Present, ReasonCode, NoReason, NormalStop, IP, IPInfo, IPForFunctionLookup, CFA, Context, Backtrace,
  RegionStart, RegionEnd;
FROM RTIO IMPORT PutAddr, PutInt, PutText, Flush;

CONST
  MaxDepth = 2000;
  Depths = ARRAY OF INTEGER {1, 2, 3, 7, 8, 9, 31, 100, 255, 256, 257,
                             300, 513, 1000, 1500, MaxDepth};
  ThreadDepths = ARRAY OF INTEGER {120, 260, 520, 1100};

TYPE
  State = REF RECORD
    name: TEXT := NIL;
    depth := 0;
    local := ARRAY [0 .. MaxDepth] OF ADDRESS{NIL, ..}; (* a local in each Rec *)
    n := 0;                                             (* how many *)
  END;

VAR failures := 0;
    debug := RTParams.IsPresent("debug");
    mu := NEW(MUTEX);

PROCEDURE Fail(s: State; what: TEXT) =
  BEGIN
    LOCK mu DO
      INC(failures);
      IF failures <= 20 THEN
        IO.Put("FAIL: " & s.name & ", depth " & Fmt.Int(s.depth) & ": "
                & what & "\n");
      END;
    END;
  END Fail;

(* Walk from here.  Every walk starts here, in Walk, so that they give
   the same frames but for the first, Walk's own,
   whose pc differs.  (Should the compiler inline Walk into Rec, they all
   start there instead, as alike.)  The walks are compared from their
   third frame, Rec's caller, in case a walker gives CurrentFrame's own
   frame first. *)

PROCEDURE Walk(s: State)=
VAR prev := Frame{};
  n := 0;
  i := s.depth;
  found := 0;
  first := TRUE;

PROCEDURE Visit(context: Context):ReasonCode=
VAR info := FALSE;
    pc2 := IPInfo(context, info);
    pcFun := IPForFunctionLookup(context);
    cur := Frame{
      pc := IP(context),
      sp := CFA(context), (* canonical frame address *)
      startIP := RegionStart(context),
      endIP := RegionEnd(context)};
BEGIN

  <* ASSERT cur.pc = pc2 *>

  IF debug THEN
    PutText("n:"); PutInt(n);
    PutText(" pc:"); PutAddr(cur.pc);
    PutText(" pcFun:"); PutAddr(pcFun);
    PutText(" sp:"); PutAddr(cur.sp);
    PutText(" startIP:"); PutAddr(cur.startIP);
    PutText(" endIP:"); PutAddr(cur.endIP);
    PutText("\n");
    Flush();
  END;

  IF cur.sp = NIL OR cur.pc = NIL THEN RETURN NormalStop END;

  (* For testing purposes (we have no signal handling tests.) *)
  <* ASSERT NOT info *>
  <* ASSERT (cur.pc - 1) = pcFun *>

  IF first THEN
    first := FALSE;
    prev := cur;
    INC (n);
    RETURN NoReason;
  END;

  IF NOT CFA_Less(prev.sp, cur.sp) THEN
    Fail(s, "frame " & Fmt.Int(n) & "'s sp does not grow"
      & " prev.sp:" & Fmt.Int(LOOPHOLE(prev.sp, INTEGER), 16)
      & " cur.sp:" & Fmt.Int(LOOPHOLE(cur.sp, INTEGER), 16)
      & " prev.pc:" & Fmt.Int(LOOPHOLE(prev.pc, INTEGER), 16)
      & " cur.pc:" & Fmt.Int(LOOPHOLE(cur.pc, INTEGER), 16));
  END;
  (* the locals of Rec, innermost first, that lie below cur's sp *)
  WHILE i >= 0 AND CFA_Less(s.local[i], cur.sp) DO
    IF CFA_LessOrEqual(prev.sp, s.local[i]) THEN INC (found) END;
    DEC (i);
  END;
  prev := cur;
  INC (n);
  RETURN NoReason;
END Visit;

  BEGIN

    IF debug THEN
      PutText("\nlocal[0]:"); PutAddr(s.local[0]);
      PutText("\nlocal[1]:"); PutAddr(s.local[1]);
      PutText("\nlocal[2]:"); PutAddr(s.local[2]);
      PutText("\nlocal[3]:"); PutAddr(s.local[3]);
      PutText("\nlocal[4]:"); PutAddr(s.local[4]);
      PutText("\n");
      Flush();
    END;

    IF Present() THEN
      Backtrace(Visit);<*NOWARN*>(*passing closure to external*)
      s.n := n;
      IF n <= s.depth THEN Fail(s, Fmt.Int(n) & " frames") END;
      IF found # s.depth + 1 THEN
        Fail(s, Fmt.Int(found) & " of the frames of Rec");
      END;
    END;
  END Walk;

PROCEDURE WalkAt(s: State; depth: INTEGER)=
  VAR n := 0;
  BEGIN
    s.depth := depth;
    Rec(s, n, ADR(s.local), depth, LOOPHOLE(Walk, ADDRESS));
  END WalkAt;

TYPE
  Walker = Thread.SizedClosure OBJECT
    s: State;
    depth: INTEGER;
  OVERRIDES
    apply := ApplyWalker;
  END;

PROCEDURE ApplyWalker(self: Walker): REFANY =
  BEGIN
    FOR k := 1 TO 3 DO WalkAt(self.s, self.depth + k) END;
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

PROCEDURE Allocate(self: Allocator; d: INTEGER) =
  BEGIN
    IF d > 0 THEN Allocate(self, d - 1); RETURN END;
    REPEAT
      FOR i := 1 TO 1000 DO sink := NEW(T, a := i) END;
    UNTIL AtomicBoolean.Load (self.done);
  END Allocate;

PROCEDURE ApplyAllocator(self: Allocator): REFANY =
  BEGIN
    Allocate(self, 40);
    RETURN NIL;
  END ApplyAllocator;

VAR
  s := NEW(State, name := "main thread");
  walkers: ARRAY [0 .. LAST(ThreadDepths)] OF Thread.T;
  alloc: Allocator;
  allocator: Thread.T;
  n: INTEGER;

BEGIN
  Init();

  IF debug THEN
    PutText("Walk:");
    PutAddr(LOOPHOLE(Walk, ADDRESS));
    PutText(" Rec:");
    PutAddr(LOOPHOLE(Rec, ADDRESS));
    PutText(" RTUnwind.Backtrace:");
    PutAddr(LOOPHOLE(Backtrace, ADDRESS));
    PutText("\n");
    Flush();
  END;

  FOR i := FIRST(Depths) TO LAST(Depths) DO WalkAt(s, Depths[i]) END;

  RTAllocStats.EnableTrace(TYPECODE(T));
  alloc := NEW(Allocator);
  allocator := Thread.Fork(alloc);

  FOR i := FIRST(ThreadDepths) TO LAST(ThreadDepths) DO
    walkers[i] := Thread.Fork(NEW(Walker, stackSize := 1024 * 1024,
                                  depth := ThreadDepths[i],
                                  s := NEW(State, name := "thread "
                                           & Fmt.Int(i))));
  END;
  FOR i := 1 TO 20 DO WalkAt(s, 37 * i) END;
  FOR i := FIRST(walkers) TO LAST(walkers) DO
    EVAL Thread.Join(walkers[i]);
  END;
  AtomicBoolean.Store (alloc.done, TRUE);
  EVAL Thread.Join(allocator);
  n := RTAllocStats.NSites(TYPECODE(T));
  IF n = 0 THEN
    INC(failures);
    IO.Put("FAIL: traced allocations have " & Fmt.Int(n) & " sites\n");
  END;

  IF failures = 0 THEN
    IO.Put("ok\n");
  END;
END Main.
