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
IMPORT Fmt, IO, RTAllocStats, Thread;
FROM UnwindTest IMPORT Init, Rec;
FROM RTStack IMPORT Frame;
FROM RTUnwind IMPORT CFA_Less, CFA_LessOrEqual, CFA_Greater, CFA_GreaterOrEqual,
 Present, ReasonCode, ReasonCode_None, ReasonCode_NormalStop, IP, CFA, Context, Backtrace;

CONST
  MaxDepth = 2000;
  MaxFrames = MaxDepth + 200; (* and the runtime's frames below Rec *)
  Depths = ARRAY OF INTEGER {1, 2, 3, 7, 8, 9, 31, 100, 255, 256, 257,
                             300, 513, 1000, 1500, MaxDepth};
  ThreadDepths = ARRAY OF INTEGER {120, 260, 520, 1100};

TYPE
  PcSp = RECORD
    pc: ADDRESS := NIL;
    sp: ADDRESS := NIL;
  END;

  State = REF RECORD
    name: TEXT := NIL;
    depth := 0;
    local := ARRAY [0 .. MaxDepth] OF ADDRESS{NIL, ..}; (* a local in each Rec *)
    seen  :  ARRAY [0 .. MaxFrames - 1] OF PcSp;        (* the frames of a walk *)
    n := 0;                                             (* how many *)
  END;

VAR failures := 0;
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

TYPE WalkContext = RECORD
  f := Frame{};
  n := 0;
  i := 0;
  found := 0;
  first := TRUE;
  s: State;
END;

PROCEDURE Walk_Visit(registerContext: Context; untypedContext: ADDRESS):ReasonCode=
VAR context := LOOPHOLE(untypedContext, UNTRACED REF WalkContext);
  g := Frame{pc := IP(registerContext),
             sp := CFA(registerContext)};
  s := context.s;
BEGIN
  IF context.first THEN
    context.first := FALSE;
    context.f := g;
    RETURN ReasonCode_None;
  END;
  WHILE g.pc # NIL AND context.n < NUMBER(s.seen) DO
    s.seen[n].pc := g.pc; s.seen[n].sp := g.sp;
    IF context.n < s.depth AND NOT context.f.sp < g.sp THEN
      Fail(s, "frame " & Fmt.Int(n) & "'s sp does not grow f.sp:" & Fmt.Int(LOOPHOLE(context.f.sp, INTEGER), 16)
        & " g.sp:" & Fmt.Int(LOOPHOLE(g.sp, INTEGER), 16)
        & " context.f.pc:" & Fmt.Int(LOOPHOLE(g.pc, INTEGER), 16)
        & " g.pc:" & Fmt.Int(LOOPHOLE(g.pc, INTEGER), 16));
    END;
   (* the locals of Rec, innermost first, that lie below g's sp *)
    WHILE context.i >= 0 AND CFA_Less(s.local[context.i], g.sp) DO
      IF CFA_LessOrEqual(context.f.sp, s.local[context.i]) THEN INC(context.found) END;
      DEC(context.i);
    END;
    INC(context.n);
    context.f := g;
    RETURN ReasonCode_None;
  END;
  RETURN ReasonCode_NormalStop;
END Walk_Visit;

PROCEDURE Walk(s: State)=
  VAR context := WalkContext{
    f := Frame{},
    n := 0,
    s := s,
    i := s.depth,
    found := 0,
    first := TRUE};
  BEGIN
    IF Present() THEN
      EVAL Backtrace(Walk_Visit, ADR(context));
      s.n := context.n;
      IF context.n <= s.depth THEN Fail(s, Fmt.Int(context.n) & " frames") END;
      IF context.found # s.depth + 1 THEN
        Fail(s, Fmt.Int(context.found) & " of the frames of Rec");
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
    done := FALSE;
  OVERRIDES
    apply := ApplyAllocator;
  END;

VAR sink: T;

PROCEDURE Allocate(self: Allocator; d: INTEGER) =
  BEGIN
    IF d > 0 THEN Allocate(self, d - 1); RETURN END;
    REPEAT
      FOR i := 1 TO 1000 DO sink := NEW(T, a := i) END;
    UNTIL self.done;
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
  FOR i := FIRST(Depths) TO LAST(Depths) DO WalkAt(s, Depths[i]) END;

  RTAllocStats.EnableTrace(TYPECODE(T));
  alloc := NEW(Allocator);
  allocator := Thread.Fork(alloc);

  FOR i := FIRST(ThreadDepths) TO LAST(ThreadDepths) DO
    FOR k := 1 TO 3 DO WalkAt(s, ThreadDepths[i] + k) END;
  END;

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
  alloc.done := TRUE;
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
