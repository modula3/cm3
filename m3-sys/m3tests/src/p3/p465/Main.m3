(* A call through LOOPHOLE (p, P), p a value formal of procedure type that
   holds a nested procedure, must call the nested procedure, with its
   static link, as the call p (i) does (#1835).  A nested procedure passed
   as an actual is a closure, a pointer to a CL_marker word followed by the
   procedure and its frame, and a call through a formal tests for the
   marker.  A call through any other expression did not, and jumped to the
   marker word as code.  A LOOPHOLE to a procedure type of an operand of a
   procedure type carries a closure as it is, so a call through one tests
   too, when its operand could be a closure.  (A LOOPHOLE of a closure to
   any other type, such as ADDRESS, is a checked runtime error: r018 to
   r021.)

   Checked here, for a nested procedure and for a top-level one (which must
   still be called directly), with and without results (a scalar and a
   record): calls through LOOPHOLE (p, P), through LOOPHOLEs of p to
   another procedure type and back, and through a formal passed such a
   LOOPHOLE; for top-level procedures, also through an ADDRESS made from
   p, and LOOPHOLEs of procedure constants.  The nested procedures read and
   write their own frame's variables while frames of the same procedure,
   further in, call them: each must reach the frame it was passed from.
   Also calls through VAR and READONLY formals bound to a formal holding
   a nested procedure, which a safe module can write: a VAR formal could
   hold a closure too, but a call through one did not test for it. *)
UNSAFE MODULE Main;
IMPORT IO, Fmt;

TYPE
  P = PROCEDURE (i: INTEGER);
  F = PROCEDURE (i: INTEGER): INTEGER;
  R = RECORD a, b, c, d, e: INTEGER END;
  G = PROCEDURE (i: INTEGER): R;
  Q = PROCEDURE (x: TEXT;  y: REAL): BOOLEAN;  (* any other procedure type *)

VAR failures := 0;

PROCEDURE Check (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      IO.Put ("FAIL " & what & ": " & Fmt.Int (got) & ", expected "
                & Fmt.Int (want) & "\n");
      INC (failures);
    END;
  END Check;

PROCEDURE ViaP (p: P;  i: INTEGER) = BEGIN p (i) END ViaP;
PROCEDURE ViaF (f: F;  i: INTEGER): INTEGER = BEGIN RETURN f (i) END ViaF;

(* Call p six ways, with i, i+1, ..., i+5: by name, then through LOOPHOLE.
   Each call adds its argument into whatever p accumulates. *)
PROCEDURE CallP (p: P;  i: INTEGER) =
  BEGIN
    p (i);
    LOOPHOLE (p, P) (i + 1);
    (LOOPHOLE (p, P)) (i + 2);
    LOOPHOLE (LOOPHOLE (p, Q), P) (i + 3);
    ViaP (LOOPHOLE (p, P), i + 4);
    LOOPHOLE (LOOPHOLE (LOOPHOLE (p, Q), Q), P) (i + 5);
  END CallP;

(* The sum of f's results, called the same six ways. *)
PROCEDURE CallF (f: F;  i: INTEGER): INTEGER =
  VAR s := 0;
  BEGIN
    INC (s, f (i));
    INC (s, LOOPHOLE (f, F) (i + 1));
    INC (s, (LOOPHOLE (f, F)) (i + 2));
    INC (s, LOOPHOLE (LOOPHOLE (f, Q), F) (i + 3));
    INC (s, ViaF (LOOPHOLE (f, F), i + 4));
    INC (s, LOOPHOLE (LOOPHOLE (LOOPHOLE (f, Q), Q), F) (i + 5));
    RETURN s;
  END CallF;

(* The sum of the fields of g's results, called four ways. *)
PROCEDURE CallG (g: G;  i: INTEGER): INTEGER =
  VAR r: R;  s := 0;
  PROCEDURE Add (READONLY r: R) =
    BEGIN INC (s, r.a + r.b + r.c + r.d + r.e) END Add;
  BEGIN
    Add (g (i));
    r := LOOPHOLE (g, G) (i + 1);  Add (r);
    Add (LOOPHOLE (LOOPHOLE (g, Q), G) (i + 2));
    r := LOOPHOLE (LOOPHOLE (g, Q), G) (i + 3);  Add (r);
    RETURN s;
  END CallG;

(* A top-level procedure p, through an ADDRESS and an INTEGER made from
   it, and assigned through LOOPHOLE: it is no closure, so none of this
   faults, and each call reaches it.  Called six times, as CallP. *)
PROCEDURE CallTopP (p: P;  i: INTEGER) =
  VAR a: ADDRESS;  n: INTEGER;  v: P;
  BEGIN
    a := LOOPHOLE (p, ADDRESS);
    LOOPHOLE (a, P) (i);
    LOOPHOLE (LOOPHOLE (a, P), P) (i + 1);
    LOOPHOLE (LOOPHOLE (p, ADDRESS), P) (i + 2);
    n := LOOPHOLE (p, INTEGER);
    LOOPHOLE (n, P) (i + 3);
    v := LOOPHOLE (p, P);
    v (i + 4);
    v := LOOPHOLE (LOOPHOLE (p, Q), P);
    v (i + 5);
  END CallTopP;

PROCEDURE CallTopF (f: F;  i: INTEGER): INTEGER =
  VAR a := LOOPHOLE (f, ADDRESS);  s := 0;  v: F;
  BEGIN
    INC (s, LOOPHOLE (a, F) (i));
    INC (s, LOOPHOLE (LOOPHOLE (a, F), F) (i + 1));
    INC (s, LOOPHOLE (LOOPHOLE (f, ADDRESS), F) (i + 2));
    INC (s, LOOPHOLE (LOOPHOLE (f, INTEGER), F) (i + 3));
    v := LOOPHOLE (f, F);
    INC (s, v (i + 4));
    v := LOOPHOLE (LOOPHOLE (f, Q), F);
    INC (s, v (i + 5));
    RETURN s;
  END CallTopF;

PROCEDURE CallTopG (g: G;  i: INTEGER): INTEGER =
  VAR a := LOOPHOLE (g, ADDRESS);  r: R;  s := 0;
  PROCEDURE Add (READONLY r: R) =
    BEGIN INC (s, r.a + r.b + r.c + r.d + r.e) END Add;
  BEGIN
    Add (LOOPHOLE (a, G) (i));
    r := LOOPHOLE (a, G) (i + 1);  Add (r);
    Add (LOOPHOLE (LOOPHOLE (g, ADDRESS), G) (i + 2));
    r := LOOPHOLE (LOOPHOLE (g, INTEGER), G) (i + 3);  Add (r);
    RETURN s;
  END CallTopG;

VAR topSum := 0;

PROCEDURE TopP (i: INTEGER) =
  BEGIN INC (topSum, i) END TopP;

PROCEDURE TopF (i: INTEGER): INTEGER =
  BEGIN RETURN 1000 + i END TopF;

PROCEDURE TopG (i: INTEGER): R =
  BEGIN RETURN R {i, 2 * i, 3 * i, 4 * i, 5 * i} END TopG;

(* Sum of 6 calls of CallP or CallF from i: 6i + 15. *)
PROCEDURE Six (i: INTEGER): INTEGER =
  BEGIN RETURN 6 * i + 15 END Six;

(* depth's own nested procedures run from depth's frame and, passed as
   outerP, outerF and outerG, from the frame one in; their sums are
   checked once both have called them. *)
PROCEDURE Outer (depth: INTEGER;  haveOuter: BOOLEAN;
                 outerP: P;  outerF: F;  outerG: G) =
  VAR base := 100 * depth;  sum := 0;  calls := 0;

  PROCEDURE N (i: INTEGER) =
    BEGIN
      INC (sum, i);  INC (calls);
    END N;

  PROCEDURE NF (i: INTEGER): INTEGER =
    BEGIN
      INC (calls);  RETURN base + i;
    END NF;

  PROCEDURE NG (i: INTEGER): R =
    BEGIN
      INC (calls);  RETURN R {base, i, depth, -base, 7};
    END NG;

  BEGIN
    (* depth's own nested procedures, from depth's frame *)
    CallP (N, 1);
    Check ("N from its own frame", sum, Six (1));
    Check ("NF from its own frame", CallF (NF, 1), 6 * base + Six (1));
    (* each NG result sums to depth + i + 7 *)
    Check ("NG from its own frame", CallG (NG, 1),
           4 * (depth + 7) + 1 + 2 + 3 + 4);

    (* the frame one out's nested procedures, from this frame *)
    IF haveOuter THEN
      CallP (outerP, 10);
      Check ("outer F from an inner frame", CallF (outerF, 10),
             6 * (base + 100) + Six (10));
      Check ("outer G from an inner frame", CallG (outerG, 10),
             4 * (depth + 1 + 7) + 10 + 11 + 12 + 13);
      Check ("this frame's sum after the outer frame's calls", sum, Six (1));
    END;

    IF depth > 0 THEN
      Outer (depth - 1, TRUE, N, NF, NG);
      (* the frame one in added Six (10) through N *)
      Check ("sum after the inner frame's calls", sum, Six (1) + Six (10));
      Check ("calls", calls, 6 + 6 + 4 + 6 + 6 + 4);
    ELSE
      Check ("calls", calls, 6 + 6 + 4);
    END;
    IO.Put ("depth " & Fmt.Int (depth) & ": sum " & Fmt.Int (sum)
              & ", calls " & Fmt.Int (calls) & "\n");
  END Outer;

(* The case in #1835. *)
PROCEDURE F1 () =
  VAR seen := 0;
  PROCEDURE F2 (i: INTEGER) =
    BEGIN
      seen := 10 * seen + i;
    END F2;
  PROCEDURE F3 (p: P) =
    BEGIN
      p (1);
      LOOPHOLE (p, P) (2);
    END F3;
  BEGIN
    F3 (F2);
    Check ("#1835", seen, 12);
  END F1;

(* A value formal holding a closure, passed by VAR and by READONLY. *)
PROCEDURE ViaVar (VAR q: P;  i: INTEGER) = BEGIN q (i) END ViaVar;
PROCEDURE ViaRO (READONLY q: P;  i: INTEGER) = BEGIN q (i) END ViaRO;

PROCEDURE ByRef () =
  VAR seen := 0;  v: P := TopP;
  PROCEDURE N (i: INTEGER) =
    BEGIN
      seen := 10 * seen + i;
    END N;
  PROCEDURE Pass (p: P) =
    BEGIN
      ViaVar (p, 1);
      ViaRO (p, 2);
      p (3);
    END Pass;
  BEGIN
    Pass (N);
    Check ("closure through VAR and READONLY formals", seen, 123);
    topSum := 0;
    ViaVar (v, 4);
    ViaRO (v, 5);
    Pass (TopP);
    Check ("TopP through VAR and READONLY formals", topSum, 4 + 5 + 1 + 2 + 3);
  END ByRef;

BEGIN
  F1 ();

  (* top-level procedures, through formals *)
  CallP (TopP, 1);
  Check ("TopP", topSum, Six (1));
  Check ("TopF", CallF (TopF, 1), 6 * 1000 + Six (1));
  Check ("TopG", CallG (TopG, 1), 15 * (1 + 2 + 3 + 4));

  (* top-level procedures, through formals, ADDRESS and INTEGER *)
  topSum := 0;
  CallTopP (TopP, 1);
  Check ("TopP through ADDRESS", topSum, Six (1));
  Check ("TopF through ADDRESS", CallTopF (TopF, 1), 6 * 1000 + Six (1));
  Check ("TopG through ADDRESS", CallTopG (TopG, 1), 15 * (1 + 2 + 3 + 4));

  (* top-level procedure constants, through LOOPHOLE *)
  topSum := 0;
  LOOPHOLE (TopP, P) (3);
  LOOPHOLE (LOOPHOLE (TopP, ADDRESS), P) (4);
  LOOPHOLE (LOOPHOLE (TopP, Q), P) (5);
  Check ("LOOPHOLE (TopP, P)", topSum, 12);
  Check ("LOOPHOLE (TopF, F)", LOOPHOLE (TopF, F) (5), 1005);
  Check ("LOOPHOLE (TopG, G)", LOOPHOLE (TopG, G) (2).e, 10);

  Outer (3, FALSE, TopP, TopF, TopG);

  ByRef ();

  IF failures = 0 THEN
    IO.Put ("ok\n");
  ELSE
    IO.Put (Fmt.Int (failures) & " failures\n");
  END;
END Main.
