(* <*TRACE*>: the procedure is called after each statement that can change
   the variable: an assignment, INC and DEC, a call it is a VAR actual of
   (of any type, in a statement or an expression), and an atomic operation
   that writes it. *)

MODULE Main;

IMPORT IO, Fmt, AtomicInteger;

TYPE R = RECORD a, b := 0 END;  A = ARRAY [0..2] OF INTEGER;

VAR
  x := 0          <*TRACE T*>;
  r := R {}       <*TRACE TR*>;
  a := A {0, ..}  <*TRACE TA*>;
  at: AtomicInteger.T  <*TRACE TAt*>;
  exp := 0        <*TRACE T*>;
  y := 0;

PROCEDURE T (name: TEXT;  READONLY v: INTEGER) =
  BEGIN IO.Put ("  " & name & " = " & Fmt.Int (v) & "\n") END T;
PROCEDURE TR (name: TEXT;  READONLY v: R) =
  BEGIN IO.Put ("  " & name & " = " & Fmt.Int (v.a) & " " & Fmt.Int (v.b) & "\n") END TR;
PROCEDURE TA (name: TEXT;  READONLY v: A) =
  BEGIN IO.Put ("  " & name & " = " & Fmt.Int (v[0]) & " " & Fmt.Int (v[2]) & "\n") END TA;
PROCEDURE TAt (name: TEXT;  <*UNUSED*> READONLY v: AtomicInteger.T) =
  BEGIN IO.Put ("  " & name & " written\n") END TAt;

PROCEDURE V  (VAR i: INTEGER) = BEGIN i := 42 END V;
PROCEDURE F  (VAR i: INTEGER): INTEGER = BEGIN i := 43;  RETURN 1 END F;
PROCEDURE VR (VAR q: R) = BEGIN q.a := 7 END VR;
PROCEDURE VO (VAR o: ARRAY OF INTEGER) = BEGIN o[0] := 9 END VO;
PROCEDURE RO (READONLY i: INTEGER) = BEGIN EVAL i END RO;

BEGIN
  IO.Put ("assignment\n");             x := 1;
  IO.Put ("INC\n");                    INC (x);
  IO.Put ("VAR actual\n");             V (x);
  IO.Put ("VAR actual of a function\n");  y := F (x);
  IO.Put ("READONLY actual\n");        RO (x);
  IO.Put ("record\n");                 VR (r);
  IO.Put ("field\n");                  V (r.b);
  IO.Put ("open array\n");             VO (a);
  IO.Put ("element\n");                V (a[2]);
  IO.Put ("Store\n");                  AtomicInteger.Store (at, 7);
  IO.Put ("Load\n");                   y := AtomicInteger.Load (at);
  IO.Put ("Swap\n");                   y := AtomicInteger.Swap (at, 3);
  IO.Put ("FetchInc\n");               y := AtomicInteger.FetchInc (at);
  IO.Put ("FetchDec\n");               y := AtomicInteger.FetchDec (at);
  IO.Put ("FetchAnd\n");               y := AtomicInteger.FetchAnd (at, 3);
  IO.Put ("FetchOr\n");                y := AtomicInteger.FetchOr (at, 3);
  IO.Put ("FetchXor\n");               y := AtomicInteger.FetchXor (at, 1);
  IO.Put ("CompareSwap\n");            EVAL AtomicInteger.CompareSwap (at, exp, 5);
  IO.Put ("end\n");
END Main.
