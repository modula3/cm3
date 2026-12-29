GENERIC MODULE Cases ();

(* The value a dereference reaches is discarded, or kept in a variable that
   is not read, at all or on every path. *)

IMPORT Child;

TYPE
  R = RECORD a, b: INTEGER END;
  Packed = RECORD
             x: BITS 3 FOR [0 .. 7];
             y: BITS 5 FOR [0 .. 31];
             z: BITS 24 FOR [0 .. 1000];
           END;
  O = OBJECT f: INTEGER;  t: TEXT END;

VAR
  i   : REF INTEGER := NIL;
  r   : REF R := NIL;
  rr  := NEW (REF REF R);
  p   : REF Packed := NIL;
  o   : O := NIL;
  v   : REF ARRAY OF INTEGER := NIL;
  f   : REF ARRAY [0 .. 9] OF INTEGER := NIL;
  sum := 0;
  two := 2;

(*------------------------------------------------------------ discarded ---*)

PROCEDURE EvalDeref () = BEGIN EVAL i^ END EvalDeref;
PROCEDURE EvalField () = BEGIN EVAL r.b END EvalField;
PROCEDURE EvalRecord () = BEGIN EVAL r^ END EvalRecord;
PROCEDURE EvalChain () = BEGIN EVAL rr^.b END EvalChain;
PROCEDURE EvalPacked () = BEGIN EVAL p.y END EvalPacked;
PROCEDURE EvalObject () = BEGIN EVAL o.f END EvalObject;
PROCEDURE EvalText () = BEGIN EVAL o.t END EvalText;
PROCEDURE EvalNumber () = BEGIN EVAL NUMBER (v^) END EvalNumber;
PROCEDURE EvalLast () = BEGIN EVAL LAST (v^) END EvalLast;
PROCEDURE EvalOpen () = BEGIN EVAL v[0] END EvalOpen;
PROCEDURE EvalFixed () = BEGIN EVAL f[two] END EvalFixed;
PROCEDURE EvalSum () = BEGIN EVAL r.a + 2 * r.b END EvalSum;
PROCEDURE EvalWith () = BEGIN WITH z = r.b DO EVAL z END END EvalWith;

(*------------------------------------------------- in a variable, unread ---*)

PROCEDURE InitUnread () =
  VAR x := r.b;
  BEGIN x := two;  sum := sum + x END InitUnread;

PROCEDURE AssignUnread () =
  VAR x: INTEGER;
  BEGIN x := r.b END AssignUnread;

PROCEDURE RecordUnread () =
  VAR x := r^;
  BEGIN EVAL x.a END RecordUnread;

PROCEDURE SumUnread () =
  VAR x := 0;
  BEGIN FOR k := 1 TO two DO x := x + r.b END END SumUnread;

PROCEDURE OnePath () =
  VAR x := r.b;
  BEGIN IF two = 3 THEN sum := x END END OnePath;

(* An optimizer may take the first load to show that q is not NIL, delete the
   check of the second, and then delete the load, as its value is lost. *)

PROCEDURE AfterFirst () =
  VAR q := r;
  BEGIN sum := q.a;  sum := 0;  EVAL q.b END AfterFirst;

PROCEDURE AfterSecond () =
  VAR q := r;
  BEGIN sum := q.b;  sum := 0;  EVAL q.a END AfterSecond;

(*--------------------------------------------------------- for comparison ---*)

PROCEDURE Used () = BEGIN sum := sum + r.b END Used;
PROCEDURE Stored () = BEGIN r.b := two END Stored;

PROCEDURE Run (n: TEXT) =
  BEGIN
    Child.Case (n, "EvalDeref", EvalDeref);
    Child.Case (n, "EvalField", EvalField);
    Child.Case (n, "EvalRecord", EvalRecord);
    Child.Case (n, "EvalChain", EvalChain);
    Child.Case (n, "EvalPacked", EvalPacked);
    Child.Case (n, "EvalObject", EvalObject);
    Child.Case (n, "EvalText", EvalText);
    Child.Case (n, "EvalNumber", EvalNumber);
    Child.Case (n, "EvalLast", EvalLast);
    Child.Case (n, "EvalOpen", EvalOpen);
    Child.Case (n, "EvalFixed", EvalFixed);
    Child.Case (n, "EvalSum", EvalSum);
    Child.Case (n, "EvalWith", EvalWith);
    Child.Case (n, "InitUnread", InitUnread);
    Child.Case (n, "AssignUnread", AssignUnread);
    Child.Case (n, "RecordUnread", RecordUnread);
    Child.Case (n, "SumUnread", SumUnread);
    Child.Case (n, "OnePath", OnePath);
    Child.Case (n, "AfterFirst", AfterFirst);
    Child.Case (n, "AfterSecond", AfterSecond);
    Child.Case (n, "Used", Used);
    Child.Case (n, "Stored", Stored);
  END Run;

BEGIN
END Cases.
