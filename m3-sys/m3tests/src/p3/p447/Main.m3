(* An exception's argument stays reachable from the RAISE to the handler
   that binds it, however long the FINALLY clauses in between run, and
   whatever they raise and handle themselves.

   Under native C++ exception handling (ex_stack) the activation, which
   holds the argument, was a heap object that the throw and the handlers
   held by address: the collector saw no reference to the argument while
   a FINALLY clause ran (nor any to the activation from the throw to the
   catch), and freed it (#1745).  Now the raising thread's slot holds the
   activation and its argument in flight, and each handler keeps the
   activation's address and the argument in its own frame, where the
   collector sees them.

   Each argument is large, so that it has pages of its own, and is
   followed by a large filler, so that no other object of the raise is on
   its pages: the collector keeps a whole page that a stack refers to.  A
   weak reference tells whether the collector found the argument
   unreachable, and the handler checks its contents. *)

MODULE Main;

IMPORT IO, Fmt, RTCollector, WeakRef;

TYPE R = REF ARRAY OF INTEGER;

EXCEPTION E(R);  F(R);

CONST N = 20000;  (* elements: more than a page *)

VAR
  raise1: PROCEDURE (k: INTEGER) RAISES {E} := Raise1;  (* not inlined *)
  w: WeakRef.T;
  sink: R;
  lost, wrong := 0;

PROCEDURE Make (k: INTEGER): R =
  VAR r := NEW(R, N);
  BEGIN
    FOR i := 0 TO N-1 DO r[i] := k + i END;
    sink := NEW(R, N);  sink := NIL;
    RETURN r;
  END Make;

PROCEDURE Check (r: R;  k: INTEGER) =
  BEGIN
    FOR i := 0 TO N-1 DO
      IF r[i] # k + i THEN INC(wrong); RETURN END;
    END;
  END Check;

PROCEDURE Raise1 (k: INTEGER) RAISES {E} =
  VAR r := Make(k);
  BEGIN
    w := WeakRef.FromRef(r);
    RAISE E(r);
  END Raise1;

(* Collect, overwrite what was freed, and collect again; then see whether
   the argument raised last was found unreachable. *)
PROCEDURE Churn () =
  BEGIN
    RTCollector.Collect();
    FOR i := 1 TO 10 DO
      sink := NEW(R, N);
      FOR j := 0 TO N-1 DO sink[j] := -1 END;
    END;
    sink := NIL;
    RTCollector.Collect();
    IF WeakRef.ToRef(w) = NIL THEN INC(lost) END;
  END Churn;

PROCEDURE Finally (k: INTEGER) =
  BEGIN
    TRY
      TRY raise1(k) FINALLY Churn() END;
    EXCEPT E(r) => Check(r, k);
    END;
  END Finally;

(* The FINALLY clause raises and handles an exception of its own before
   the first goes on. *)
PROCEDURE Nested (k: INTEGER) =
  VAR wf: WeakRef.T;
  BEGIN
    TRY
      TRY
        raise1(k);
      FINALLY
        wf := w;
        TRY RAISE F(Make(-k)) EXCEPT F(q) => Check(q, -k) END;
        w := wf;
        Churn();
      END;
    EXCEPT E(r) => Check(r, k);
    END;
  END Nested;

(* A handler that collects before it raises its argument again. *)
PROCEDURE Reraise (k: INTEGER) =
  BEGIN
    TRY
      TRY
        raise1(k);
      EXCEPT E(r) =>
        TRY RAISE E(r) FINALLY Churn() END;
      END;
    EXCEPT E(r) => Check(r, k);
    END;
  END Reraise;

(* A RAISE in a FINALLY clause replaces the exception. *)
PROCEDURE Replace (k: INTEGER) =
  BEGIN
    TRY
      TRY raise1(k) FINALLY Churn(); RAISE F(Make(k + 1)) END;
    EXCEPT
    | E => INC(wrong);
    | F(q) => Check(q, k + 1);
    END;
  END Replace;

PROCEDURE Report (name: TEXT) =
  BEGIN
    IO.Put(name & ": lost " & Fmt.Int(lost) & ", wrong " & Fmt.Int(wrong) & "\n");
    lost := 0;  wrong := 0;
  END Report;

BEGIN
  FOR k := 1 TO 10 DO Finally(k * 100000) END;  Report("FINALLY");
  FOR k := 1 TO 10 DO Nested(k * 100000) END;   Report("nested raise in FINALLY");
  FOR k := 1 TO 10 DO Reraise(k * 100000) END;  Report("re-raise");
  FOR k := 1 TO 10 DO Replace(k * 100000) END;  Report("RAISE in FINALLY");
END Main.
