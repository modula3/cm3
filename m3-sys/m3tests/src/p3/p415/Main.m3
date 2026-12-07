(* A variable read by its own initializer sees a value of its type: the
   language default, stored before the initializer runs.  The front end
   used to skip the default (it defers it when an initializer follows),
   so the read saw whatever was in the slot. *)

MODULE Main;

IMPORT IO, Fmt;

TYPE
  R = RECORD k: [3 .. 9];  j: [3 .. 9];  p: REF INTEGER END;

VAR g: [7 .. 9] := g;            (* a global *)

PROCEDURE Dirty () =
  (* leaves non-zero, out-of-range garbage where P's locals will be *)
  VAR a: ARRAY [0 .. 63] OF INTEGER;
  BEGIN
    FOR i := FIRST (a) TO LAST (a) DO a[i] := 16_DEAD0 END;
    Use (a);
  END Dirty;

PROCEDURE Use (<*UNUSED*> VAR a: ARRAY OF INTEGER) =
  BEGIN
  END Use;

PROCEDURE P () =
  VAR
    f: [2 .. 4] := f;
    p: REF INTEGER := p;
    r: R := R {k := 5, j := r.j, p := NIL};   (* may be built in place *)
    x, y: [2 .. 4] := y;         (* one initializer for both *)
  BEGIN
    IO.Put ("f = " & Fmt.Int (f) & "\n");
    IO.Put ("p = NIL: " & Fmt.Bool (p = NIL) & "\n");
    IO.Put ("r.k = " & Fmt.Int (r.k) & ", r.j = " & Fmt.Int (r.j) & "\n");
    IO.Put ("x = " & Fmt.Int (x) & ", y = " & Fmt.Int (y) & "\n");
  END P;

BEGIN
  IO.Put ("g = " & Fmt.Int (g) & "\n");
  Dirty ();
  P ();
END Main.
