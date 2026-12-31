(* ADR of a variable, field or element that holds a traced reference is an
   ADDRESS like any other: returned, passed, compared, subtracted and
   assigned. *)

UNSAFE MODULE Main;

IMPORT IO, Fmt;

TYPE
  Row = REF ARRAY OF REFANY;
  R   = REF RECORD i := 0;  f, g: REFANY := NIL;  o: OBJECT END := NIL;  row: Row END;

VAR r := NEW (R);  global: REFANY := NIL;

PROCEDURE Field  (r: R): ADDRESS = BEGIN RETURN ADR (r.f) END Field;
PROCEDURE Object (r: R): ADDRESS = BEGIN RETURN ADR (r.o) END Object;
PROCEDURE Elt    (r: R;  i: INTEGER): ADDRESS = BEGIN RETURN ADR (r.row[i]) END Elt;
PROCEDURE Global (): ADDRESS = BEGIN RETURN ADR (global) END Global;
PROCEDURE Actual (VAR x: REFANY): ADDRESS = BEGIN RETURN ADR (x) END Actual;
PROCEDURE Whole  (r: R): ADDRESS = BEGIN RETURN ADR (r^) END Whole;
PROCEDURE Same   (a, b: ADDRESS): BOOLEAN = BEGIN RETURN a = b END Same;

BEGIN
  r.row := NEW (Row, 4);
  VAR a: ADDRESS := ADR (r.f);  BEGIN
    IO.Put (Fmt.Bool (a = Field (r)) & " " & Fmt.Bool (Same (ADR (r.f), Actual (r.f))) & "\n");
  END;
  IO.Put (Fmt.Bool (Object (r) = ADR (r.o)) & " " & Fmt.Bool (Global () = ADR (global))
          & " " & Fmt.Bool (Whole (r) = ADR (r.i)) & "\n");
  IO.Put (Fmt.Int ((Elt (r, 3) - Elt (r, 0)) DIV ADRSIZE (REFANY)) & " "
          & Fmt.Int ((ADR (r.g) - Field (r)) DIV ADRSIZE (REFANY)) & "\n");
END Main.
