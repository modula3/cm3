(* Equality of procedure values that may be closures (procedure-typed
   formals).  Two are equal if they are the same procedure in the same
   frame.  Two closures always compared unequal, even a formal with
   itself. *)
MODULE Main;
IMPORT IO;

TYPE PP = PROCEDURE (i: INTEGER): INTEGER;

VAR n := 2;

PROCEDURE Y (v: BOOLEAN) =
  BEGIN
    IF v THEN IO.Put ("T") ELSE IO.Put ("F") END;
  END Y;

PROCEDURE F1 (i: INTEGER): INTEGER = BEGIN RETURN i END F1;
PROCEDURE F2 (i: INTEGER): INTEGER = BEGIN RETURN i + 1 END F2;

PROCEDURE Cmp2 (x, y: PP) =
  (* either may be a closure; as values and as branches *)
  BEGIN
    Y (x = y);  Y (x # y);
    IF x = y THEN IO.Put ("e") ELSE IO.Put ("n") END;
    IF x # y THEN IO.Put ("n") ELSE IO.Put ("e") END;
    IO.Put (" ");
  END Cmp2;

PROCEDURE Outer () =
  PROCEDURE N1 (i: INTEGER): INTEGER = BEGIN RETURN i + n END N1;
  PROCEDURE N2 (i: INTEGER): INTEGER = BEGIN RETURN i - n END N2;
  PROCEDURE Cmp (x, y: PP) =
    (* with the nested procedures themselves, and with a top-level one *)
    BEGIN
      Y (x = y);  Y (x # y);  Y (x = N1);  Y (N1 = y);  Y (x = F1);  Y (x = NIL);
      IO.Put (" ");
    END Cmp;
  BEGIN
    Cmp (N1, N1);  Cmp (N1, N2);  Cmp (F1, F1);  Cmp (F1, N1);  Cmp (NIL, N1);
    IO.Put ("\n");
    Cmp2 (N1, N1);  Cmp2 (N1, N2);  Cmp2 (F1, F1);  Cmp2 (F1, F2);  Cmp2 (F1, N1);
    Cmp2 (N2, F2);  Cmp2 (NIL, N1);  Cmp2 (NIL, NIL);
    IO.Put ("\n");
  END Outer;

PROCEDURE Rec (outer: PP;  depth: INTEGER) =
  (* the same nested procedure in two activations: two frames *)
  PROCEDURE N (i: INTEGER): INTEGER = BEGIN RETURN i + depth END N;
  BEGIN
    IF depth = 0 THEN
      Rec (N, 1);
    ELSE
      Cmp2 (outer, N);  Cmp2 (N, outer);  Cmp2 (outer, outer);  Cmp2 (N, N);
      IO.Put ("\n");
    END;
  END Rec;

BEGIN
  Outer ();
  Rec (NIL, 0);
END Main.
