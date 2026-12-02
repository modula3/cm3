(* A field's default value is part of its record or object type.  "The
   default values are included" in the expanded definition of a record type
   (2.2.4), and two types are the same if their definitions become the same
   when expanded, constant expressions being replaced by their values (2.2).
   So two record or object types that differ only in a field's default, or
   in whether it has one, are different types, as two procedure types that
   differ in a parameter's default are (2.2.8). *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  A2 = ARRAY [0 .. 1] OF INTEGER;
  Color = {Red, Green, Blue};

  R0  = RECORD f: INTEGER END;
  R1  = RECORD f: INTEGER := 0 END;
  R1b = RECORD f: INTEGER := 0 END;        (* R1 again *)
  R1c = RECORD f: INTEGER := 3 - 3 END;    (* R1: the expression's value *)
  R1d = RECORD f := 0 END;                 (* R1: the type is the default's *)
  R2  = RECORD f: INTEGER := 1 END;

  T1  = RECORD t: TEXT := "a";  r: REAL := 1.5;  c := Color.Green END;
  T1b = RECORD t: TEXT := "a";  r: REAL := 1.5;  c := Color.Green END;
  T2  = RECORD t: TEXT := "b";  r: REAL := 1.5;  c := Color.Green END;
  T3  = RECORD t: TEXT := "a";  r: REAL := 2.5;  c := Color.Green END;
  T4  = RECORD t: TEXT := "a";  r: REAL := 1.5;  c := Color.Blue END;
  T5  = RECORD t: TEXT := NIL;  r: REAL := 1.5;  c := Color.Green END;

  C1  = RECORD a := A2 {1, 2};  s := SET OF Color {Color.Red} END;
  C1b = RECORD a := A2 {1, 2};  s := SET OF Color {Color.Red} END;
  C2  = RECORD a := A2 {1, 3};  s := SET OF Color {Color.Red} END;
  C3  = RECORD a := A2 {1, 2};  s := SET OF Color {Color.Blue} END;

  O0  = OBJECT f: INTEGER END;
  O1  = OBJECT f: INTEGER := 0 END;
  O1b = OBJECT f: INTEGER := 0 END;
  O2  = OBJECT f: INTEGER := 1 END;

  P1  = PROCEDURE (x: INTEGER := 0);
  P1b = PROCEDURE (x: INTEGER := 0);
  P2  = PROCEDURE (x: INTEGER := 1);

PROCEDURE Same (a, b: INTEGER): TEXT =
  BEGIN
    IF a = b THEN RETURN "same " ELSE RETURN "differ " END;
  END Same;

VAR x: REFANY;
BEGIN
  IO.Put ("R1: " & Same (TYPECODE (REF R1), TYPECODE (REF R1b))
                 & Same (TYPECODE (REF R1), TYPECODE (REF R1c))
                 & Same (TYPECODE (REF R1), TYPECODE (REF R1d))
                 & Same (TYPECODE (REF R1), TYPECODE (REF R2))
                 & Same (TYPECODE (REF R1), TYPECODE (REF R0)) & "\n");
  IO.Put ("T1: " & Same (TYPECODE (REF T1), TYPECODE (REF T1b))
                 & Same (TYPECODE (REF T1), TYPECODE (REF T2))
                 & Same (TYPECODE (REF T1), TYPECODE (REF T3))
                 & Same (TYPECODE (REF T1), TYPECODE (REF T4))
                 & Same (TYPECODE (REF T1), TYPECODE (REF T5)) & "\n");
  IO.Put ("C1: " & Same (TYPECODE (REF C1), TYPECODE (REF C1b))
                 & Same (TYPECODE (REF C1), TYPECODE (REF C2))
                 & Same (TYPECODE (REF C1), TYPECODE (REF C3)) & "\n");
  IO.Put ("O1: " & Same (TYPECODE (O1), TYPECODE (O1b))
                 & Same (TYPECODE (O1), TYPECODE (O2))
                 & Same (TYPECODE (O1), TYPECODE (O0)) & "\n");
  IO.Put ("P1: " & Same (TYPECODE (REF P1), TYPECODE (REF P1b))
                 & Same (TYPECODE (REF P1), TYPECODE (REF P2)) & "\n");
  x := NEW (REF R2);
  IO.Put (Fmt.Bool (ISTYPE (x, REF R2)) & " " & Fmt.Bool (ISTYPE (x, REF R1)) & " "
          & Fmt.Int (NARROW (x, REF R2).f) & " " & Fmt.Int (NEW (REF R1).f) & " "
          & Fmt.Int (NEW (O2).f) & " " & Fmt.Int (NEW (REF C2).a[1]) & "\n");
END Main.
