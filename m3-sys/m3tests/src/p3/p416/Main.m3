(* NEW of an open array whose elements are packed in fewer than eight bits
   gives each element its type's default.  The C walk's compiler failed an
   assertion on these; the MSIR walk left the allocator's zeros, outside
   the elements' types. *)

MODULE Main;

IMPORT IO, Fmt;

TYPE
  B4 = BITS 4 FOR [1 .. 10];        (* two to a byte *)
  B2 = BITS 2 FOR [1 .. 3];         (* four to a byte *)
  R4 = REF ARRAY OF B4;
  R2 = REF ARRAY OF B2;
  R44 = REF ARRAY OF ARRAY OF B4;

VAR g := NEW (R4, 5);               (* a global, as scoreboard probe B-t01 *)

PROCEDURE Put4 (tag: TEXT;  READONLY a: ARRAY OF B4) =
  BEGIN
    IO.Put (tag & " (" & Fmt.Int (NUMBER (a)) & "):");
    FOR i := 0 TO LAST (a) DO IO.Put (" " & Fmt.Int (a[i])) END;
    IO.Put ("\n");
  END Put4;

PROCEDURE Put2 (tag: TEXT;  READONLY a: ARRAY OF B2) =
  BEGIN
    IO.Put (tag & " (" & Fmt.Int (NUMBER (a)) & "):");
    FOR i := 0 TO LAST (a) DO IO.Put (" " & Fmt.Int (a[i])) END;
    IO.Put ("\n");
  END Put2;

PROCEDURE P () =
  VAR m := NEW (R44, 3, 3);
  BEGIN
    Put4 ("global B4", g^);
    FOR n := 0 TO 5 DO Put4 ("B4", NEW (R4, n)^) END;
    FOR n := 1 TO 9 DO Put2 ("B2", NEW (R2, n)^) END;
    IO.Put ("B4 3x3:");
    FOR i := 0 TO 2 DO FOR j := 0 TO 2 DO IO.Put (" " & Fmt.Int (m[i, j])) END END;
    IO.Put ("\n");
  END P;

BEGIN
  P ();
END Main.
