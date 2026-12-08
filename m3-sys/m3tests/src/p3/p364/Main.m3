(* A tagged reference (its low bit set) is not a pointer.  TYPECODE gives it
   REFANY's typecode without looking for a header; ISTYPE, NARROW and
   TYPECASE, which the runtime answers with TYPECODE, treat it likewise. *)
UNSAFE MODULE Main;
IMPORT IO, RuntimeError;

TYPE RI = REF INTEGER;

VAR any, other: REFANY;

PROCEDURE Y (v: BOOLEAN) =
  BEGIN
    IF v THEN IO.Put ("T") ELSE IO.Put ("F") END;
  END Y;

BEGIN
  any := LOOPHOLE (3, REFANY);
  other := LOOPHOLE (5, REFANY);
  Y (TYPECODE (any) = TYPECODE (other));
  Y (TYPECODE (any) = TYPECODE (RI));
  Y (ISTYPE (any, RI));
  Y (ISTYPE (any, REFANY));
  IO.Put ("\n");
  TRY
    EVAL NARROW (any, RI);
    IO.Put ("narrow ok\n");
  EXCEPT RuntimeError.E =>
    IO.Put ("narrow failed\n");
  END;
  TYPECASE any OF
  | RI => IO.Put ("ri\n");
  ELSE IO.Put ("else\n");
  END;
END Main.
