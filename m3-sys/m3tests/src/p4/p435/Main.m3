(* A LONGREAL literal whose low bytes are a REAL literal's.

   The integrated back end pools a unit's floating-point literals and
   gives equal ones one slot.  It compared only the new literal's bytes:
   a LONGREAL whose eight bytes began with a REAL literal's four, and
   whose upper four matched whatever the four-byte REAL left behind in the
   comparison buffer, was given the REAL's slot.  It then read its upper
   half from the next literal in the pool.  p417 failed that way on
   I386_NT through MSIR: Extended.MinPos * 3.0X0 / 2.0X0, bits
   16_0000000000000002, read 16_7eaaaaaa00000002, the upper half from
   LAST (REAL) / 3.0.

   The literals are used in the reverse of their order in the pool: the
   last one used is pooled first.  So the REAL 2.8E-45 (16_00000002)
   goes first, the REAL 1.0 after it, and the LONGREAL with the same low
   bytes is looked up last. *)

UNSAFE MODULE Main;

IMPORT IO, Fmt;

VAR
  l: LONGREAL;  r, one: REAL;
  failures := 0;

PROCEDURE Check (what: TEXT;  x: LONGREAL;  bits: LONGINT) =
  VAR b := LOOPHOLE (x, LONGINT);
  BEGIN
    IF b = bits THEN
      IO.Put ("ok   " & what & "\n");
    ELSE
      IO.Put ("FAIL " & what & ": " & Fmt.LongUnsigned (b) & "\n");
      INC (failures);
    END;
  END Check;

BEGIN
  l := 9.8813129168249309D-324;   (* 16_0000000000000002 *)
  one := 1.0;                     (* 16_3F800000 *)
  r := 2.8025969E-45;             (* 16_00000002 *)
  Check ("LONGREAL 2 * MinPos", l, 16_0000000000000002L);
  Check ("REAL 2 * MinPos", FLOAT (r, LONGREAL), 16_36B0000000000000L);
  Check ("REAL 1.0", FLOAT (one, LONGREAL), 16_3FF0000000000000L);
  IF failures = 0 THEN IO.Put ("all ok\n") ELSE IO.Put ("failures\n") END;
END Main.
