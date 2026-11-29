(* Every unit that uses an object layout found through another unit's link
   information ("magic": here Rd.T's size, for I.T's field f) must record
   that use in its own link information (C/D/o/p records), so that the
   builder recompiles it and the linker checks it when that layout changes.

   I.T is shared by every unit compiled in one run, and ObjectType.GetOffsets
   cached its offsets on it: only the first unit to compute them recorded
   the use (here I), and A and B, which compile t.f with that offset,
   recorded nothing.

   The program reads its own link information (pgm.mx, beside it in the
   build directory) and reports, for A and B, whether they record a layout
   use. *)

MODULE Main;

IMPORT FileRd, IO, IntTextTbl, OSError, Rd, Text, Thread;

VAR
  names := NEW (IntTextTbl.Default).init ();  (* name number -> name *)
  unit  := "";
  usesA, usesB := FALSE;

PROCEDURE Number (line: TEXT): INTEGER =
  (* the decimal number after a record's letter *)
  VAR n := 0;  i := 1;  c: CHAR;
  BEGIN
    WHILE i < Text.Length (line) DO
      c := Text.GetChar (line, i);
      IF c < '0' OR c > '9' THEN EXIT END;
      n := n * 10 + ORD (c) - ORD ('0');
      INC (i);
    END;
    RETURN n;
  END Number;

PROCEDURE Report (u: TEXT;  uses: BOOLEAN) =
  BEGIN
    IF uses THEN
      IO.Put (u & " records the object layout it uses\n");
    ELSE
      IO.Put (u & " does NOT record the object layout it uses\n");
    END;
  END Report;

VAR rd: Rd.T;  line: TEXT;  c, d: CHAR;
BEGIN
  TRY
    rd := FileRd.Open ("pgm.mx");
    WHILE NOT Rd.EOF (rd) DO
      line := Rd.GetLine (rd);
      IF Text.Length (line) > 1 THEN
        c := Text.GetChar (line, 0);
        d := Text.GetChar (line, 1);
        IF c = 'N' THEN       (* Nk name *)
          EVAL names.put (Number (line),
                          Text.Sub (line, Text.FindChar (line, ' ') + 1));
        ELSIF (c = 'I' OR c = 'M') AND '0' <= d AND d <= '9' THEN
          (* a unit: Mk ... for module k *)
          unit := "";
          IF c = 'M' THEN EVAL names.get (Number (line), unit) END;
        ELSIF c = 'C' OR c = 'D' OR c = 'o' OR c = 'p' THEN
          (* a use of an object layout found through magic *)
          IF    Text.Equal (unit, "A") THEN usesA := TRUE
          ELSIF Text.Equal (unit, "B") THEN usesB := TRUE
          END;
        END;
      END;
    END;
    Rd.Close (rd);
  EXCEPT
  | OSError.E, Rd.Failure, Rd.EndOfFile, Thread.Alerted =>
      IO.Put ("cannot read pgm.mx\n");
  END;
  Report ("A", usesA);
  Report ("B", usesB);
END Main.
