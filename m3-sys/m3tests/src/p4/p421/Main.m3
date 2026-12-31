(* A unit's object layouts, and the uses of other units' layouts that it
   records in its link information (C/D/o/p records, for layouts found
   through "magic"), must not depend on the units compiled before it in the
   same cm3 run (issue #1632).

   X.T is opaque and XF reveals it.  Y1.S and Y2.S are object types over
   X.T, so their field offsets depend on X.T's size.  A1 uses Y1.S's field
   and A2 uses Y2.S's; neither imports XF, so each can find those offsets
   only through XF's link information, and must record that use.

   ObjectType.GetOffsets cached a type's offsets on the type, which every
   unit compiled in the run shares, and reused them in the units compiled
   after it:
   - Y1 and A1 are compiled before XF, when its layout is not there yet.
     Y1's failure to find Y1.S's offsets was cached, so A1 did not look for
     them: it recorded neither the use nor its wish for X.T's layout, the
     builder did not recompile it once XF gave the layout, and it kept the
     slower code.
   - Y2 imports XF, so it computes Y2.S's offsets from the revelation.  A2
     reused them without seeing the revelation or recording the layout it
     depends on: it would keep stale offsets if XF's revelation changed.

   The program reads its own link information (pgm.mx, beside it in the
   build directory) and reports, for A1 and A2, whether they record a layout
   use. *)

MODULE Main;

IMPORT FileRd, IO, IntTextTbl, OSError, Rd, Text, Thread;

VAR
  names := NEW (IntTextTbl.Default).init ();  (* name number -> name *)
  unit  := "";
  usesA1, usesA2 := FALSE;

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
          IF    Text.Equal (unit, "A1") THEN usesA1 := TRUE
          ELSIF Text.Equal (unit, "A2") THEN usesA2 := TRUE
          END;
        END;
      END;
    END;
    Rd.Close (rd);
  EXCEPT
  | OSError.E, Rd.Failure, Rd.EndOfFile, Thread.Alerted =>
      IO.Put ("cannot read pgm.mx\n");
  END;
  Report ("A1", usesA1);
  Report ("A2", usesA2);
END Main.
