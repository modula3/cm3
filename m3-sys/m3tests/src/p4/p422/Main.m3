(* Every unit that uses a builtin interface's procedure, here Word.And,
   records its version stamp in its link information (an "i" record), as
   for any imported procedure (issue #1632).

   The builtin interfaces (Word, Long, the Atomic ones, Compiler) are built
   once per cm3 run, and their values were not on the interface's list of
   values that Module.MakeCurrent resets for each unit.  So their per-unit
   flags (used, declared, ...) carried over from one unit to the next: only
   the first unit in the run to use Word.And (here A) recorded the stamp,
   and B, compiled after it, did not.

   The program reads its own link information (pgm.mx, beside it in the
   build directory) and reports, for A and B, whether they record the
   stamp. *)

MODULE Main;

IMPORT FileRd, IO, IntTextTbl, OSError, Rd, Text, Thread;

VAR
  names  := NEW (IntTextTbl.Default).init ();  (* name number -> name *)
  stamps := NEW (IntTextTbl.Default).init ();  (* stamp number -> intf.name *)
  unit   := "";
  usesA, usesB := FALSE;

PROCEDURE Number (line: TEXT;  VAR i: INTEGER): INTEGER =
  (* the decimal number at line[i], skipping one leading space *)
  VAR n := 0;  c: CHAR;
  BEGIN
    IF i < Text.Length (line) AND Text.GetChar (line, i) = ' ' THEN INC (i) END;
    WHILE i < Text.Length (line) DO
      c := Text.GetChar (line, i);
      IF c < '0' OR c > '9' THEN EXIT END;
      n := n * 10 + ORD (c) - ORD ('0');
      INC (i);
    END;
    RETURN n;
  END Number;

PROCEDURE Name (n: INTEGER): TEXT =
  VAR t: TEXT;
  BEGIN
    IF names.get (n, t) THEN RETURN t END;
    RETURN "?";
  END Name;

PROCEDURE Report (u: TEXT;  uses: BOOLEAN) =
  BEGIN
    IF uses THEN
      IO.Put (u & " records Word.And's version stamp\n");
    ELSE
      IO.Put (u & " does NOT record Word.And's version stamp\n");
    END;
  END Report;

VAR rd: Rd.T;  line, s: TEXT;  c, d: CHAR;  i, k, intf, item: INTEGER;
BEGIN
  TRY
    rd := FileRd.Open ("pgm.mx");
    WHILE NOT Rd.EOF (rd) DO
      line := Rd.GetLine (rd);
      IF Text.Length (line) > 1 THEN
        c := Text.GetChar (line, 0);
        d := Text.GetChar (line, 1);
        i := 1;
        IF c = 'N' THEN       (* Nk name *)
          k := Number (line, i);
          EVAL names.put (k, Text.Sub (line, i + 1));
        ELSIF c = 'V' THEN    (* Vk intf name stamp *)
          k := Number (line, i);
          intf := Number (line, i);
          item := Number (line, i);
          EVAL stamps.put (k, Name (intf) & "." & Name (item));
        ELSIF (c = 'I' OR c = 'M') AND '0' <= d AND d <= '9' THEN
          (* a unit: Mk ... for module k *)
          unit := "";
          IF c = 'M' THEN unit := Name (Number (line, i)) END;
        ELSIF c = 'i' THEN    (* ik: imports and uses stamp k *)
          IF stamps.get (Number (line, i), s) AND Text.Equal (s, "Word.And")
            THEN
            IF    Text.Equal (unit, "A") THEN usesA := TRUE
            ELSIF Text.Equal (unit, "B") THEN usesB := TRUE
            END;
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
