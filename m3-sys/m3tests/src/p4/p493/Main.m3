(* References to types of no size.  When the collector moves an object, it
   leaves the new address in the old one's first word.  An object of no size
   had no word there, and the address went over the header of the next object
   in the heap. *)

MODULE Main;
IMPORT IO, Fmt, RTCollector;

CONST
  Many = 2000;

TYPE
  Empty   = RECORD END;
  NoElts  = ARRAY [1 .. 0] OF INTEGER;
  Nested  = RECORD a: Empty; b: ARRAY [0 .. 3] OF NoElts END;

  (* Each object of no size has an ordinary one after it. *)
  Item = RECORD
    empty  : REF Empty;
    int    : REF INTEGER;
    noElts : REF NoElts;
    open   : REF ARRAY OF INTEGER;
    nested : REF Nested;
    list   : List;
  END;
  List = REF RECORD i: INTEGER;  next: List END;

VAR
  items : ARRAY [0 .. Many - 1] OF Item;
  bad   := 0;

PROCEDURE Check (ok: BOOLEAN;  what: TEXT;  i: INTEGER) =
  BEGIN
    IF NOT ok THEN
      INC (bad);
      IF bad <= 10 THEN IO.Put (what & " is wrong at " & Fmt.Int (i) & "\n") END;
    END;
  END Check;

PROCEDURE Fill () =
  VAR list: List := NIL;
  BEGIN
    FOR i := 0 TO LAST (items) DO
      WITH t = items [i] DO
        t.empty  := NEW (REF Empty);
        t.int    := NEW (REF INTEGER);  t.int^ := i;
        t.noElts := NEW (REF NoElts);
        t.open   := NEW (REF ARRAY OF INTEGER, 1 + i MOD 5);
        FOR j := 0 TO LAST (t.open^) DO t.open [j] := i + j END;
        t.nested := NEW (REF Nested);
        list     := NEW (List, i := i, next := list);
        t.list   := list;
      END;
    END;
  END Fill;

PROCEDURE CheckAll () =
  VAR r: REFANY;
  BEGIN
    FOR i := 0 TO LAST (items) DO
      WITH t = items [i] DO
        r := t.empty;   Check (ISTYPE (r, REF Empty), "REF Empty", i);
        r := t.noElts;  Check (ISTYPE (r, REF NoElts), "REF NoElts", i);
        r := t.nested;  Check (ISTYPE (r, REF Nested), "REF Nested", i);
        Check (t.int^ = i, "REF INTEGER", i);
        Check (NUMBER (t.open^) = 1 + i MOD 5, "NUMBER of an open array", i);
        FOR j := 0 TO LAST (t.open^) DO
          Check (t.open [j] = i + j, "an open array", i);
        END;
        Check (t.list.i = i, "a list", i);
        IF i > 0 THEN
          Check (t.list.next = items [i - 1].list, "a list's next", i);
          Check (t.empty # items [i - 1].empty, "a new REF Empty", i);
        END;
      END;
    END;
  END CheckAll;

BEGIN
  Check (NEW (UNTRACED REF Empty) # NIL, "NEW (UNTRACED REF Empty)", 0);
  FOR pass := 1 TO 3 DO
    Fill ();
    CheckAll ();
    FOR i := 1 TO 3 DO RTCollector.Collect ();  CheckAll () END;
  END;
  IF bad = 0 THEN IO.Put ("OK\n") ELSE IO.Put (Fmt.Int (bad) & " wrong\n") END;
END Main.
