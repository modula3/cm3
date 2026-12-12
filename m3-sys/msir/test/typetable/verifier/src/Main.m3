MODULE Main;
(* MSIRVerifier's type-table checks on a field.addr of the object-data
   kind, as the front end builds it for a field of an object type below an
   opaque supertype (Opq.T): a module with one such field.addr, its type
   table right or wrong in one way at a time.  Each case says whether the
   verifier must find an error, and a phrase the error must hold. *)
IMPORT MSIR, MSIRVerifier, IO, Fmt, Text, Process;

CONST OpqUid = 16_10000001;  UUid = 16_20000002;

TYPE Case = RECORD
  name: TEXT;
  in := MSIR.FieldIn.ObjectData;
  off := 0;  index := 0;  field := "x";
  dataOffset := -1;       (* U's, as the table says *)
  indexed := TRUE;        (* U in the table *)
  yAt := 64;              (* y's offset, from U's data *)
  want: TEXT := NIL;      (* NIL: no error *)
END;

PROCEDURE Build (READONLY c: Case): MSIR.Module =
  VAR m := MSIR.NewModule ("VT");
      opq := MSIR.TObject ("Opq.T", NIL, ARRAY OF MSIR.Field {});
      base := MAX (c.dataOffset, 0);
      u := MSIR.TObject ("Main.U", opq, ARRAY OF MSIR.Field {
             MSIR.Field {name := "x", type := MSIR.TI (64),
                         offset := base, bitSize := 64},
             MSIR.Field {name := "y", type := MSIR.TW (8),
                         offset := base + c.yAt, bitSize := 8}});
      p := MSIR.NewProc ("VT__F", ARRAY OF MSIR.Param {
             MSIR.Param {name := "o", type := MSIR.TPtr (MSIR.TVoid ()),
                         mode := MSIR.ParamMode.ByValue}}, MSIR.TVoid ());
      b := MSIR.NewBlock ("entry", ARRAY OF MSIR.BlockParam {});
  BEGIN
    MSIR.SetTypeUID (opq, OpqUid);
    MSIR.SetTypeUID (u, UUid);
    MSIR.SetObjectDataOffset (u, c.dataOffset);
    MSIR.ModuleAddType (m, opq);
    IF c.indexed THEN MSIR.ModuleAddType (m, u) END;
    MSIR.ModuleAddProc (m, p);
    MSIR.ProcAddBlock (p, b);
    EVAL MSIR.BuildFieldAddr (b, "", MSIR.ProcParam (p, 0), c.off, c.in,
                              UUid, c.index, c.field, MSIR.TI (64));
    MSIR.BuildRet (b, NIL);
    RETURN m;
  END Build;

VAR failed := 0;

PROCEDURE Run (READONLY c: Case) =
  VAR errs := MSIRVerifier.VerifyModule (Build (c));  hit := FALSE;
      first := "";  n := 0;
  BEGIN
    IF errs # NIL THEN n := NUMBER (errs^) END;
    IF n > 0 THEN first := errs[0] END;
    IF c.want = NIL THEN
      hit := n = 0;
    ELSE
      FOR i := 0 TO n - 1 DO
        IF Contains (errs[i], c.want) THEN hit := TRUE END;
      END;
    END;
    IF hit THEN IO.Put ("ok   ") ELSE IO.Put ("FAIL "); INC (failed) END;
    IO.Put (c.name & ": " & Fmt.Int (n) & " error(s)");
    IF n > 0 THEN IO.Put (": " & first) END;
    IO.Put ("\n");
  END Run;

PROCEDURE Contains (s, sub: TEXT): BOOLEAN =
  BEGIN
    FOR i := 0 TO Text.Length (s) - Text.Length (sub) DO
      IF Text.Equal (Text.Sub (s, i, Text.Length (sub)), sub) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END Contains;

BEGIN
  Run (Case {name := "objdata x"});
  Run (Case {name := "objdata y", off := 8, index := 1, field := "y"});
  Run (Case {name := "objdata, data offset known", dataOffset := 128,
             off := 8, index := 1, field := "y"});
  Run (Case {name := "wrong offset", off := 8,
             want := "at bit 64, the table's at 0"});
  Run (Case {name := "wrong name", field := "z",
             want := "named z, the table's is x"});
  Run (Case {name := "no such field", index := 2, field := "w",
             want := "no such field"});
  Run (Case {name := "not in the table", indexed := FALSE,
             want := "not in the type table"});
  Run (Case {name := "object kind, data offset unknown",
             in := MSIR.FieldIn.Object,
             want := "known only at run time"});
  Run (Case {name := "record kind, object type", in := MSIR.FieldIn.Record,
             want := "wrong kind"});
  Run (Case {name := "fields overlap", yAt := 32, off := 4, index := 1,
             field := "y", want := "overlap"});
  IF failed = 0
    THEN IO.Put ("All type-table verifier checks passed.\n");
    ELSE IO.Put (Fmt.Int (failed) & " FAILED\n");  Process.Exit (1);
  END;
END Main.
