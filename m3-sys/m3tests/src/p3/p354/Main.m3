(* Run-time checks that an assignment makes and that the other places a
   value is stored must make too: the elements of array constructors, the
   fields of record constructors and of NEW, the bounds of a range in a set
   constructor.  And a CASE or TYPECASE with no ELSE and no case for the
   value.  The MSIR lowering made none of these (B79). *)

MODULE Main;
IMPORT IO, Fmt, RuntimeError;

TYPE
  S = [0..9];
  Color = {Red, Green, Blue};
  Warm = [Color.Red .. Color.Green];
  A = ARRAY [0..2] OF S;
  B4 = BITS 4 FOR [0..9];
  PA = ARRAY [0..3] OF B4;
  R = RECORD a: S;  w: Warm;  ri: REF INTEGER;  p: PROCEDURE () END;
  RefR = REF R;
  O = OBJECT a: S;  ri: REF INTEGER;  p: PROCEDURE () END;
  Row = ARRAY [0..2] OF INTEGER;
  Rows = ARRAY [0..1] OF Row;
  Rows4 = ARRAY [0..3] OF Row;
  Set = SET OF [10..20];
  BigSet = SET OF [0..199];

VAR
  n := 300;  c := Color.Blue;  any: REFANY := NEW (REF CHAR);
  calls := 0;  lo := 5;  hi := 250;
  open3 := NEW (REF ARRAY OF INTEGER, 3);
  open4 := NEW (REF ARRAY OF INTEGER, 4);

PROCEDURE Top () = BEGIN END Top;

PROCEDURE MkRow (): Row =
  BEGIN INC (calls);  RETURN Row {calls, calls, calls} END MkRow;

PROCEDURE Next (): S = BEGIN INC (calls);  RETURN calls END Next;

(* --- array constructors --- *)

PROCEDURE ArrayRange () = VAR a := A {1, n, 3}; BEGIN EVAL a END ArrayRange;
PROCEDURE PackedRange () = VAR a := PA {1, 2, n, 4}; BEGIN EVAL a END PackedRange;
PROCEDURE ArrayNarrow () =
  VAR a := ARRAY [0..1] OF REF INTEGER {NEW (REF INTEGER), any};
  BEGIN EVAL a END ArrayNarrow;
PROCEDURE ArrayEnum () =
  VAR a := ARRAY [0..1] OF Warm {Color.Red, c}; BEGIN EVAL a END ArrayEnum;

PROCEDURE DotsOnce () =
  VAR a: Rows4;  s: ARRAY [0..5] OF S;  b: ARRAY [0..7] OF B4;
  BEGIN
    calls := 0;  a := Rows4 {MkRow (), ..};
    IO.Put ("rows: " & Fmt.Int (calls) & " call, last row "
            & Fmt.Int (a[3][2]) & "\n");
    calls := 0;  s := ARRAY [0..5] OF S {Next (), ..};
    IO.Put ("scalars: " & Fmt.Int (calls) & " call, last " & Fmt.Int (s[5]) & "\n");
    calls := 0;  b := ARRAY [0..7] OF B4 {Next (), ..};
    IO.Put ("packed: " & Fmt.Int (calls) & " call, last " & Fmt.Int (b[7]) & "\n");
  END DotsOnce;

PROCEDURE OpenElement () =
  VAR a := Rows {Row {1, 2, 3}, open3^};
  BEGIN
    IO.Put ("open element: " & Fmt.Int (a[1][0]) & Fmt.Int (a[1][1])
            & Fmt.Int (a[1][2]) & "\n");
  END OpenElement;
PROCEDURE OpenElementShape () =
  VAR a := Rows {Row {1, 2, 3}, open4^}; BEGIN EVAL a END OpenElementShape;

(* --- record constructors and NEW --- *)

PROCEDURE RecordRange () = VAR r := R {n, Color.Red, NIL, NIL}; BEGIN EVAL r END RecordRange;
PROCEDURE RecordEnum () = VAR r := R {1, c, NIL, NIL}; BEGIN EVAL r END RecordEnum;
PROCEDURE RecordNarrow () = VAR r := R {1, Color.Red, any, NIL}; BEGIN EVAL r END RecordNarrow;
PROCEDURE NewRange () = VAR r := NEW (RefR, a := n); BEGIN EVAL r END NewRange;
PROCEDURE NewNarrow () = VAR r := NEW (RefR, ri := any); BEGIN EVAL r END NewNarrow;
PROCEDURE NewObjRange () = VAR o := NEW (O, a := n); BEGIN EVAL o END NewObjRange;
PROCEDURE NewObjNarrow () = VAR o := NEW (O, ri := any); BEGIN EVAL o END NewObjNarrow;

(* --- a nested procedure where only a top-level one may go --- *)

PROCEDURE Nested () =
  VAR k := 0;
  PROCEDURE In () = BEGIN INC (k) END In;
  PROCEDURE Use (p: PROCEDURE ();  how: INTEGER) =
    VAR r: R;  g: PROCEDURE ();
    BEGIN
      CASE how OF
      | 0 => g := p;
      | 1 => r := R {1, Color.Red, NIL, p};
      | 2 => EVAL NEW (O, p := p);
      | 3 => EVAL ARRAY [0..1] OF PROCEDURE () {p, p};
      ELSE   EVAL NEW (RefR, p := p);
      END;
      EVAL g;  EVAL r;
    END Use;
  PROCEDURE One (how: INTEGER;  p: PROCEDURE ();  name: TEXT) =
    BEGIN
      TRY
        Use (p, how);
        IO.Put (name & Fmt.Int (how) & ": no error\n");
      EXCEPT RuntimeError.E (e) =>
        IO.Put (name & Fmt.Int (how) & ": " & RuntimeError.Tag (e) & "\n");
      END;
    END One;
  BEGIN
    FOR how := 0 TO 4 DO One (how, Top, "top-level ") END;
    FOR how := 0 TO 4 DO One (how, In, "nested ") END;
  END Nested;

(* --- set constructors --- *)

PROCEDURE SetRangeHi () = VAR s := Set {12 .. n}; BEGIN EVAL s END SetRangeHi;
PROCEDURE SetRangeLo () = VAR s := Set {lo .. 12}; BEGIN EVAL s END SetRangeLo;
PROCEDURE SetRangeEmpty () = VAR s := Set {n .. 12}; BEGIN EVAL s END SetRangeEmpty;
PROCEDURE BigSetRange () = VAR s := BigSet {2 .. hi}; BEGIN EVAL s END BigSetRange;
PROCEDURE SetOk () =
  VAR s := Set {lo + 6 .. 14};  b := BigSet {lo .. hi - 100};
  BEGIN
    IO.Put ("sets: " & Fmt.Bool (11 IN s) & Fmt.Bool (10 IN s)
            & Fmt.Bool (150 IN b) & Fmt.Bool (151 IN b) & "\n");
  END SetOk;

(* --- CASE and TYPECASE --- *)

PROCEDURE Case () =
  BEGIN
    CASE n OF 1 => IO.Put ("one\n") | 2 .. 5 => IO.Put ("few\n") END;
    IO.Put ("after CASE\n");
  END Case;
PROCEDURE CaseOk () =
  BEGIN CASE lo OF 1 => IO.Put ("one\n") | 2 .. 5 => IO.Put ("few\n") END END CaseOk;
PROCEDURE Typecase () =
  BEGIN
    TYPECASE any OF REF INTEGER => IO.Put ("int\n") END;
    IO.Put ("after TYPECASE\n");
  END Typecase;
PROCEDURE TypecaseOk () =
  BEGIN TYPECASE any OF REF CHAR => IO.Put ("char\n") END END TypecaseOk;

PROCEDURE Try (name: TEXT;  p: PROCEDURE ()) =
  BEGIN
    TRY
      p ();
      IO.Put (name & ": no error\n");
    EXCEPT RuntimeError.E (e) =>
      IO.Put (name & ": " & RuntimeError.Tag (e) & "\n");
    END;
  END Try;

BEGIN
  open3^ := Row {7, 8, 9};
  Try ("ArrayRange", ArrayRange);
  Try ("PackedRange", PackedRange);
  Try ("ArrayNarrow", ArrayNarrow);
  Try ("ArrayEnum", ArrayEnum);
  Try ("DotsOnce", DotsOnce);
  Try ("OpenElement", OpenElement);
  Try ("OpenElementShape", OpenElementShape);
  Try ("RecordRange", RecordRange);
  Try ("RecordEnum", RecordEnum);
  Try ("RecordNarrow", RecordNarrow);
  Try ("NewRange", NewRange);
  Try ("NewNarrow", NewNarrow);
  Try ("NewObjRange", NewObjRange);
  Try ("NewObjNarrow", NewObjNarrow);
  Nested ();
  Try ("SetOk", SetOk);
  Try ("SetRangeHi", SetRangeHi);
  Try ("SetRangeLo", SetRangeLo);
  Try ("SetRangeEmpty", SetRangeEmpty);
  Try ("BigSetRange", BigSetRange);
  Try ("CaseOk", CaseOk);
  Try ("Case", Case);
  Try ("TypecaseOk", TypecaseOk);
  Try ("Typecase", Typecase);
END Main.
