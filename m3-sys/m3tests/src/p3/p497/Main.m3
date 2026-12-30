MODULE Main;
(* A variable's declaration is recursive only if its type is (2.4.8).  So a
   constant or a type that depends on the variable's type may appear in the
   variable's initial value, whichever of the two is declared first
   (issue 45). *)

IMPORT RTIO;

(* the constant or type first *)
CONST
  Size = BYTESIZE (x);
VAR
  x := RECORD f: INTEGER END {Size};

TYPE
  T = ARRAY [0 .. BYTESIZE (n) DIV BYTESIZE (n)] OF CHAR;
VAR
  n := RECORD i: INTEGER END {2 * BYTESIZE (T)};

(* the variable first *)
VAR
  y := RECORD f: INTEGER END {SizeY};
CONST
  SizeY = BYTESIZE (y);

PROCEDURE Local () =
  CONST
    Bits = BITSIZE (v);
  VAR
    v := ARRAY [0 .. 1] OF [0 .. 255] {Bits, Bits - 1};
    w: INTEGER := BYTESIZE (w);
  BEGIN
    Check ("v[0]", v[0], BITSIZE (v));
    Check ("v[1]", v[1], BITSIZE (v) - 1);
    Check ("w", w, BYTESIZE (INTEGER));
  END Local;

PROCEDURE Check (name: TEXT;  got, want: INTEGER) =
  BEGIN
    RTIO.PutText (name);
    IF got = want
      THEN RTIO.PutText (" ok\n");
      ELSE RTIO.PutText (" = ");  RTIO.PutInt (got);
           RTIO.PutText (", not ");  RTIO.PutInt (want);  RTIO.PutText ("\n");
    END;
    RTIO.Flush ();
  END Check;

BEGIN
  Check ("x", x.f, BYTESIZE (INTEGER));
  Check ("y", y.f, BYTESIZE (INTEGER));
  Check ("n", n.i, 4);
  Local ();
END Main.
