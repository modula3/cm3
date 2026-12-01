(* The constant -0.0 is negative zero, as -z is for a variable z that is
   0.0.

   The compiler folded the negation of a floating-point constant as zero
   less the constant, and 0.0 - 0.0 is 0.0.  And a variable or an array
   element whose initial value is -0.0 was left as the zero bits it
   started with, -0.0 being equal to 0.0. *)
MODULE Main;
IMPORT IO, Fmt;

CONST
  NZ  = -0.0d0;
  NZR = -0.0;
  NZX = -0.0x0;
  PZ  = -(-0.0d0);
  M   = -1.5d0;

TYPE
  R = RECORD x := -0.0d0;  y: REAL := -0.0 END;

VAR
  z := 0.0d0;
  r: R;
  g := -0.0d0;
  gr := -0.0;
  a := ARRAY [0 .. 2] OF LONGREAL {-0.0d0, 0.0d0, -0.0d0};
  rr := R {x := 0.0d0, y := -0.0};

PROCEDURE D (t: TEXT;  v: LONGREAL) =
  BEGIN
    IO.Put (t & " " & Fmt.LongReal (v) & "\n");
  END D;

PROCEDURE Def (v := -0.0d0): LONGREAL =
  BEGIN
    RETURN v;
  END Def;

PROCEDURE Local () =
  VAR l := -0.0d0;  la := ARRAY [0 .. 1] OF REAL {0.0, -0.0};
  BEGIN
    D ("local", l);  D ("local array", FLOAT (la[1], LONGREAL));
    D ("local array plus", FLOAT (la[0], LONGREAL));
  END Local;

BEGIN
  D ("variable", -z);
  D ("constant", NZ);
  D ("real constant", FLOAT (NZR, LONGREAL));
  D ("extended constant", FLOAT (NZX, LONGREAL));
  D ("negated twice", PZ);
  D ("literal", -0.0d0);
  D ("field default", r.x);
  D ("real field default", FLOAT (r.y, LONGREAL));
  D ("formal default", Def ());
  D ("global", g);
  D ("real global", FLOAT (gr, LONGREAL));
  D ("global array", a[0]);
  D ("global array plus", a[1]);
  D ("global array last", a[2]);
  D ("global record plus", rr.x);
  D ("global record", FLOAT (rr.y, LONGREAL));
  Local ();
  D ("other", M);
  IO.Put (Fmt.Bool (NZ = 0.0d0) & " " & Fmt.Bool (NZ = z) & " " & Fmt.Bool (g = z) & "\n");
END Main.
