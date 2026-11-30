(* An array constructor whose elements mix fixed and open arrays.  A fixed
   element gives the constructor's inner dimensions static lengths; an open
   element is then checked against them, and its elements copied in.  The
   front end copied the open array's dope vector instead of its elements. *)

MODULE Main;
IMPORT IO, Fmt, RuntimeError;
TYPE V = ARRAY OF INTEGER;  M = ARRAY OF V;  M3 = ARRAY OF M;
     F = ARRAY [0..2] OF INTEGER;  F4 = ARRAY [0..3] OF INTEGER;
     F2 = ARRAY [0..1] OF F;

PROCEDURE S (READONLY m: M): INTEGER =
  VAR t := 0;
  BEGIN
    FOR i := 0 TO LAST (m) DO
      FOR j := 0 TO LAST (m[i]) DO t := 10 * t + m[i][j] END;
    END;
    RETURN t;
  END S;

PROCEDURE S3 (READONLY m: M3): INTEGER =
  VAR t := 0;
  BEGIN
    FOR i := 0 TO LAST (m) DO t := 1000 * t + S (m[i]) MOD 1000 END;
    RETURN t;
  END S3;

VAR a := F {1, 2, 3};  b := F4 {1, 2, 3, 4};  r := NEW (REF V, 3);
    q := NEW (REF V, 4);  a2 := F2 {F {1, 2, 3}, F {4, 5, 6}};
    r2 := NEW (REF M, 2, 3);  rf := NEW (REF ARRAY OF F, 2);
    g: REF ARRAY OF REF V;

PROCEDURE Put (name: TEXT;  n: INTEGER) =
  BEGIN
    IO.Put (name & " = " & Fmt.Int (n) & "\n");
  END Put;

PROCEDURE Shape1 () = BEGIN Put ("{a, q^}", S (M {a, q^})) END Shape1;
PROCEDURE Shape2 () = BEGIN Put ("{q^, a}", S (M {q^, a})) END Shape2;
PROCEDURE Shape3 () = BEGIN Put ("{b, r^}", S (M {b, r^})) END Shape3;
PROCEDURE Shape4 () = BEGIN Put ("{r^, q^}", S (M {r^, q^})) END Shape4;

PROCEDURE Try (name: TEXT;  p: PROCEDURE ()) =
  BEGIN
    TRY
      p ();
    EXCEPT RuntimeError.E (e) =>
      IO.Put (name & ": " & RuntimeError.Tag (e) & "\n");
    END;
  END Try;

BEGIN
  r^ := F {4, 5, 6};  q^ := F4 {6, 7, 8, 9};
  r2[0] := F {7, 8, 9};  r2[1] := F {1, 3, 5};  rf^ := a2;
  g := NEW (REF ARRAY OF REF V, 2);  g[0] := r;  g[1] := NEW (REF V, 3);
  g[1]^ := F {9, 8, 7};
  Put ("{a, r^}", S (M {a, r^}));
  Put ("{r^, a}", S (M {r^, a}));
  Put ("{a, r^, a}", S (M {a, r^, a}));
  Put ("{r^, a, r^}", S (M {r^, a, r^}));
  Put ("{a, g[1]^, r^}", S (M {a, g[1]^, r^}));
  Put ("{a, V {7, 8, 9}}", S (M {a, V {7, 8, 9}}));
  Put ("{a, SUBARRAY (q^, 1, 3)}", S (M {a, SUBARRAY (q^, 1, 3)}));
  Put ("{SUBARRAY (b, 0, 3), r^}", S (M {SUBARRAY (b, 0, 3), r^}));
  Put ("{a2, r2^}", S3 (M3 {a2, r2^}));
  Put ("{r2^, a2}", S3 (M3 {r2^, a2}));
  Put ("{a2, rf^}", S3 (M3 {a2, rf^}));
  Put ("{M {a, r^}, r2^}", S3 (M3 {M {a, r^}, r2^}));
  Try ("{a, q^}", Shape1);
  Try ("{q^, a}", Shape2);
  Try ("{b, r^}", Shape3);
  Try ("{r^, q^}", Shape4);
END Main.
