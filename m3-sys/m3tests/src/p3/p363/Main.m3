(* Constant images.  A record laid out as bits (it has BITS fields) with a
   set wider than a word, as the element of a constant array; and a global
   of fixed array type whose initial value is an open array constant, which
   was given only a dope's space and so overlapped the next global. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  Big = SET OF [0 .. 199];
  Rec = RECORD
          big: Big;
          b3 : BITS 3 FOR [0 .. 7];
          b5 : BITS 5 FOR [0 .. 31];
        END;

CONST
  C     = Rec {big := Big {3, 64, 150 .. 152, 199}, b3 := 5, b5 := 17};
  F     = ARRAY [0 .. 1] OF Rec {C, C};
  Names = ARRAY OF TEXT {"one", "two", "three"};
  Small = ARRAY [0 .. 1] OF INTEGER {7, 8};

VAR
  g3: ARRAY [0 .. 1] OF Rec := F;
  g4: ARRAY [0 .. 2] OF TEXT := Names;
  g9 := Small;

PROCEDURE Members (READONLY r: Rec): INTEGER =
  VAR n := 0;
  BEGIN
    FOR k := 0 TO 199 DO IF k IN r.big THEN n := (n * 7 + k) MOD 100003 END END;
    RETURN n;
  END Members;

BEGIN
  IO.Put (Fmt.Int (Members (C)) & " " & Fmt.Int (Members (F[1])) & " "
          & Fmt.Int (Members (g3[0])) & " " & Fmt.Int (F[0].b3 + g3[1].b5) & "\n");
  FOR i := 0 TO LAST (g4) DO IO.Put (g4[i] & Names[i] & " ") END;
  IO.Put (Fmt.Int (Small[1] + g9[0]) & "\n");
END Main.
