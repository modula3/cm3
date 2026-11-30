(* Small differences between the MSIR walk and the CG walk (B81, B82):
   the order in which FOR evaluates FROM, TO and BY; a FOR whose step is
   zero; an assignment between overlapping parts of one open array;
   procedures nested more than 16 deep; an empty packed array as an
   argument. *)

MODULE Main;
IMPORT IO, Fmt;

TYPE B4 = BITS 4 FOR [0..15];

VAR trace := "";

PROCEDURE T (name: TEXT;  v: INTEGER): INTEGER =
  BEGIN trace := trace & name;  RETURN v END T;

PROCEDURE ForOrder () =
  VAR n := 0;
  BEGIN
    trace := "";
    FOR i := T ("from ", 1) TO T ("to ", 7) BY T ("by ", 2) DO INC (n) END;
    IO.Put ("FOR evaluates " & trace & "and runs " & Fmt.Int (n) & " times\n");
    trace := "";
    FOR i := T ("from ", 9) TO T ("to ", 1) BY T ("by ", -4) DO INC (n) END;
    IO.Put ("FOR evaluates " & trace & "and has run " & Fmt.Int (n) & " times\n");
  END ForOrder;

PROCEDURE ZeroStep () =
  VAR n := 0;
  BEGIN
    FOR i := 1 TO 10 BY 0 DO INC (n);  IF n = 4 THEN EXIT END END;
    FOR i := 5 TO 1 BY 0 DO INC (n, 100) END;
    IO.Put ("step 0: " & Fmt.Int (n) & "\n");
  END ZeroStep;

PROCEDURE Overlap () =
  VAR a := NEW (REF ARRAY OF INTEGER, 4000);  ok := TRUE;
  BEGIN
    FOR i := 0 TO LAST (a^) DO a[i] := i END;
    SUBARRAY (a^, 0, 3999) := SUBARRAY (a^, 1, 3999);       (* down by one *)
    FOR i := 0 TO 3998 DO ok := ok AND a[i] = i + 1 END;
    SUBARRAY (a^, 100, 3900) := SUBARRAY (a^, 0, 3900);     (* up by 100 *)
    FOR i := 100 TO 3999 DO ok := ok AND a[i] = i - 99 END;
    IO.Put ("overlapping copies: " & Fmt.Bool (ok) & "\n");
  END Overlap;

PROCEDURE Deep (): INTEGER =
  VAR x := 1;
  PROCEDURE P1 (): INTEGER =
   PROCEDURE P2 (): INTEGER =
    PROCEDURE P3 (): INTEGER =
     PROCEDURE P4 (): INTEGER =
      PROCEDURE P5 (): INTEGER =
       PROCEDURE P6 (): INTEGER =
        PROCEDURE P7 (): INTEGER =
         PROCEDURE P8 (): INTEGER =
          PROCEDURE P9 (): INTEGER =
           PROCEDURE P10 (): INTEGER =
            PROCEDURE P11 (): INTEGER =
             PROCEDURE P12 (): INTEGER =
              PROCEDURE P13 (): INTEGER =
               PROCEDURE P14 (): INTEGER =
                PROCEDURE P15 (): INTEGER =
                 PROCEDURE P16 (): INTEGER =
                  PROCEDURE P17 (): INTEGER =
                   PROCEDURE P18 (): INTEGER =
                    PROCEDURE P19 (): INTEGER =
                     PROCEDURE P20 (): INTEGER =
                       BEGIN INC (x, 20);  RETURN x END P20;
                     BEGIN INC (x);  RETURN P20 () END P19;
                    BEGIN INC (x);  RETURN P19 () END P18;
                   BEGIN INC (x);  RETURN P18 () END P17;
                  BEGIN INC (x);  RETURN P17 () END P16;
                 BEGIN INC (x);  RETURN P16 () END P15;
                BEGIN INC (x);  RETURN P15 () END P14;
               BEGIN INC (x);  RETURN P14 () END P13;
              BEGIN INC (x);  RETURN P13 () END P12;
             BEGIN INC (x);  RETURN P12 () END P11;
            BEGIN INC (x);  RETURN P11 () END P10;
           BEGIN INC (x);  RETURN P10 () END P9;
          BEGIN INC (x);  RETURN P9 () END P8;
         BEGIN INC (x);  RETURN P8 () END P7;
        BEGIN INC (x);  RETURN P7 () END P6;
       BEGIN INC (x);  RETURN P6 () END P5;
      BEGIN INC (x);  RETURN P5 () END P4;
     BEGIN INC (x);  RETURN P4 () END P3;
    BEGIN INC (x);  RETURN P3 () END P2;
   BEGIN INC (x);  RETURN P2 () END P1;
  BEGIN
    RETURN P1 ();
  END Deep;

PROCEDURE Count (READONLY a: ARRAY OF B4): INTEGER =
  BEGIN IO.Put ("called with " & Fmt.Int (NUMBER (a)) & " elements\n");  RETURN NUMBER (a) END Count;

BEGIN
  ForOrder ();
  ZeroStep ();
  Overlap ();
  IO.Put ("20 deep: " & Fmt.Int (Deep ()) & "\n");
  EVAL Count (ARRAY OF B4 {});
  EVAL Count (ARRAY OF B4 {1, 2, 3});
END Main.
