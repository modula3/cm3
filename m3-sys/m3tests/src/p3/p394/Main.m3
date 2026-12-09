(* Open arrays of elements under a byte, of two and three open dimensions,
   from constructors and named constants.  Seen through a dope such
   elements lie side by side across all the open dimensions; a constructor
   or a constant is laid out with each row starting on a byte, so where a
   row does not fill its bytes the dope is given a copy with the rows side
   by side. *)
MODULE Main;
IMPORT IO;

TYPE
  N4   = BITS 4 FOR [0 .. 15];
  Row  = ARRAY [0 .. 2] OF N4;
  B1   = BITS 1 FOR BOOLEAN;
  N2   = BITS 2 FOR [0 .. 3];
  Row4 = ARRAY [0 .. 3] OF N4;

CONST
  C1 = ARRAY OF N4 {1, 2, 3};
  C2 = ARRAY OF ARRAY OF N4 {ARRAY OF N4 {1, 2, 3}, ARRAY OF N4 {4, 5, 6}};
  E2 = ARRAY OF ARRAY OF N4 {ARRAY OF N4 {1, 2, 3, 4}, ARRAY OF N4 {5, 6, 7, 8}};
  C3 = ARRAY OF ARRAY OF ARRAY OF N4 {
         ARRAY OF ARRAY OF N4 {ARRAY OF N4 {1, 2, 3}, ARRAY OF N4 {4, 5, 6}},
         ARRAY OF ARRAY OF N4 {ARRAY OF N4 {7, 8, 9}, ARRAY OF N4 {10, 11, 12}}};
  BB = ARRAY OF ARRAY OF B1 {ARRAY OF B1 {TRUE, FALSE, TRUE},
                             ARRAY OF B1 {TRUE, TRUE, FALSE},
                             ARRAY OF B1 {FALSE, FALSE, TRUE}};
  B1D = ARRAY OF B1 {TRUE, FALSE, TRUE, TRUE, FALSE};
  NN = ARRAY OF ARRAY OF N2 {ARRAY OF N2 {1, 2, 3}, ARRAY OF N2 {3, 0, 1}};

PROCEDURE P (t: TEXT;  i: INTEGER) =
  BEGIN
    IO.Put (t); IO.Put (" "); IO.PutInt (i); IO.Put ("\n");
  END P;

PROCEDURE V1 (a: ARRAY OF N4): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO s := s * 16 + a[i] END;
    RETURN s + 1000000 * NUMBER (a);
  END V1;

PROCEDURE R1 (READONLY a: ARRAY OF N4): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO s := s * 16 + a[i] END;
    RETURN s + 1000000 * NUMBER (a);
  END R1;

PROCEDURE V2 (a: ARRAY OF ARRAY OF N4): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO
      FOR j := 0 TO 2 DO s := s * 16 + a[i, j] END;
    END;
    RETURN s + 100000000 * NUMBER (a);
  END V2;

PROCEDURE R2 (READONLY a: ARRAY OF ARRAY OF N4): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO
      FOR j := 0 TO 2 DO s := s * 16 + a[i, j] END;
    END;
    RETURN s + 100000000 * NUMBER (a);
  END R2;

PROCEDURE S2 (READONLY a: ARRAY OF ARRAY OF N4;  n: INTEGER): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO FOR j := 0 TO n - 1 DO s := s * 16 + a[i, j] END END;
    RETURN s;
  END S2;

PROCEDURE S3 (a: ARRAY OF ARRAY OF ARRAY OF N4;  n, m: INTEGER): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO
      FOR j := 0 TO n - 1 DO
        FOR k := 0 TO m - 1 DO s := (s * 16 + a[i, j, k]) MOD 1000003 END;
      END;
    END;
    RETURN s + 10000000 * NUMBER (a);
  END S3;

PROCEDURE SB (READONLY a: ARRAY OF ARRAY OF B1): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO FOR j := 0 TO 2 DO s := s * 2 + ORD (a[i, j]) END END;
    RETURN s;
  END SB;

PROCEDURE S1 (READONLY a: ARRAY OF B1): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO s := s * 2 + ORD (a[i]) END;
    RETURN s;
  END S1;

PROCEDURE SN (READONLY a: ARRAY OF ARRAY OF N2): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO FOR j := 0 TO 2 DO s := s * 4 + a[i, j] END END;
    RETURN s;
  END SN;

PROCEDURE More () =
  VAR x := 5;  s := 0;  n := 3;
  BEGIN
    P ("even rows, named", S2 (E2, 4));
    P ("even rows, cons", S2 (ARRAY OF ARRAY OF N4 {ARRAY OF N4 {1, 2, 3, 4},
                                                    ARRAY OF N4 {x, 6, 7, 8}}, 4));
    P ("even rows, fixed rows", S2 (ARRAY OF Row4 {Row4 {1, 2, 3, 4},
                                                   Row4 {x, 6, 7, 8}}, 4));
    P ("three open, named", S3 (C3, 2, 3));
    P ("three open, cons", S3 (ARRAY OF ARRAY OF ARRAY OF N4 {
         ARRAY OF ARRAY OF N4 {ARRAY OF N4 {1, 2, 3}, ARRAY OF N4 {4, x, 6}},
         ARRAY OF ARRAY OF N4 {ARRAY OF N4 {7, 8, 9}, ARRAY OF N4 {10, 11, 12}}}, 2, 3));
    P ("bits, named", SB (BB));
    P ("bits, cons", SB (ARRAY OF ARRAY OF B1 {ARRAY OF B1 {TRUE, FALSE, TRUE},
                                               ARRAY OF B1 {x = 5, TRUE, FALSE},
                                               ARRAY OF B1 {FALSE, FALSE, TRUE}}));
    FOR i := 0 TO n - 1 DO FOR j := 0 TO n - 1 DO s := s * 2 + ORD (BB[i, j]) END END;
    P ("bits, subscripted", s);
    P ("bits, one row", S1 (B1D));
    P ("two bits, named", SN (NN));
    s := 0;
    FOR i := 0 TO n - 2 DO FOR j := 0 TO n - 1 DO s := s * 4 + NN[i, j] END END;
    P ("two bits, subscripted", s);
  END More;

PROCEDURE Fixed () =
  VAR f1 := Row {1, 2, 3};
  BEGIN
    P ("fixed V1", V1 (f1));  P ("fixed R1", R1 (f1));
  END Fixed;

PROCEDURE Cons () =
  BEGIN
    P ("cons V1", V1 (ARRAY OF N4 {1, 2, 3}));
    P ("cons R1", R1 (ARRAY OF N4 {1, 2, 3}));
  END Cons;

PROCEDURE Cons2V () =
  BEGIN
    P ("cons V2", V2 (ARRAY OF ARRAY OF N4 {ARRAY OF N4 {1, 2, 3}, ARRAY OF N4 {4, 5, 6}}));
  END Cons2V;

PROCEDURE Cons2R () =
  BEGIN
    P ("cons R2", R2 (ARRAY OF ARRAY OF N4 {ARRAY OF N4 {1, 2, 3}, ARRAY OF N4 {4, 5, 6}}));
  END Cons2R;

PROCEDURE Named () =
  BEGIN
    P ("named V1", V1 (C1));  P ("named R1", R1 (C1));
  END Named;

PROCEDURE Named2V () =
  BEGIN
    P ("named V2", V2 (C2));
  END Named2V;

PROCEDURE Named2R () =
  BEGIN
    P ("named R2", R2 (C2));
  END Named2R;

PROCEDURE Heap () =
  VAR h1 := NEW (REF ARRAY OF N4, 3);  h2 := NEW (REF ARRAY OF ARRAY OF N4, 2, 3);
  BEGIN
    h1^ := Row {1, 2, 3};
    FOR i := 0 TO 1 DO FOR j := 0 TO 2 DO h2[i, j] := 3 * i + j + 1 END END;
    P ("heap V1", V1 (h1^));  P ("heap R1", R1 (h1^));
    P ("heap V2", V2 (h2^));  P ("heap R2", R2 (h2^));
  END Heap;

BEGIN
  Fixed ();
  Cons ();
  Cons2V ();
  Cons2R ();
  Named ();
  Named2V ();
  Named2R ();
  Heap ();
  More ();
END Main.
