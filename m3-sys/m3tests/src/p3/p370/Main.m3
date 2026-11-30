(* Subscripts of an array constructor of an open array type.  The
   constructor is subscripted as an open array, through its dope; it was
   represented as a fixed array with none, and the subscript read its first
   elements as one. *)
MODULE Main;
IMPORT IO, Fmt, RuntimeError;

TYPE
  OA = ARRAY OF INTEGER;
  O2 = ARRAY OF ARRAY OF INTEGER;

CONST
  KO = OA {1, 2, 3, 4, 5};
  K2 = O2 {OA {1, 2, 3}, OA {4, 5, 6}};

VAR x := 5;  n := 2;

PROCEDURE I (s: TEXT;  v: INTEGER) =
  BEGIN
    IO.Put (s & " = " & Fmt.Int (v) & "\n");
  END I;

PROCEDURE Sum (READONLY a: OA): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO INC (s, a[i]) END;
    RETURN 100 * NUMBER (a) + s;
  END Sum;

PROCEDURE Val (a: OA): INTEGER =
  BEGIN
    RETURN Sum (a);
  END Val;

PROCEDURE Elt (k: INTEGER): INTEGER =
  BEGIN
    RETURN OA {x, 1, 3}[k];
  END Elt;

PROCEDURE Fault (k: INTEGER): INTEGER =
  (* The fault is raised in a procedure called from the TRY, where every
     back end delivers it as RuntimeError.E. *)
  BEGIN
    TRY
      RETURN Elt (k);
    EXCEPT RuntimeError.E =>
      RETURN -1;
    END;
  END Fault;

BEGIN
  I ("element", OA {x, 1, 3}[n]);
  I ("first element", OA {x, 1, 3}[0]);
  I ("constant constructor", OA {7, 8, 9}[n]);
  I ("2d element", O2 {OA {x, 1, 3}, OA {2, x, 4}}[1, 2]);
  I ("2d element, two subscripts", O2 {OA {x, 1, 3}, OA {2, x, 4}}[n - 2][n - 1]);
  I ("row number", NUMBER (O2 {OA {x, 1, 3}, OA {2, x, 4}}[1]));
  I ("row last", LAST (O2 {OA {x, 1, 3}, OA {2, x, 4}}[0]));
  I ("row actual", Sum (O2 {OA {x, 1, 3}, OA {2, x, 4}}[1]));
  I ("row by value", Val (O2 {OA {x, 1, 3}, OA {2, x, 4}}[0]));
  WITH w = O2 {OA {x, 1, 3}, OA {2, x, 4}}[1] DO
    I ("row alias", Sum (w) + w[2]);
  END;
  I ("named constants", KO[n] + K2[1, n] + Sum (K2[n - 1]));
  I ("in range", Fault (n));
  I ("out of range", Fault (n + 1));
  I ("negative", Fault (n - 3));
END Main.
