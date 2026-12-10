(* A procedure type, or a procedure that is not EXTERNAL, written with a
   calling-convention pragma (<*C*>, <*__cdecl*>, <*WINAPI*>,
   <*CALLBACK*>, ...), with a record as a VALUE parameter or as its
   result.  Such a type is for C functions called through a procedure
   variable, and such a procedure is called from C, a callback.  C passes
   and returns the record by value; a call through a procedure value and
   the body of a Modula-3 procedure pass it by address and return it
   through a hidden pointer, as Modula-3 does (#1655).  Each is an error.
   The same types with no record by value, with a fixed array or a set by
   value (which C takes by address too), or with no pragma, are not. *)

MODULE Main;

TYPE
  P4 = RECORD x, y: INTEGER END;
  A4 = ARRAY [0..3] OF INTEGER;
  S2 = SET OF [0..127];

  CB1 = <*C*> PROCEDURE (p: P4): INTEGER;
  CB2 = <*CALLBACK*> PROCEDURE (n: INTEGER): P4;
  CB3 = <*WINAPI*> PROCEDURE (a: A4);
  CB4 = <*__cdecl*> PROCEDURE (s: S2);
  CB5 = <*APIENTRY*> PROCEDURE (n: INTEGER; VAR p: P4; READONLY q: P4): INTEGER;
  CB6 = <*C*> PROCEDURE (n: INTEGER): INTEGER;
  CB7 = PROCEDURE (p: P4): P4;
  CB8 = <*C*> PROCEDURE (n: INTEGER; VAR p: P4): INTEGER;
  CB9 = <*WINAPI*> PROCEDURE (a: A4; s: S2; p: P4);

VAR
  v1: CB1;
  v2: <*C*> PROCEDURE (n: INTEGER; p: P4);

<*CALLBACK*> PROCEDURE Cb (p: P4): INTEGER =
  BEGIN
    RETURN p.x;
  END Cb;

<*CALLBACK*> PROCEDURE CbA (a: A4; s: S2): INTEGER =
  BEGIN
    IF 3 IN s THEN RETURN a[0] ELSE RETURN a[1] END;
  END CbA;

<*C*> PROCEDURE Ok (n: INTEGER; VAR p: P4): INTEGER =
  BEGIN
    RETURN n + p.x;
  END Ok;

PROCEDURE M3 (p: P4): P4 =
  BEGIN
    RETURN p;
  END M3;

VAR
  v5: CB5;
  v6: CB6;
  v7: CB7 := M3;
  v8: CB8 := Ok;
  v3: CB3;
  v4: CB4;
  v9: CB9;
BEGIN
  EVAL v1;  EVAL v2;  EVAL v3;  EVAL v4;  EVAL v5;  EVAL v6;  EVAL v7;
  EVAL v8;  EVAL v9;
  EVAL Cb (P4 {1, 2});
  EVAL CbA (A4 {1, 2, 3, 4}, S2 {3});
END Main.
