(* The library unit of the mixed-back-end link test (run-mixed.sh): the
   values that cross between units built by different back ends. *)

INTERFACE Mix;

TYPE
  R = RECORD a: INTEGER;  b: LONGREAL;  c: ARRAY [0 .. 2] OF CHAR END;
  A = ARRAY [0 .. 4] OF INTEGER;
  Elt = [0 .. 199];
  S = SET OF Elt;
  F = PROCEDURE (r: R): R RAISES {Boom};
  T <: Public;
  Public = OBJECT
    n: INTEGER;
  METHODS
    get (r: R): R;
    sum (a: A): INTEGER;
  END;

EXCEPTION Boom (INTEGER);

PROCEDURE MkR (a: INTEGER;  b: LONGREAL): R;
PROCEDURE AddR (x, y: R): R;
PROCEDURE Rev (a: A): A;
PROCEDURE Union (s, t: S): S;
PROCEDURE Ext (x: EXTENDED;  r: R): EXTENDED;
PROCEDURE NewT (n: INTEGER): T;
PROCEDURE CallGet (t: Public;  r: R): R;     (* t.get (r), twice over *)
PROCEDURE Check (r: R): R RAISES {Boom};     (* raises if r.a < 0 *)
PROCEDURE Through (f: F;  r: R): R RAISES {Boom};
PROCEDURE Nested (k: INTEGER;  r: R): R RAISES {Boom};  (* passes a nested procedure *)
PROCEDURE Twice (f: F;  r: R): R RAISES {Boom};

END Mix.
