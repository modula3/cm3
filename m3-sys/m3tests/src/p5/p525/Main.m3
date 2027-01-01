MODULE Main;

(* FINALLY and LOCK however their bodies end: at the end, by RETURN, by EXIT
   or by an exception that a caller handles.  On a target whose exception
   handling is ex_frame the FINALLY code is a procedure of its own, which the
   runtime calls for an exception, and a mutex is released by the runtime; so
   check what the code reads and writes of the procedures it is in, in which
   order nested ones run, and FINALLY code that itself raises, returns or
   exits. *)

IMPORT Test, Fmt, RTCollector, Text;

EXCEPTION E (INTEGER);  F;

TYPE
  Way = {End, Return, Exit, Raise};
  R = REF RECORD n: INTEGER;  next: R := NIL END;

VAR log := "";

PROCEDURE Log (t: TEXT) = BEGIN log := log & t END Log;

PROCEDURE Is (t: TEXT) =
  BEGIN
    Test.checkM (Text.Equal (log, t), log & " for " & t);  log := "";
  END Is;

PROCEDURE Leave (w: Way;  n: INTEGER) RAISES {E} =
  BEGIN
    IF w = Way.Raise THEN RAISE E (n) END;
  END Leave;

(* what a FINALLY reads and writes: locals of several sizes changed in the
   body, a VAR and a READONLY parameter, an open array, a traced reference
   that a collection may move *)
PROCEDURE One (w: Way;  VAR v: INTEGER;  READONLY a: ARRAY OF INTEGER;
               ch: CHAR): INTEGER RAISES {E} =
  VAR i := 1;  x := 1.5d0;  s := SET OF [0..99] {3};  r := NEW (R, n := 7);
      small: [0..255] := 9;
  BEGIN
    LOOP
      WITH elt = a[1] DO
        TRY
          i := 2;  x := x * 2.0d0;  s := s + SET OF [0..99] {70};  INC (small);
          r := NEW (R, n := 8, next := r);
          RTCollector.Collect ();
          Leave (w, 5);
          i := 3;
          IF w = Way.Return THEN RETURN i * 10 END;
          IF w = Way.Exit THEN EXIT END;
          i := 4;
        FINALLY
          RTCollector.Collect ();
          Test.checkL (x, 3.0d0);
          Test.check (3 IN s AND 70 IN s AND NOT 4 IN s);
          Test.checkI (small, 10);
          Test.checkI (r.n + r.next.n, 15);
          INC (v, i * 100 + elt + NUMBER (a) + r.n);
          Log (Fmt.Char (ch) & Fmt.Int (i));
          i := i + 50;
        END;
      END;
      RETURN i;
    END;
    RETURN i;
  END One;

PROCEDURE Ones () =
  VAR v := 0;  a := ARRAY [0..2] OF INTEGER {10, 20, 30};
  BEGIN
    TRY
      Test.checkI (One (Way.End, v, a, 'a'), 54);     Test.checkI (v, 431);  Is ("a4");
      Test.checkI (One (Way.Return, v, a, 'b'), 30);  Test.checkI (v, 762);  Is ("b3");
      Test.checkI (One (Way.Exit, v, a, 'c'), 53);    Test.checkI (v, 1093); Is ("c3");
      TRY
        EVAL One (Way.Raise, v, a, 'd');
        Test.check (FALSE);
      EXCEPT E (n) => Test.checkI (n, 5);
      END;
      Test.checkI (v, 1324);  Is ("d2");
    EXCEPT E => Test.check (FALSE);
    END;
  END Ones;

(* nested ones, in a body and in FINALLY code, in a nested procedure that
   shares its parent's variables *)
PROCEDURE Nest (w: Way): INTEGER RAISES {E} =
  VAR k := 0;

  PROCEDURE In () RAISES {E} =
    VAR j := 1;
    BEGIN
      FOR i := 1 TO 2 DO
        TRY
          TRY
            INC (k);
            IF i = 2 THEN Leave (w, k) END;
            IF w = Way.Return THEN RETURN END;
            IF w = Way.Exit THEN EXIT END;
          FINALLY
            INC (j);
            TRY
              Log ("<" & Fmt.Int (i));
            FINALLY
              Log (Fmt.Int (j) & ">");
              INC (k, 10);
            END;
          END;
        FINALLY
          INC (k, 100);
          Log ("." & Fmt.Int (k));
        END;
      END;
      Log ("!");
    END In;

  BEGIN
    TRY In ();
    FINALLY Log ("o");  INC (k, 1000);
    END;
    RETURN k;
  END Nest;

PROCEDURE Nests () =
  BEGIN
    TRY
      Test.checkI (Nest (Way.End), 1222);     Is ("<12>.111<23>.222!o");
      Test.checkI (Nest (Way.Return), 1111);  Is ("<12>.111o");
      Test.checkI (Nest (Way.Exit), 1111);    Is ("<12>.111!o");
      TRY
        EVAL Nest (Way.Raise);  Test.check (FALSE);
      EXCEPT E (n) => Test.checkI (n, 112);
      END;
      Is ("<12>.111<23>.222o");
    EXCEPT E => Test.check (FALSE);
    END;
  END Nests;

(* FINALLY code that raises, returns, exits, or handles *)
PROCEDURE Raises (w: Way) RAISES {E, F} =
  BEGIN
    TRY
      TRY Leave (w, 1);
      FINALLY Log ("r");  IF w # Way.End THEN RAISE F END;
      END;
    FINALLY Log ("s");
    END;
  END Raises;

PROCEDURE Returns (w: Way): INTEGER =
  <*FATAL E*>
  VAR n := 3;
  BEGIN
    TRY INC (n);  Leave (w, 1);
    FINALLY INC (n);  IF w = Way.Raise THEN RETURN n * 2 END;
    END;
    RETURN n;
  END Returns;

PROCEDURE Exits (w: Way): INTEGER =
  <*FATAL E*>
  VAR n := 3;
  BEGIN
    LOOP
      TRY INC (n);  Leave (w, 1);
      FINALLY INC (n);  IF w = Way.Raise THEN EXIT END;
      END;
      INC (n, 10);  EXIT;
    END;
    RETURN n;
  END Exits;

PROCEDURE Handles (w: Way) RAISES {E} =
  BEGIN
    TRY Leave (w, 1);
    FINALLY
      TRY
        TRY Leave (Way.Raise, 2);
        EXCEPT E (n) => Log ("h" & Fmt.Int (n));
        END;
      FINALLY Log ("i");
      END;
    END;
  END Handles;

PROCEDURE Codes () =
  BEGIN
    TRY
      Raises (Way.End);  Is ("rs");
      TRY Raises (Way.Raise);  Test.check (FALSE);
      EXCEPT F => Is ("rs");
      END;
      Test.checkI (Returns (Way.End), 5);  Test.checkI (Returns (Way.Raise), 10);
      Test.checkI (Exits (Way.End), 15);   Test.checkI (Exits (Way.Raise), 5);
      Handles (Way.End);  Is ("h2i");
      TRY Handles (Way.Raise);  Test.check (FALSE);
      EXCEPT E (n) => Test.checkI (n, 1);  Is ("h2i");
      END;
    EXCEPT E, F => Test.check (FALSE);
    END;
  END Codes;

(* each mutex is free afterwards: locking a mutex its own thread holds is a
   runtime error *)
VAR m1 := NEW (MUTEX);  m2 := NEW (MUTEX);  m3 := NEW (MUTEX);

PROCEDURE Lock (w: Way): INTEGER RAISES {E} =
  VAR m := m1;  n := 0;
  BEGIN
    LOOP
      LOCK m DO
        m := m3;   (* not the one to release *)
        TRY
          LOCK m2 DO
            RTCollector.Collect ();
            INC (n);
            Leave (w, 6);
            IF w = Way.Return THEN RETURN n END;
            IF w = Way.Exit THEN EXIT END;
          END;
        FINALLY
          LOCK m2 DO INC (n);  Log ("m") END;
        END;
      END;
      RETURN n + 10;
    END;
    RETURN n + 20;
  END Lock;

PROCEDURE Free () =
  BEGIN
    LOCK m1 DO LOCK m2 DO LOCK m3 DO Is ("m") END END END;
  END Free;

PROCEDURE Locks () =
  BEGIN
    TRY
      Test.checkI (Lock (Way.End), 12);     Free ();
      Test.checkI (Lock (Way.Return), 1);   Free ();
      Test.checkI (Lock (Way.Exit), 22);    Free ();
      TRY EVAL Lock (Way.Raise);  Test.check (FALSE);
      EXCEPT E (n) => Test.checkI (n, 6);
      END;
      Free ();
    EXCEPT E => Test.check (FALSE);
    END;
  END Locks;

(* bodies with no normal end *)
PROCEDURE Always (n: INTEGER) RAISES {E} =
  VAR k := n;
  BEGIN
    TRY INC (k);  RAISE E (k);
    FINALLY Log ("A" & Fmt.Int (k));
    END;
  END Always;

PROCEDURE AlwaysLock (m: MUTEX) RAISES {E} =
  BEGIN
    LOCK m DO RAISE E (3) END;
  END AlwaysLock;

PROCEDURE NoEnd () =
  BEGIN
    TRY Always (8);  Test.check (FALSE);
    EXCEPT E (n) => Test.checkI (n, 9);  Is ("A9");
    END;
    TRY AlwaysLock (m1);  Test.check (FALSE);
    EXCEPT E (n) => Test.checkI (n, 3);  Log ("m");  Free ();
    END;
  END NoEnd;

BEGIN
  NoEnd ();
  Ones ();
  Nests ();
  Codes ();
  Locks ();
  Test.done ();
END Main.
