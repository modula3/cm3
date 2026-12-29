(* FINALLY code that holds a TRY EXCEPT, on the normal path and for an
   exception: an exception raised and handled inside it, one propagating
   out of it (replacing the one that entered it), RETURN and EXIT out of
   it (from its own code and from inside its TRY EXCEPT, with and without
   an exception in flight, of an INTEGER, a record and a reference),
   nested FINALLYs, a FINALLY in a handler, a variable declared inside
   it, and its reads and writes of the enclosing procedure's variables
   and formals, a nested procedure's too.  On the SEH targets MSIRToC
   moves such FINALLY code into a procedure of its own (MSIROutline), as
   ARM64's MSVC refuses an __except inside a __finally (C2702); the
   language's meaning must not change.  ProcessWin32.Wait's FINALLY was
   the first. *)

MODULE Main;

IMPORT IO, Fmt, Text, Compiler;

EXCEPTION E (INTEGER);  F;  G;

TYPE
  R = RECORD a, b, c: INTEGER END;
  Ref = REF RECORD v: INTEGER END;

VAR
  trace := "";
  fails := 0;

PROCEDURE T (s: TEXT) =
  BEGIN
    trace := trace & s & " ";
  END T;

PROCEDURE Check (what, want: TEXT) =
  BEGIN
    IF Text.Equal (trace, want) THEN
      IO.Put ("ok " & what & "\n");
    ELSE
      INC (fails);
      IO.Put ("FAIL " & what & ": [" & trace & "], expected [" & want & "]\n");
    END;
    trace := "";
  END Check;

(* Trace s; F if it is empty (it is not: the handlers are not reached). *)
PROCEDURE Maybe (s: TEXT) RAISES {F} =
  BEGIN
    T (s);
    IF Text.Length (s) = 0 THEN RAISE F END;
  END Maybe;

PROCEDURE I (n: INTEGER): TEXT =
  BEGIN
    RETURN Fmt.Int (n);
  END I;

(* The normal path. *)
PROCEDURE Normal () =
  BEGIN
    TRY
      T ("body");
    FINALLY
      TRY T ("fin");  RAISE F EXCEPT F => T ("F") END;
      T ("end");
    END;
    T ("after");
  END Normal;

(* An exception passes through, handled after; another is raised and
   handled inside. *)
PROCEDURE Through () RAISES {E} =
  BEGIN
    TRY
      T ("body");  RAISE E (3);
    FINALLY
      TRY T ("fin");  RAISE F EXCEPT F => T ("F") END;
    END;
  END Through;

(* RETURN out of the FINALLY code, of the enclosing procedure's variable. *)
PROCEDURE Ret (x: INTEGER): INTEGER =
  VAR y := x * 2;
  BEGIN
    TRY
      T ("body");  INC (y);
    FINALLY
      TRY IF y > 100 THEN RAISE F END EXCEPT F => T ("big") END;
      T ("fin");
      RETURN y + 10;
    END;
  END Ret;

(* RETURN from a handler inside the FINALLY code: the exception that
   entered the FINALLY code is discarded. *)
PROCEDURE RetDiscard (): INTEGER RAISES {E} =
  BEGIN
    TRY
      T ("body");  RAISE E (7);
    FINALLY
      TRY RAISE F EXCEPT F => T ("F");  RETURN 42 END;
    END;
  END RetDiscard;

(* RETURN from the protected part of a TRY EXCEPT inside FINALLY code. *)
PROCEDURE RetInTry (n: INTEGER): INTEGER =
  BEGIN
    TRY
      T ("body");
    FINALLY
      TRY
        IF n > 0 THEN T ("ret");  RETURN n * 3 END;
        RAISE F;
      EXCEPT F => T ("F");
      END;
    END;
    RETURN -1;
  END RetInTry;

(* EXIT from a handler inside FINALLY code. *)
PROCEDURE Exit (): INTEGER =
  VAR n := 0;
  BEGIN
    LOOP
      TRY
        INC (n);  T ("b" & I (n));
      FINALLY
        TRY IF n = 3 THEN RAISE F END EXCEPT F => T ("exit");  EXIT END;
      END;
    END;
    RETURN n;
  END Exit;

(* EXIT from FINALLY code while an exception is in flight: the exception
   is discarded, and the EXIT leaves an enclosing TRY EXCEPT too. *)
PROCEDURE ExitDiscard (): INTEGER =
  VAR n := 0;
  BEGIN
    WHILE n < 10 DO
      TRY
        TRY
          INC (n);  IF n = 2 THEN RAISE E (n) END;
        FINALLY
          TRY IF n = 1 THEN RAISE F END EXCEPT F => T ("F" & I (n)) END;
          IF n = 2 THEN T ("exit" & I (n));  EXIT END;
        END;
      EXCEPT E => T ("E");
      END;
    END;
    RETURN n;
  END ExitDiscard;

(* An exception propagating out of FINALLY code, past a TRY EXCEPT that
   does not handle it. *)
PROCEDURE Propagate () RAISES {G} =
  BEGIN
    TRY
      T ("body");
    FINALLY
      TRY RAISE F EXCEPT F => T ("F") END;
      TRY Maybe ("fin");  RAISE G EXCEPT F => T ("not") END;
    END;
  END Propagate;

(* An exception raised in FINALLY code replaces the one that entered it. *)
PROCEDURE Replace () RAISES {E, G} =
  BEGIN
    TRY
      RAISE E (1);
    FINALLY
      TRY Maybe ("fin") EXCEPT F => T ("not") END;
      RAISE G;
    END;
  END Replace;

(* Nested FINALLYs: FINALLY code holding a TRY FINALLY whose FINALLY code
   holds a TRY EXCEPT, inside a TRY FINALLY whose FINALLY code holds one,
   all updating the procedure's variable. *)
PROCEDURE Nested (): INTEGER =
  VAR a := 1;
  BEGIN
    TRY
      TRY
        T ("body");  a := a * 10;
      FINALLY
        TRY
          TRY RAISE F EXCEPT F => T ("F");  INC (a) END;
        FINALLY
          T ("inner");
          TRY RAISE E (a) EXCEPT E (k) => T ("E" & I (k)) END;
        END;
        INC (a, 100);
      END;
    FINALLY
      TRY Maybe ("outer") EXCEPT F => T ("not") END;
      a := a * 2;
    END;
    RETURN a;
  END Nested;

(* The enclosing procedure's VAR and VALUE formals and its variables, a
   record and an array among them, read and written by FINALLY code, and
   a nested procedure's FINALLY code updating its parent's variables. *)
PROCEDURE Uplevel (VAR v: INTEGER;  w: INTEGER): TEXT =
  VAR
    inner: INTEGER;
    loc := w;
    arr := ARRAY [0..3] OF INTEGER {0, ..};
    rec := R {0, 0, 0};

  PROCEDURE Inner (): INTEGER =
    BEGIN
      TRY
        INC (loc);
      FINALLY
        TRY
          loc := loc + v;  RAISE E (loc);
        EXCEPT E (k) => arr[2] := k;  rec.b := k + 1;
        END;
      END;
      RETURN loc;
    END Inner;

  BEGIN
    TRY
      INC (v);
    FINALLY
      TRY
        w := w * 3;  v := v + w;  IF v > 0 THEN RAISE F END;
      EXCEPT F => arr[0] := v;
      END;
    END;
    inner := Inner ();
    RETURN I (inner) & "," & I (loc) & "," & I (arr[0]) & "," & I (arr[2])
             & "," & I (rec.b) & "," & I (w) & "," & I (v);
  END Uplevel;

(* RETURN of a record from FINALLY code. *)
PROCEDURE RetRec (n: INTEGER): R =
  VAR r := R {n, n + 1, n + 2};
  BEGIN
    TRY
      r.a := r.a * 10;
    FINALLY
      TRY IF n > 0 THEN RAISE F END EXCEPT F => r.b := 99 END;
      RETURN r;
    END;
  END RetRec;

(* RETURN of a new reference from a handler in FINALLY code. *)
PROCEDURE RetRef (n: INTEGER): Ref =
  BEGIN
    TRY
      T ("body");
    FINALLY
      TRY RAISE E (n) EXCEPT E (k) => RETURN NEW (Ref, v := k * 2) END;
    END;
  END RetRef;

(* A variable declared in FINALLY code, initialized on each entry, in a
   loop whose variable the FINALLY code reads. *)
PROCEDURE Local (): INTEGER =
  VAR sum := 0;
  BEGIN
    FOR i := 1 TO 3 DO
      TRY
        INC (sum, i);
      FINALLY
        VAR x := 100;
        BEGIN
          TRY INC (x, i);  RAISE E (x) EXCEPT E (k) => INC (sum, k * 10) END;
        END;
      END;
    END;
    RETURN sum;
  END Local;

(* FINALLY code in a handler, reading the handler's argument. *)
PROCEDURE InHandler (): INTEGER =
  VAR r := 0;
  BEGIN
    TRY
      RAISE E (5);
    EXCEPT E (k) =>
      TRY
        r := k;
      FINALLY
        TRY IF k = 5 THEN RAISE F END EXCEPT F => INC (r, k * 100) END;
      END;
    END;
    RETURN r;
  END InHandler;

(* FINALLY code holding a FINALLY whose code reads the exception (and so
   is a handler under ex_seh), but no TRY EXCEPT. *)
PROCEDURE Activation () RAISES {F} =
  BEGIN
    TRY
      T ("body");
    FINALLY
      TRY
        RAISE F;
      FINALLY
        IF Compiler.ThisException () # NIL THEN T ("act") END;
      END;
    END;
  END Activation;

(* ProcessWin32.Wait's FINALLY: two TRY EXCEPT ELSEs. *)
PROCEDURE Close (n: INTEGER) RAISES ANY =
  BEGIN
    IF n = 1 THEN RAISE G END;
    T ("closed" & I (n));
  END Close;

PROCEDURE Wait (fail: BOOLEAN) RAISES {E} =
  BEGIN
    TRY
      T ("wait");  IF fail THEN RAISE E (9) END;
    FINALLY
      TRY Close (1) EXCEPT ELSE T ("else1") END;
      TRY Close (2) EXCEPT ELSE T ("else2") END;
    END;
  END Wait;

VAR g := 1;  r: R;  rf: Ref;

BEGIN
  Normal ();
  Check ("normal", "body fin F end after ");

  TRY Through () EXCEPT E (n) => T ("E" & I (n)) END;
  Check ("through", "body fin F E3 ");

  T (I (Ret (5)));
  Check ("return", "body fin 21 ");
  T (I (Ret (60)));
  Check ("return after handler", "body big fin 131 ");

  TRY T (I (RetDiscard ())) EXCEPT E => T ("E") END;
  Check ("return discards", "body F 42 ");

  T (I (RetInTry (4)));
  Check ("return in try", "body ret 12 ");
  T (I (RetInTry (0)));
  Check ("no return in try", "body F -1 ");

  T (I (Exit ()));
  Check ("exit", "b1 b2 b3 exit 3 ");

  T (I (ExitDiscard ()));
  Check ("exit discards", "F1 exit2 2 ");

  TRY Propagate () EXCEPT G => T ("G") END;
  Check ("propagate", "body F fin G ");

  TRY Replace () EXCEPT E => T ("E") | G => T ("G") END;
  Check ("replace", "fin G ");

  T (I (Nested ()));
  Check ("nested", "body F inner E11 outer 222 ");

  T (Uplevel (g, 2));
  T (I (g));
  Check ("uplevel", "11,11,8,11,12,6,8 8 ");

  r := RetRec (1);
  T (I (r.a) & "," & I (r.b) & "," & I (r.c));
  r := RetRec (0);
  T (I (r.a) & "," & I (r.b) & "," & I (r.c));
  Check ("record", "10,99,3 0,1,2 ");

  rf := RetRef (21);
  T (I (rf.v));
  Check ("reference", "body 42 ");

  T (I (Local ()));
  Check ("local", "3066 ");

  T (I (InHandler ()));
  Check ("in handler", "505 ");

  TRY Activation () EXCEPT F => T ("F") END;
  Check ("activation", "body act F ");

  TRY Wait (FALSE) EXCEPT E => T ("E") END;
  Check ("wait", "wait else1 closed2 ");
  TRY Wait (TRUE) EXCEPT E (n) => T ("E" & I (n)) END;
  Check ("wait raising", "wait else1 closed2 E9 ");

  IO.Put ("fails: " & I (fails) & "\n");
END Main.
