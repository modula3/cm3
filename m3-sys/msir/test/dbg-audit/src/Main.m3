UNSAFE MODULE Main;
(* Debugging audit probe: one variable of each kind, in each place a
   variable can live.  Each test procedure calls Here (n) once its
   variables are set; the debugger stops in Here and looks one frame up. *)

IMPORT Opq, Thread;

TYPE
  Color = {Red, Green, Blue};
  Small = [3 .. 17];
  Colors = SET OF Color;
  Pt = RECORD x, y: INTEGER END;
  Pk = RECORD a: BITS 3 FOR [0 .. 7]; b: BITS 5 FOR [0 .. 31]; c: BOOLEAN END;
  Arr = ARRAY [1 .. 4] OF INTEGER;
  ArrC = ARRAY Color OF CHAR;
  PkArr = BITS 32 FOR ARRAY [0 .. 7] OF BITS 4 FOR [0 .. 15];
  RefPt = REF Pt;
  RefArr = REF ARRAY OF INTEGER;
  Shape = OBJECT name: TEXT; METHODS area (): INTEGER END;
  Sq = Shape OBJECT side: INTEGER OVERRIDES area := SqArea END;
  Proc = PROCEDURE (x: INTEGER): INTEGER;
  Nested = RECORD p: Pt; c: Color; s: Colors; r: RefPt END;

EXCEPTION Boom (Pt);

VAR
  gInt: INTEGER := 42;
  gCard: CARDINAL := 7;
  gBool: BOOLEAN := TRUE;
  gChar: CHAR := 'g';
  gWide: WIDECHAR := W'\x263A';
  gLong: LONGINT := 1234567890123L;
  gReal: REAL := 1.5;
  gLReal: LONGREAL := 2.25D0;
  gExt: EXTENDED := 3.125X0;
  gColor: Color := Color.Blue;
  gSmall: Small := 11;
  gSet: Colors := Colors {Color.Red, Color.Blue};
  gPt: Pt := Pt {5, 6};
  gPk: Pk := Pk {5, 17, TRUE};
  gArr: Arr := Arr {1, 2, 3, 4};
  gArrC: ArrC := ArrC {'r', 'g', 'b'};
  gPkArr: PkArr := PkArr {1, 2, 3, 4, 5, 6, 7, 8};
  gRef: RefPt;
  gRefArr: RefArr;
  gText: TEXT := "global text";
  gObj: Shape;
  gProc: Proc;
  gAny: REFANY;
  gAddr: ADDRESS;
  gOpq: Opq.T;
  gNest: Nested;

VAR hits := 0;

PROCEDURE Here (n: INTEGER) =
  BEGIN
    INC (hits, n)
  END Here;

PROCEDURE SqArea (s: Sq): INTEGER =
  BEGIN
    RETURN s.side * s.side
  END SqArea;

PROCEDURE Twice (x: INTEGER): INTEGER =
  BEGIN
    RETURN 2 * x
  END Twice;

(* 1: locals of every kind *)
PROCEDURE Locals () =
  VAR
    lInt: INTEGER := -42;
    lCard: CARDINAL := 8;
    lBool: BOOLEAN := FALSE;
    lChar: CHAR := 'l';
    lWide: WIDECHAR := W'\x00E9';
    lLong: LONGINT := -9876543210L;
    lReal: REAL := -1.5;
    lLReal: LONGREAL := -2.25D0;
    lExt: EXTENDED := -3.125X0;
    lColor: Color := Color.Green;
    lSmall: Small := 4;
    lSet: Colors := Colors {Color.Green};
    lPt: Pt := Pt {7, 8};
    lPk: Pk := Pk {3, 9, FALSE};
    lArr: Arr := Arr {10, 20, 30, 40};
    lArrC: ArrC := ArrC {'x', 'y', 'z'};
    lPkArr: PkArr := PkArr {8, 7, 6, 5, 4, 3, 2, 1};
    lRef: RefPt := NEW (RefPt, x := 9, y := 10);
    lRefArr: RefArr := NEW (RefArr, 3);
    lText: TEXT := "local text";
    lObj: Shape := NEW (Sq, name := "square", side := 4);
    lProc: Proc := Twice;
    lAny: REFANY := lRef;
    lAddr: ADDRESS := LOOPHOLE (16_1000, ADDRESS);
    lOpq: Opq.T := Opq.New (77);
    lNest: Nested := Nested {Pt {1, 2}, Color.Red, Colors {Color.Blue}, NIL};
  BEGIN
    lRefArr[0] := 100; lRefArr[1] := 200; lRefArr[2] := 300;
    Here (1);
    EVAL lInt + lCard + ORD (lBool) + ORD (lChar) + ORD (lWide);
    EVAL lLong; EVAL lReal; EVAL lLReal; EVAL lExt; EVAL lColor;
    EVAL lSmall; EVAL lSet; EVAL lPt; EVAL lPk; EVAL lArr; EVAL lArrC;
    EVAL lPkArr; EVAL lRef; EVAL lText; EVAL lObj; EVAL lProc; EVAL lAny;
    EVAL lAddr; EVAL lOpq; EVAL lNest;
  END Locals;

(* 2: VALUE formals *)
PROCEDURE ValueFormals (vInt: INTEGER; vBool: BOOLEAN; vChar: CHAR;
                        vLReal: LONGREAL; vColor: Color; vSmall: Small;
                        vSet: Colors; vPt: Pt; vArr: Arr; vRef: RefPt;
                        vText: TEXT; vObj: Shape; vProc: Proc;
                        vOpen: ARRAY OF INTEGER) =
  BEGIN
    Here (2);
    EVAL vInt; EVAL vBool; EVAL vChar; EVAL vLReal; EVAL vColor;
    EVAL vSmall; EVAL vSet; EVAL vPt; EVAL vArr; EVAL vRef; EVAL vText;
    EVAL vObj; EVAL vProc; EVAL NUMBER (vOpen);
  END ValueFormals;

(* 3: VAR and READONLY formals *)
PROCEDURE RefFormals (VAR rInt: INTEGER; VAR rPt: Pt; VAR rArr: Arr;
                      VAR rOpen: ARRAY OF INTEGER;
                      READONLY roPt: Pt; READONLY roArr: Arr;
                      READONLY roOpen: ARRAY OF CHAR) =
  BEGIN
    Here (3);
    INC (rInt); INC (rPt.x); INC (rArr[1]); INC (rOpen[0]);
    EVAL roPt; EVAL roArr; EVAL NUMBER (roOpen);
  END RefFormals;

(* 4: a nested procedure seeing its parent's locals and formals *)
PROCEDURE Outer (oFormal: INTEGER) =
  VAR oLocal := 55; oPt := Pt {11, 12};
  PROCEDURE Inner (iFormal: INTEGER) =
    VAR iLocal := 66;
    BEGIN
      Here (4);
      INC (oLocal, iFormal + iLocal + oFormal + oPt.x);
    END Inner;
  BEGIN
    Inner (3);
  END Outer;

(* 5: WITH, FOR, TYPECASE and handler bindings *)
PROCEDURE Bindings () =
  VAR a := Arr {1, 2, 3, 4}; any: REFANY := NEW (RefPt, x := 21, y := 22);
  BEGIN
    WITH w = a[2], wv = a[3] + 100 DO
      FOR i := 5 TO 5 DO
        TYPECASE any OF
        | RefPt (tc) =>
            TRY
              RAISE Boom (tc^);
            EXCEPT
            | Boom (exArg) => Here (5); EVAL w + wv + i + exArg.x;
            END;
        ELSE
        END;
      END;
    END;
  END Bindings;

(* 6: backtrace through a RAISE: the debugger stops in Thrower's Here and
   asks for the stack; then breaks on the raise itself *)
PROCEDURE Thrower (depth: INTEGER) RAISES {Boom} =
  BEGIN
    IF depth = 0 THEN Here (6); RAISE Boom (Pt {depth, depth}) END;
    Thrower (depth - 1);
  END Thrower;

PROCEDURE Catcher () =
  BEGIN
    TRY Thrower (2) EXCEPT Boom => Here (7) END;
  END Catcher;

(* 8: a second thread *)
PROCEDURE Worker (<*UNUSED*> cl: Thread.Closure): REFANY =
  VAR wLocal := 99;
  BEGIN
    Here (8);
    RETURN NIL;
  END Worker;

VAR t: Thread.T; open := ARRAY [0..2] OF INTEGER {7, 8, 9};
    chars := ARRAY [0..1] OF CHAR {'o', 'k'};
BEGIN
  gRef := NEW (RefPt, x := 1, y := 2);
  gRefArr := NEW (RefArr, 2); gRefArr[0] := 31; gRefArr[1] := 32;
  gObj := NEW (Sq, name := "gsquare", side := 3);
  gProc := Twice;
  gAny := gObj;
  gAddr := LOOPHOLE (16_2000, ADDRESS);
  gOpq := Opq.New (88);
  gNest := Nested {Pt {3, 4}, Color.Green, Colors {Color.Red}, gRef};
  Here (0);
  Locals ();
  ValueFormals (1, TRUE, 'v', 4.5D0, Color.Red, 9, Colors {Color.Green},
                Pt {13, 14}, Arr {5, 6, 7, 8}, gRef, "value text", gObj,
                Twice, open);
  RefFormals (gInt, gPt, gArr, open, gPt, gArr, chars);
  Outer (44);
  Bindings ();
  Catcher ();
  t := Thread.Fork (NEW (Thread.Closure, apply := Worker));
  EVAL Thread.Join (t);
END Main.
