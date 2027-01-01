MODULE Main;

(* run-debug-test.sh stops in Here and looks at its caller's variables. *)

TYPE
  Color = {Red, Green, Blue};
  Colors = SET OF Color;
  Small = SET OF [3 .. 9];
  Pt = RECORD x, y: INTEGER END;
  Arr = ARRAY [1 .. 3] OF INTEGER;
  Nibbles = BITS 16 FOR ARRAY [0 .. 3] OF BITS 4 FOR [0 .. 15];

VAR hits := 0;

PROCEDURE Here (n: INTEGER) =
  BEGIN
    INC (hits, n);
  END Here;

PROCEDURE Locals () =
  VAR
    int := -42;  ext := -3.125X0;  color := Color.Green;
    set := Colors {Color.Red, Color.Blue};  none := Colors {};
    small := Small {4, 9};  pt := Pt {7, 8};  nib := Nibbles {8, 7, 6, 5};
  BEGIN
    Here (1);
    EVAL int;  EVAL ext;  EVAL color;  EVAL set;  EVAL none;
    EVAL small;  EVAL pt;  EVAL nib;
  END Locals;

PROCEDURE Formals (<*NOWARN*> vOpen: ARRAY OF INTEGER;  VAR rInt: INTEGER;
                   READONLY roPt: Pt;  READONLY roArr: Arr;
                   READONLY roOpen: ARRAY OF INTEGER) =
  BEGIN
    Here (2);
    INC (rInt);
  END Formals;

PROCEDURE Outer (oFormal: INTEGER) =
  VAR oLocal := 55;
  PROCEDURE Inner (iFormal: INTEGER) =
    BEGIN
      Here (3);
      INC (oLocal, iFormal + oFormal);
    END Inner;
  BEGIN
    Inner (3);
  END Outer;

VAR i := 11;
BEGIN
  Locals ();
  Formals (ARRAY OF INTEGER {7, 8, 9}, i, Pt {1, 2}, Arr {4, 5, 6},
           ARRAY OF INTEGER {31, 32});
  Outer (44);
END Main.
