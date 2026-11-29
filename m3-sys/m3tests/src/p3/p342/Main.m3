(* Record and array constants with a SET field wider than a word.  MSIR
   builds the set as an array of words, while the field's slot type is a
   wide integer; MSIRToM3CG took the array shape from the slot type and
   crashed (NIL element type) compiling m3tk's M3CParse.  Both the global
   initialiser and the store of a constant into a local are exercised. *)

MODULE Main;

IMPORT IO;

TYPE
  S = SET OF [0 .. 200];
  R = RECORD a: INTEGER;  s: S;  b: CHAR END;

CONST
  C  = R {7, S {1, 70, 150, 199}, 'x'};
  CA = ARRAY [0 .. 1] OF R {C, R {9, S {0, 64 .. 130}, 'y'}};

VAR
  g  := C;
  ga := CA;

PROCEDURE P (name: TEXT;  ok: BOOLEAN) =
  BEGIN
    IO.Put (name);
    IF ok THEN IO.Put (": pass\n") ELSE IO.Put (": FAIL\n") END;
  END P;

PROCEDURE Check (tag: TEXT;  READONLY r: R;  READONLY a: ARRAY OF R) =
  BEGIN
    P (tag & " record", r.a = 7 AND r.b = 'x'
         AND r.s = S {1, 70, 150, 199});
    P (tag & " array[0]", a[0] = C);
    P (tag & " array[1]", a[1].a = 9 AND a[1].b = 'y'
         AND 0 IN a[1].s AND 64 IN a[1].s AND 130 IN a[1].s
         AND NOT 63 IN a[1].s AND NOT 131 IN a[1].s);
  END Check;

PROCEDURE Local () =
  VAR l := C;  la := CA;
  BEGIN
    Check ("local", l, la);
  END Local;

BEGIN
  Check ("global", g, ga);
  Local ();
END Main.
