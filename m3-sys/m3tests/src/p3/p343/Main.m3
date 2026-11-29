(* Equality of arrays whose packed elements are not on byte boundaries, on
   their own and as fields at bit offsets inside records.  The CG walk compared
   such arrays in a loop that loaded each element at a run-time bit offset with
   a word-aligned load, which failed ("unable to find integer type"); MSIR gave
   up on components that are not whole bytes. *)

MODULE Main;

IMPORT IO;

TYPE
  A  = ARRAY [0 .. 2] OF BITS 4 FOR [0 .. 15];           (* 12 bits *)
  L  = ARRAY [0 .. 14] OF BITS 4 FOR [0 .. 15];          (* 60 bits *)
  R1 = RECORD c: CHAR;  a: A END;
  R2 = RECORD c: CHAR;  a: A;  d: BOOLEAN END;
  R3 = RECORD a: A;  d: BOOLEAN END;
  PB = BITS 8 FOR RECORD a: BITS 3 FOR [0 .. 7];  b: BITS 5 FOR [0 .. 31] END;
  R4 = RECORD x: CHAR;  p: PB;  y: INTEGER END;
  R5 = RECORD a: BITS 3 FOR [0 .. 7];  b: BITS 7 FOR [0 .. 127];
              c: BITS 9 FOR [0 .. 511] END;

VAR
  a1, a2: A;  l1, l2: L;  r1, r2: R1;  s1, s2: R2;  t1, t2: R3;
  q1, q2: R4;  u1, u2: R5;

PROCEDURE P (name: TEXT;  ok: BOOLEAN) =
  BEGIN
    IO.Put (name);
    IF ok THEN IO.Put (": pass\n") ELSE IO.Put (": FAIL\n") END;
  END P;

BEGIN
  a1 := A {1, 2, 3};  a2 := a1;
  P ("array =", a1 = a2);  a2[2] := 9;  P ("array #", a1 # a2);

  FOR i := FIRST (l1) TO LAST (l1) DO l1[i] := i MOD 8 END;  l2 := l1;
  P ("long array =", l1 = l2);  l2[14] := 0;  P ("long array #", l1 # l2);

  r1 := R1 {'z', A {4, 5, 6}};  r2 := r1;
  P ("record =", r1 = r2);  r2.a[0] := 0;  P ("record #", r1 # r2);

  s1 := R2 {'z', A {1, 2, 3}, TRUE};  s2 := s1;
  P ("record, field after =", s1 = s2);  s2.a[1] := 15;
  P ("record, field after #", s1 # s2);

  t1 := R3 {A {7, 8, 9}, FALSE};  t2 := t1;
  P ("record, array first =", t1 = t2);  t2.a[2] := 0;
  P ("record, array first #", t1 # t2);

  q1 := R4 {'a', PB {3, 17}, 5};  q2 := q1;
  P ("packed record field =", q1 = q2);  q2.p.a := 1;
  P ("packed record field #", q1 # q2);

  u1 := R5 {1, 100, 500};  u2 := u1;
  P ("bit fields =", u1 = u2);  u2.c := 1;  P ("bit fields #", u1 # u2);
END Main.
