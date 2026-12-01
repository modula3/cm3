(* Equality of packed values that are not whole bytes or are not at a
   byte: elements of packed arrays that are records or arrays, arrays of
   them (solid, and with gaps that are not compared), fields at bit
   offsets, and open arrays of elements under a byte, against each other
   and against a fixed array whose rows each start on a byte. *)
MODULE Main;
IMPORT IO, Fmt;
TYPE
  N4  = BITS 4 FOR [0 .. 15];
  R12 = RECORD f: N4;  g: BITS 2 FOR [0 .. 3] END;      (* six bits of gap *)
  E12 = BITS 12 FOR R12;
  A12 = ARRAY [0 .. 1] OF E12;
  L12 = ARRAY [0 .. 19] OF E12;                          (* long, not solid *)
  S12 = BITS 12 FOR ARRAY [0 .. 2] OF N4;                (* solid *)
  SA5 = ARRAY [0 .. 4] OF S12;
  Rec = RECORD pad: N4;  a: BITS 24 FOR A12;  q: N4;  s: S12;  z: N4 END;
  Row = ARRAY [0 .. 2] OF N4;
  F2  = ARRAY [0 .. 1] OF Row;
VAR
  a, b: A12;  la, lb: L12;  sa, sb: SA5;  ra, rb: Rec;
  o1 := NEW (REF ARRAY OF N4, 7);  o2 := NEW (REF ARRAY OF N4, 7);
  p1 := NEW (REF ARRAY OF ARRAY OF N4, 2, 3);
  p2 := NEW (REF ARRAY OF ARRAY OF N4, 2, 3);
  f2: F2;  i := 1;  j := 0;
PROCEDURE B (t: TEXT;  x: BOOLEAN) =
  BEGIN IO.Put (t & "=" & Fmt.Bool (x) & " ") END B;
BEGIN
  a[0].f := 3;  a[0].g := 1;  a[1].f := 3;  a[1].g := 1;
  B ("e1", a[i] = a[j]);  a[1].g := 2;  B ("e2", a[i] = a[j]);  B ("e3", a[i] # a[j]);
  b := a;  B ("e4", a = b);  b[i].f := 4;  B ("e5", a = b);
  FOR k := 0 TO 19 DO la[k].f := k MOD 16;  la[k].g := k MOD 4 END;  lb := la;
  B ("l1", la = lb);  lb[19].g := 0;  B ("l2", la = lb);  lb[19].g := 3;  lb[7].f := 0;
  B ("l3", la # lb);  IO.Put ("\n");
  FOR k := 0 TO 4 DO FOR m := 0 TO 2 DO sa[k][m] := k + m END END;  sb := sa;
  B ("s1", sa = sb);  B ("s2", sa[i] = sb[i + 1]);  sb[4][2] := 0;  B ("s3", sa = sb);
  B ("s4", sa[i + 3] = sb[4]);  B ("s5", sa[3] = sb[i + 2]);
  ra.pad := 5;  ra.a := a;  ra.q := 9;  ra.s := sa[2];  ra.z := 1;  rb := ra;
  B ("r1", ra = rb);  B ("r2", ra.a = rb.a);  B ("r3", ra.a[i] = a[i]);
  rb.a[i].g := 0;  B ("r4", ra = rb);  B ("r5", ra.a = rb.a);  B ("r6", ra.s = rb.s);
  B ("r7", ra.s = sa[i + 1]);  B ("r8", ra.a[j] = rb.a[j]);  IO.Put ("\n");
  FOR k := 0 TO 6 DO o1[k] := k;  o2[k] := k END;
  B ("o1", o1^ = o2^);  o2[6] := 0;  B ("o2", o1^ = o2^);  o2[6] := 6;  o2[0] := 9;
  B ("o3", o1^ # o2^);
  FOR k := 0 TO 1 DO FOR m := 0 TO 2 DO p1[k, m] := 3 * k + m + 1;  p2[k, m] := 3 * k + m + 1;
    f2[k][m] := 3 * k + m + 1 END END;
  B ("p1", p1^ = p2^);  p2[1, 2] := 0;  B ("p2", p1^ = p2^);
  B ("f1", p1^ = f2);  B ("f2", p2^ = f2);  B ("f3", f2 = p1^);  f2[1][0] := 0;  B ("f4", f2 = p1^);
  IO.Put ("\n");
END Main.
