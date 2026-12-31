(* Records passed to and returned from C functions by value, through
   <*EXTERNAL*> procedures, of the shapes the C conventions place
   differently: floats paired in one register, a float followed by padding,
   an integer and a double in one record, three bytes, homogeneous float
   records, records that no longer fit in the registers left and go on the
   stack whole, and records in memory.  A call inside TRY FINALLY may
   unwind, so its result is read back on the normal path only.  p411 has
   the records of 4, 8, 16 and 32 bytes. *)

MODULE Main;
IMPORT XC, IO, Fmt;

PROCEDURE R (x: LONGREAL): TEXT =
  BEGIN RETURN Fmt.LongReal (x) END R;

PROCEDURE I (x: INTEGER): TEXT =
  BEGIN RETURN Fmt.Int (x) END I;

PROCEDURE Text3 (READONLY c: XC.C3): TEXT =
  BEGIN
    RETURN I (c.a) & "," & I (c.b) & "," & I (c.c);
  END Text3;

PROCEDURE Fin (): XC.LD =
  VAR y: XC.LD;
  BEGIN
    TRY
      y := XC.ld (5, 6.5D0);
    FINALLY
      IO.Put ("finally\n");
    END;
    RETURN y;
  END Fin;

VAR
  x := XC.F3 {1.0, 2.0, 3.0};
  y := XC.LD {4, 5.0D0};
  z := XC.FI {6.0, 7};
  w := XC.C3 {8, 9, 10};
  v := XC.DF {11.0D0, 12.0};
  u := XC.F4 {13.0, 14.0, 15.0, 16.0};
  c := XC.C2 {8.0D0, 9.0D0};
  l := XC.L3 {1, 2, 3};
  rl: XC.LD;  rc: XC.C3;  rd: XC.DF;  r3: XC.F3;  r4: XC.F4;  rq: XC.L3;
BEGIN
  IO.Put (R (XC.all (x, y, z, w, v, u)) & "\n");
  rl := XC.ld (17, 18.5D0);
  rc := XC.c3 (65);
  rd := XC.df (19.0D0);
  r3 := XC.f3 (20.0);
  r4 := XC.f4 (21.0);
  IO.Put (I (rl.a) & " " & R (rl.d) & " " & Text3 (rc) & " "
          & R (rd.d) & " " & R (FLOAT (rd.f, LONGREAL)) & "\n");
  IO.Put (R (FLOAT (r3.a, LONGREAL)) & " " & R (FLOAT (r3.c, LONGREAL)) & " "
          & R (FLOAT (r4.a, LONGREAL)) & " " & R (FLOAT (r4.d, LONGREAL)) & "\n");
  IO.Put (I (XC.ints (1, 2, 3, 4, 5, y)) & "\n");
  IO.Put (R (XC.dbls (1.0D0, 1.0D0, 1.0D0, 1.0D0, 1.0D0, 1.0D0, 1.0D0, c, 1.0D0))
          & "\n");
  rq := XC.l3 (l, 10);
  IO.Put (I (rq.a) & "," & I (rq.b) & "," & I (rq.c) & " "
          & I (XC.check (l)) & "\n");
  rl := Fin ();
  IO.Put (I (rl.a) & " " & R (rl.d) & "\n");
END Main.
