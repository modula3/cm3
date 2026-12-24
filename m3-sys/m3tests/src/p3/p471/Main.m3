(* Records passed to and returned from C by value, through <*EXTERNAL*>
   procedures, of each size and member class that the s390x convention
   places differently: 1, 2, 4 and 8 bytes in a general register, a lone
   float or double (also inside a nested record) in a floating-point
   register, but a float in a one-element array in a general register,
   and records of 3, 5, 6 and 16 bytes by reference to a copy; every
   record result through a hidden pointer.  Then all of them in one call,
   with scalars between, more than the registers hold.  p411, p426 and
   p434 cover the x86-64 and AArch64 shapes. *)

MODULE Main;
IMPORT XR, IO, Fmt;

PROCEDURE I (x: INTEGER): TEXT = BEGIN RETURN Fmt.Int (x) END I;
PROCEDURE R (x: LONGREAL): TEXT = BEGIN RETURN Fmt.LongReal (x) END R;

VAR
  a1 := XR.R1 {7};
  a2 := XR.R2 {-300};
  a3 := XR.R3 {1, 2, 3};
  a4 := XR.R4 {-70000};
  a5 := XR.R5 {ARRAY [0 .. 4] OF XR.C {1, 2, 3, 4, 5}};
  a6 := XR.R6 {10, 20, 30};
  a8 := XR.R8 {-5, 6};
  af := XR.RF {1.5};
  ad := XR.RD {2.25D0};
  an := XR.RN {XR.RF {3.5}};
  aa := XR.RA {ARRAY [0 .. 0] OF REAL {4.5}};
  fF := XR.FF {0.5, 0.25};
  fc := XR.FC {5.5, 9};
  a16 := XR.R16 {100000, -200000};

BEGIN
  WITH r = XR.r1 (a1, 1) DO IO.Put ("r1 " & I (r.a) & "\n") END;
  WITH r = XR.r2 (a2, 1) DO IO.Put ("r2 " & I (r.a) & "\n") END;
  WITH r = XR.r3 (a3, 1) DO
    IO.Put ("r3 " & I (r.a) & " " & I (r.b) & " " & I (r.c) & "\n") END;
  WITH r = XR.r4 (a4, 1) DO IO.Put ("r4 " & I (r.a) & "\n") END;
  WITH r = XR.r5 (a5, 1) DO
    IO.Put ("r5");
    FOR k := 0 TO 4 DO IO.Put (" " & I (r.a[k])) END;
    IO.Put ("\n");
  END;
  WITH r = XR.r6 (a6, 1) DO
    IO.Put ("r6 " & I (r.a) & " " & I (r.b) & " " & I (r.c) & "\n") END;
  WITH r = XR.r8 (a8, 1) DO IO.Put ("r8 " & I (r.a) & " " & I (r.b) & "\n") END;
  WITH r = XR.rf (af, 1) DO IO.Put ("rf " & R (FLOAT (r.f, LONGREAL)) & "\n") END;
  WITH r = XR.rd (ad, 1) DO IO.Put ("rd " & R (r.d) & "\n") END;
  WITH r = XR.rn (an, 1) DO IO.Put ("rn " & R (FLOAT (r.x.f, LONGREAL)) & "\n") END;
  WITH r = XR.ra (aa, 1) DO IO.Put ("ra " & R (FLOAT (r.a[0], LONGREAL)) & "\n") END;
  WITH r = XR.ff (fF, 1) DO
    IO.Put ("ff " & R (FLOAT (r.a, LONGREAL)) & " "
              & R (FLOAT (r.b, LONGREAL)) & "\n") END;
  WITH r = XR.fc (fc, 1) DO
    IO.Put ("fc " & R (FLOAT (r.f, LONGREAL)) & " " & I (r.c) & "\n") END;
  WITH r = XR.r16 (a16, 1) DO IO.Put ("r16 " & I (r.a) & " " & I (r.b) & "\n") END;
  IO.Put ("many " & R (XR.many (a1, a2, -2, a3, a4, a5, 0.125D0, a6, a8, af,
                                ad, 60000, an, aa, fF, fc, 0.0625, a16))
            & "\n");
END Main.
