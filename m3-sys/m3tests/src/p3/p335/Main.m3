(* Variables of a record type are aligned as the front end laid the
   record out.  When this test was written, a record with a LONGREAL was
   8-aligned for the C backend even on I386_LINUX, but M3C's C struct for
   it only pads the field offsets, and the i386 System V ABI aligns
   doubles in structures to 4: a local of such a record could start at a
   4-byte boundary.  (Since #1647 the front end aligns it as C does.)  The
   alignment each check uses is the one the front end chose, the offset
   of the field after a CHAR, so the expected output is the same for
   every target and backend.

   A local's address can depend on the stack pointer the procedure is
   entered with, which on a 32-bit target is only 4-aligned: the
   integrated backend's frames were not realigned for LONGREAL locals
   (#1662), and the test passed or failed with the frames up the call
   chain.  So Locals, UpLevel and Large run again from Via1 and Via2,
   whose calls enter them with stack pointers 4 bytes apart.  Large's
   frame spans pages, which are committed a page at a time on Windows. *)

UNSAFE MODULE Main;

IMPORT IO, Fmt, Word;

TYPE
  RL = RECORD c: CHAR;  d: LONGREAL;  i: INTEGER END;
  RX = RECORD c: CHAR;  x: EXTENDED;  i: INTEGER END;
  RI = RECORD c: CHAR;  l: LONGINT END;

VAR
  gl: RL;  gx: RX;  gi: RI;
  ga: ARRAY [0..2] OF RL;
  hx := NEW (REF RX);
  alignL, alignX, alignI: INTEGER;

PROCEDURE Check (name: TEXT;  a: ADDRESS;  n: INTEGER) =
  BEGIN
    IO.Put (name & " " & Fmt.Bool (Word.Mod (LOOPHOLE (a, Word.T), n) = 0) & "\n");
  END Check;

PROCEDURE Locals () =
  VAR c1: CHAR;  l: RL;  c2: CHAR;  x: RX;  c3: CHAR;  i: RI;
      a: ARRAY [0..2] OF RL;
  BEGIN
    c1 := 'a';  c2 := 'b';  c3 := 'c';
    Check ("local RL", ADR (l.d), alignL);
    Check ("local RX", ADR (x.x), alignX);
    Check ("local RI", ADR (i.l), alignI);
    FOR k := 0 TO 2 DO Check ("local array RL", ADR (a[k].d), alignL) END;
    EVAL c1;  EVAL c2;  EVAL c3;
  END Locals;

PROCEDURE UpLevel () =
  VAR c: CHAR;  u: RL;  v: RX;
  PROCEDURE Inner () =
    BEGIN
      Check ("up-level RL", ADR (u.d), alignL);
      Check ("up-level RX", ADR (v.x), alignX);
    END Inner;
  BEGIN
    c := 'z';  EVAL c;
    Inner ();
  END UpLevel;

PROCEDURE Large () =
  VAR c: CHAR;  a: ARRAY [0..199] OF RL;
  BEGIN
    c := 'y';  EVAL c;
    Check ("large local RL", ADR (a[0].d), alignL);
    Check ("large local RL", ADR (a[199].d), alignL);
  END Large;

PROCEDURE All () =
  BEGIN
    Locals ();
    UpLevel ();
    Large ();
  END All;

PROCEDURE Via1 (a, b: INTEGER) =
  BEGIN
    IF a = b THEN All () END;
  END Via1;

PROCEDURE Via2 (a, b: INTEGER;  <*UNUSED*> c: INTEGER) =
  (* Via1 with one more parameter *)
  BEGIN
    IF a = b THEN All () END;
  END Via2;

PROCEDURE Aligns () =
  VAR l: RL;  x: RX;  i: RI;
  BEGIN
    alignL := ADR (l.d) - ADR (l);
    alignX := ADR (x.x) - ADR (x);
    alignI := ADR (i.l) - ADR (i);
  END Aligns;

BEGIN
  Aligns ();
  Check ("global RL", ADR (gl.d), alignL);
  Check ("global RX", ADR (gx.x), alignX);
  Check ("global RI", ADR (gi.l), alignI);
  FOR k := 0 TO 2 DO Check ("global array RL", ADR (ga[k].d), alignL) END;
  Check ("heap RX", ADR (hx.x), alignX);
  Locals ();
  UpLevel ();
  Large ();
  Via1 (1, 1);
  Via2 (2, 2, 2);
END Main.
