(* Variables of a packed scalar type other than the globals, formals and
   aliases of designators that p390 has.  Such a variable is represented as
   its type less any BITS FOR, in size and in memory type (#1498), and
   three things did not follow:

   - A local, and a formal passed by value, were still declared to the back
     end with the packed type.  To the C back end a local BITS 16 FOR
     [-100 .. 100] was a variable of sixteen bits whose low eight the code
     stored and loaded: -3 read 253.
   - A WITH alias of a value that is not a designator (a packed field of a
     function's result) was stored at the packed size.  An alias of a field
     of five bits holding -7 read 25, the bits above the five being left
     as they were.
   - The argument of an exception was stored in its handler's variable at
     the packed size: three bytes for the one of BITS 24 FOR [-100 .. 100]. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  N4  = BITS 4 FOR [0 .. 15];
  S5  = BITS 5 FOR [-16 .. 15];
  PR  = RECORD
          x: N4;  s: S5;  y: BITS 6 FOR [0 .. 63];
          z: BITS 12 FOR [-2000 .. 2000];
        END;
  N16 = BITS 16 FOR [-100 .. 100];
  N24 = BITS 24 FOR [-100 .. 100];
  U16 = BITS 16 FOR [0 .. 200];

EXCEPTION E5 (S5);  E16 (N16);  E24 (N24);  EU (U16);

VAR bad := 0;  m := -3;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got " & Fmt.Int (got) & " want " & Fmt.Int (want) & "\n");
    END;
  END Chk;

PROCEDURE F (): PR =
  VAR r: PR;
  BEGIN
    r.x := 9;  r.s := -7;  r.y := 60;  r.z := -1234;
    RETURN r;
  END F;

PROCEDURE G (v: INTEGER): N16 =
  BEGIN
    RETURN v;
  END G;

PROCEDURE Locals () =
  VAR before := 16_5A5A5A5A;  x: N16;  y: N24;  u: U16;  s: S5;
      after := 16_3C3C3C3C;
  BEGIN
    x := m;  y := m * 10;  u := 200;  s := -7;
    Chk ("x", x, -3);  Chk ("y", y, -30);  Chk ("u", u, 200);  Chk ("s", s, -7);
    x := -x;  y := -y;  u := u - 199;  s := -s - 1;
    Chk ("x2", x, 3);  Chk ("y2", y, 30);  Chk ("u2", u, 1);  Chk ("s2", s, 6);
    INC (x, m * 2);  DEC (y, 130);  INC (s, m);
    Chk ("x3", x, -3);  Chk ("y3", y, -100);  Chk ("s3", s, 3);
    Chk ("before", before, 16_5A5A5A5A);  Chk ("after", after, 16_3C3C3C3C);
  END Locals;

PROCEDURE Formals (x: N16;  y: N24;  u: U16;  s: S5) =
  BEGIN
    Chk ("fx", x, -3);  Chk ("fy", y, -30);  Chk ("fu", u, 200);  Chk ("fs", s, -7);
    x := -x;  y := -y;  u := u - 199;  s := -s - 1;
    Chk ("fx2", x, 3);  Chk ("fy2", y, 30);  Chk ("fu2", u, 1);  Chk ("fs2", s, 6);
  END Formals;

PROCEDURE Aliases () =
  VAR before := 16_5A5A5A5A;  after := 16_3C3C3C3C;
  BEGIN
    WITH w = F ().s DO Chk ("F.s", w, -7) END;
    WITH w = F ().z DO Chk ("F.z", w, -1234) END;
    WITH w = F ().x, v = F ().y, u = F ().s DO
      Chk ("F.x", w, 9);  Chk ("F.y", v, 60);  Chk ("F.s again", u, -7);
      WITH t = F ().z DO Chk ("F.z nested", t + u, -1241) END;
    END;
    WITH w = G (m) DO Chk ("G", w, -3) END;
    WITH w = G (m) + 0, v = G (-100) DO Chk ("G + 0", w + v, -103) END;
    Chk ("before", before, 16_5A5A5A5A);  Chk ("after", after, 16_3C3C3C3C);
  END Aliases;

PROCEDURE Throw (k: INTEGER) RAISES {E5, E16, E24, EU} =
  BEGIN
    CASE k OF
    | 0 => RAISE E5 (-7);
    | 1 => RAISE E16 (m);
    | 2 => RAISE E24 (m * 10);
    ELSE   RAISE EU (200);
    END;
  END Throw;

PROCEDURE Handlers () =
  VAR before := 16_5A5A5A5A;  got := 0;  after := 16_3C3C3C3C;
  BEGIN
    FOR k := 0 TO 3 DO
      TRY
        Throw (k);
      EXCEPT
      | E5 (v)  => Chk ("E5", v, -7);  got := got + v;
      | E16 (v) => Chk ("E16", v, -3);  got := got + v;
      | E24 (v) => Chk ("E24", v, -30);  got := got + v;
      | EU (v)  => Chk ("EU", v, 200);  got := got + v;
      END;
    END;
    Chk ("sum", got, 160);
    Chk ("before", before, 16_5A5A5A5A);  Chk ("after", after, 16_3C3C3C3C);
    TRY
      TRY
        Throw (2);
      FINALLY
        got := 1;
      END;
    EXCEPT
    | E24 (v) => Chk ("E24 through FINALLY", v + got, -29);
    | E5, E16, EU => Chk ("wrong exception", 0, 1);
    END;
  END Handlers;

BEGIN
  Locals ();
  Formals (m, m * 10, 200, -7);
  Aliases ();
  Handlers ();
  IF bad = 0 THEN IO.Put ("ok\n") ELSE IO.Put (Fmt.Int (bad) & " bad\n") END;
END Main.
