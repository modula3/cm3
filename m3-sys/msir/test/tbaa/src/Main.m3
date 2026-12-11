MODULE Main;
IMPORT IO, Fmt, Pun;

TYPE
  T = REF RECORD a: INTEGER;  x: INTEGER END;
  U = REF RECORD b: INTEGER END;
  O1 = OBJECT n: INTEGER END;
  O2 = OBJECT m: INTEGER END;
  (* untraced, so that no collector barrier calls stand between the
     accesses in Elts *)
  PA = UNTRACED REF RECORD pa: INTEGER END;
  PB = UNTRACED REF RECORD pb: INTEGER END;
  As = UNTRACED REF ARRAY [0..3] OF PA;
  Bs = UNTRACED REF ARRAY [0..3] OF PB;

(* A store to t.a cannot change u.b (different fields), so u.b can stay in
   a register: LLVM hoists its load out of the loop with Modula-3's alias
   information, and reloads it every time without. *)
PROCEDURE Loop (t: T;  u: U;  n: INTEGER): INTEGER =
  BEGIN
    FOR i := 1 TO n DO t.a := t.a + u.b END;
    RETURN t.a;
  END Loop;

(* o.n is 1 when read: the store to p.m is to another field. *)
PROCEDURE Two (o: O1;  p: O2): INTEGER =
  BEGIN
    o.n := 1;  p.m := 2;
    RETURN o.n;
  END Two;

(* The same field through two references: must reload. *)
PROCEDURE Same (t1, t2: T): INTEGER =
  BEGIN
    t1.a := 1;  t2.a := 2;
    RETURN t1.a;
  END Same;

(* A store to a PA slot cannot change a PB slot (different reference
   types): bs[1] need not be reloaded, so the comparison is TRUE without
   a load. *)
PROCEDURE Elts (bs: Bs;  as: As;  a: PA): BOOLEAN =
  VAR b := bs[1];
  BEGIN
    as[2] := a;
    RETURN bs[1] = b;
  END Elts;

VAR t := NEW (T);  u := NEW (U);  o := NEW (O1);  p := NEW (O2);
BEGIN
  t.a := 0;  u.b := 3;
  IO.Put (Fmt.Int (Loop (t, u, 5)) & " " & Fmt.Int (Two (o, p)) & " "
          & Fmt.Int (Same (t, t)) & " " & Fmt.Int (Pun.Run ()) & " "
          & Fmt.Bool (Elts (NEW (Bs), NEW (As), NEW (PA))) & " "
          & Fmt.Bool (Pun.Elts ()) & "\n");
END Main.
