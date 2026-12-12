MODULE Main;
(* O24's type table: U's fields lie below an opaque supertype, so its
   field.addrs are of the object-data kind, and its table entry has an
   unknown data offset; P is a packed record, A a packed array. *)
IMPORT Opq, IO, Fmt;

TYPE
  U = Opq.T OBJECT x: INTEGER;  y: CHAR END;
  P = RECORD f: BITS 3 FOR [0 .. 7];  g: BITS 5 FOR [0 .. 31];  h: INTEGER END;
  A = ARRAY [0 .. 9] OF BITS 4 FOR [0 .. 15];
  R = RECORD p: P;  n: INTEGER END;

VAR
  u := NEW (U, x := 5, y := 'q');
  r: R;
  a: A;

BEGIN
  u.x := u.x + 2;
  r.p.f := 3;  r.p.g := 17;  r.p.h := 40;  r.n := 1;
  a[3] := 9;
  IO.Put (Fmt.Int (u.x) & " " & Fmt.Char (u.y) & " "
          & Fmt.Int (r.p.f + r.p.g + r.p.h + r.n) & " " & Fmt.Int (a[3]) & "\n");
END Main.
