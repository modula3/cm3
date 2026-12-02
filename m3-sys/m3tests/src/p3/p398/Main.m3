(* Values of no size, and open arrays whose elements have none: an array of
   no elements, a record of no fields, and arrays of those.  They are
   compared, passed, subscripted, taken a SUBARRAY of, constructed, and
   allocated in the heap.  Two values of no size are equal; two open arrays
   of elements of no size are equal when their shapes are.

   The compiler failed on most of this: an internal error of CG for the
   comparisons, and for an open array of such elements a division by the
   element's size, or an assertion in the C back end. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  Z   = ARRAY [1 .. 0] OF INTEGER;
  R0  = RECORD END;
  E   = ARRAY [1 .. 0] OF BITS 4 FOR [0 .. 15];
  R   = RECORD e: E;  i: INTEGER END;
  R5  = RECORD e: E;  a, b, c, d, f: INTEGER END;
  A2  = ARRAY [0 .. 1] OF E;

CONST C2 = A2 {E {}, E {}};

VAR
  za, zb: Z;  ra, rb: R0;
  aa, ab: ARRAY [0 .. 1] OF R;  x, y: R;  u, v: R5;  e, f: E;
  r3a, r3b: ARRAY [0 .. 2] OF R0;  r4: ARRAY [0 .. 3] OF R0;
  z3a, z3b: ARRAY [0 .. 2] OF Z;
  oa := NEW (REF ARRAY OF R0, 3);
  ob := NEW (REF ARRAY OF R0, 3);
  oc := NEW (REF ARRAY OF R0, 4);
  o2 := NEW (REF ARRAY OF ARRAY OF R0, 2, 3);
  m2: ARRAY [0 .. 1] OF ARRAY [0 .. 2] OF R0;
  n := 1;

PROCEDURE B (v: BOOLEAN) =
  BEGIN
    IO.Put (Fmt.Bool (v) & " ");
  END B;

PROCEDURE I (v: INTEGER) =
  BEGIN
    IO.Put (Fmt.Int (v) & " ");
  END I;

PROCEDURE EqZ (READONLY p, q: Z): BOOLEAN = BEGIN RETURN p = q END EqZ;
PROCEDURE EqE (READONLY p, q: E): BOOLEAN = BEGIN RETURN p = q END EqE;
PROCEDURE EqR (READONLY p, q: R): BOOLEAN = BEGIN RETURN p = q END EqR;
PROCEDURE EqR5 (READONLY p, q: R5): BOOLEAN = BEGIN RETURN p = q END EqR5;
PROCEDURE EqOR (READONLY p, q: ARRAY OF R): BOOLEAN = BEGIN RETURN p = q END EqOR;
PROCEDURE EqO0 (READONLY p, q: ARRAY OF R0): BOOLEAN = BEGIN RETURN p = q END EqO0;
PROCEDURE EqOZ (READONLY p, q: ARRAY OF Z): BOOLEAN = BEGIN RETURN p = q END EqOZ;

PROCEDURE M1 (): R = VAR r: R;  BEGIN r.i := 3;  RETURN r END M1;
PROCEDURE M5 (): R5 = VAR r: R5;  BEGIN r.a := 3;  RETURN r END M5;

PROCEDURE Num (READONLY o: ARRAY OF R0): INTEGER =
  BEGIN
    RETURN NUMBER (o);
  END Num;

PROCEDURE Use (READONLY m: ARRAY OF ARRAY OF R0): INTEGER =
  VAR i := 1;
  BEGIN
    RETURN NUMBER (m) * 10 + NUMBER (m[i]);
  END Use;

PROCEDURE Build (READONLY o: ARRAY OF R0): INTEGER =
  BEGIN
    RETURN Use (ARRAY OF ARRAY OF R0 {o, o});
  END Build;

BEGIN
  (* values of no size *)
  B (za = zb);  B (za # zb);  B (EqZ (za, zb));  B (ra = rb);  B (ra # rb);
  B (EqE (e, f));  B (C2 = A2 {E {}, ..});  I (NUMBER (C2[n]));
  IO.Put ("\n");

  (* records and arrays with a part of no size *)
  aa[1].i := 4;  ab[1].i := 4;  x.i := 1;  y.i := 1;  u.d := 2;  v.d := 3;
  B (EqOR (aa, ab));  B (EqR (x, y));  B (EqR5 (u, v));
  B (M1 () = M1 ());  B (M5 () = M5 ());
  ab[0].i := 1;  B (EqOR (aa, ab));
  IO.Put ("\n");

  (* open arrays of elements of no size *)
  B (oa^ = ob^);  B (oa^ = oc^);  B (oa^ # oc^);
  B (EqO0 (r3a, r3b));  B (EqO0 (r3a, r4));  B (EqOZ (z3a, z3b));
  B (oa^ = r3a);  B (r4 = oa^);
  IO.Put ("\n");
  I (Num (SUBARRAY (r4, n, 2)));  I (Num (SUBARRAY (oc^, n + 1, n)));
  I (Num (oa^));  I (Build (r3a));  I (Use (o2^));  I (Use (m2));
  I (NUMBER (o2^));  I (NUMBER (o2[n]));
  IO.Put ("\n");
END Main.
