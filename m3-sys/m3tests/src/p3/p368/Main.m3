(* Fields under a byte in an object whose supertype is opaque.  Where the
   subtype's fields start is known only at run time (the type cell's data
   offset), so a field's place is that offset, in bytes, and then the
   field's own bits. *)
MODULE Main;
IMPORT IO, X;

TYPE
  U = X.T OBJECT
        a: BITS 3 FOR [0 .. 7];
        b: BITS 5 FOR [0 .. 31];
        c: BITS 8 FOR [0 .. 255];
        d: INTEGER;
      METHODS
        extra (n: INTEGER): INTEGER := Extra;
      END;

PROCEDURE Extra (self: U;  n: INTEGER): INTEGER =
  BEGIN
    RETURN self.d + n;
  END Extra;

PROCEDURE P (t: TEXT;  i: INTEGER) =
  BEGIN
    IO.Put (t); IO.Put (" "); IO.PutInt (i); IO.Put ("\n");
  END P;

PROCEDURE ByteField (u: U) =
  BEGIN
    u.c := 200;  u.d := -7;
    P ("c", u.c);  P ("d", u.d);
    INC (u.c, 5);
    P ("c'", u.c);
  END ByteField;

PROCEDURE BitFields (u: U) =
  BEGIN
    u.a := 5;
    u.b := 17;
    P ("a", u.a);
    P ("b", u.b);
    INC (u.a, 2);
    DEC (u.b, 3);
    WITH w = u.b DO w := w + 1;  P ("alias", w) END;
    P ("a'", u.a);
    P ("b'", u.b);
    P ("c again", u.c);
    P ("d again", u.d);
  END BitFields;

PROCEDURE Methods (u: U) =
  VAR p: PROCEDURE (u: U;  n: INTEGER): INTEGER := U.extra;
  BEGIN
    u.set (40);
    P ("get", u.get ());
    P ("extra", u.extra (2));
    P ("T.get", X.T.get (u));
    P ("U.get", U.get (u));
    P ("U.extra", U.extra (u, 3));
    P ("p", p (u, 4));
    P ("a after set", u.a);
  END Methods;

VAR u := NEW (U);
BEGIN
  ByteField (u);
  BitFields (u);
  Methods (u);
END Main.
