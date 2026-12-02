(* A fixed array's rows are padded where their elements do not fill them:
   ARRAY [0 .. 2] OF BITS 4 FOR [0 .. 15] is 12 bits of elements and, as an
   element of another array, 16 bits.  The elements of an open array of
   open arrays are side by side, with no padding, through all its open
   dimensions.  So an array with padded rows is not laid out as the open
   array is, and was read and written as if it were: passed to a formal
   with more open dimensions, assigned to or from one, or compared with
   one, every row after the first was found in the wrong place, with no
   diagnostic.  Each such use is a CM3 restriction.

   The uses marked "legal" are not refused: rows that are not padded, and
   an open array whose elements are the same padded rows. *)
MODULE Main;

TYPE
  Nib  = BITS 4 FOR [0 .. 15];
  Row  = ARRAY [0 .. 2] OF Nib;
  Fix  = ARRAY [0 .. 1] OF Row;
  Row4 = ARRAY [0 .. 3] OF Nib;
  Fix4 = ARRAY [0 .. 1] OF Row4;
  Cube = ARRAY [0 .. 1] OF Fix;

VAR
  f, f2: Fix;
  g: Fix4;
  c: Cube;
  o := NEW (REF ARRAY OF ARRAY OF Nib, 2, 3);
  o4 := NEW (REF ARRAY OF ARRAY OF Nib, 2, 4);
  r := NEW (REF ARRAY OF Row, 2);
  b: BOOLEAN;

PROCEDURE RO (<*UNUSED*> READONLY m: ARRAY OF ARRAY OF Nib) = BEGIN END RO;
PROCEDURE Val (<*UNUSED*> m: ARRAY OF ARRAY OF Nib) = BEGIN END Val;
PROCEDURE Var (<*UNUSED*> VAR m: ARRAY OF ARRAY OF Nib) = BEGIN END Var;
PROCEDURE Rows (<*UNUSED*> VAR m: ARRAY OF Row) = BEGIN END Rows;
PROCEDURE RO3 (<*UNUSED*> READONLY m: ARRAY OF ARRAY OF ARRAY OF Nib) = BEGIN END RO3;

BEGIN
  RO (f);
  Val (f);
  Var (f);
  RO (r^);
  Val (r^);
  Var (r^);
  RO3 (c);
  o^ := f;
  f := o^;
  o^ := r^;
  b := o^ = f;
  b := f # o^;

  (* legal *)
  RO (g);  Val (g);  Var (g);  RO (o^);  Var (o^);
  Rows (f);  Rows (r^);
  o4^ := g;  g := o4^;  b := o4^ = g;
  r^ := f;  f := r^;  b := r^ = f;  f2 := f;  b := f = f2;
END Main.
