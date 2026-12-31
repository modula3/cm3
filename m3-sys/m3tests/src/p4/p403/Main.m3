(* LOOPHOLE between two integer types of one size, narrower than a word,
   one with negative values and one without: the result is the same bits,
   so it is the value of the result type that has them.  -2 in eight bits
   is 16_FE, which as a [0 .. 255] is 254.

   The value was taken as it stood on the evaluation stack, where an
   integer is a whole word, extended as its own type extends it.  So -2
   LOOPHOLEd to BITS 8 FOR [0 .. 255] was -2, and 254 LOOPHOLEd to
   BITS 8 FOR [-128 .. 127] was 254: values the result types do not
   have. *)
UNSAFE MODULE Main;
IMPORT IO, Fmt;

TYPE
  Int8   = BITS 8 FOR [-128 .. 127];
  Card8  = BITS 8 FOR [0 .. 255];
  Int16  = BITS 16 FOR [-32768 .. 32767];
  Card16 = BITS 16 FOR [0 .. 65535];
  S8     = [-128 .. 127];
  C8     = [0 .. 255];

VAR
  i8: Int8 := -2;      c8: Card8 := 254;
  i16: Int16 := -2;    c16: Card16 := 65534;
  s8: S8 := -3;        u8: C8 := 253;
  ch := '\377';        n := 0;

PROCEDURE P (t: TEXT;  i: INTEGER) =
  BEGIN
    IO.Put (t & " " & Fmt.Int (i) & "\n");
  END P;

PROCEDURE F8 (): Int8 =
  BEGIN
    RETURN -4 + n;
  END F8;

PROCEDURE G16 (): Card16 =
  BEGIN
    RETURN 65532 + n;
  END G16;

BEGIN
  (* variables *)
  P ("i8->c8",   LOOPHOLE (i8, Card8));    P ("c8->i8",   LOOPHOLE (c8, Int8));
  P ("i16->c16", LOOPHOLE (i16, Card16));  P ("c16->i16", LOOPHOLE (c16, Int16));
  (* subranges that are not packed *)
  P ("s8->u8",   LOOPHOLE (s8, C8));       P ("u8->s8",   LOOPHOLE (u8, S8));
  (* an enumeration *)
  P ("char->i8", LOOPHOLE (ch, Int8));     P ("i8->char", ORD (LOOPHOLE (i8, CHAR)));
  (* values that are not designators *)
  P ("F8->c8",   LOOPHOLE (F8 (), Card8)); P ("G16->i16", LOOPHOLE (G16 (), Int16));
  (* nothing to do: both with negative values, both without *)
  P ("i8->s8",   LOOPHOLE (i8, S8));       P ("c8->u8",   LOOPHOLE (c8, C8));
END Main.
