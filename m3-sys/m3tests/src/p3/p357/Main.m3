(* An integer type packed into more bits than it needs, as the element of
   an array: BITS 16 FOR [-100 .. 100].  The C back end gave the packed
   type its base's C type, one byte, so the array's C type was too small
   for what was stored in it. *)

MODULE Main;
IMPORT IO, Fmt;

TYPE
  Small = [-100 .. 100];
  P16 = BITS 16 FOR Small;
  P32 = BITS 32 FOR Small;
  P64 = BITS 64 FOR Small;
  Color = {Red, Green, Blue};
  C16 = BITS 16 FOR Color;
  B32 = BITS 32 FOR BOOLEAN;
  A16 = ARRAY [5..7] OF P16;
  R = RECORD before: INTEGER;  a: A16;  c: ARRAY [0..2] OF C16;  after: INTEGER END;

VAR
  sm: Small := -5;
  g16: ARRAY [0..3] OF P16;
  guard1 := 16_1111;
  g32: ARRAY [0..2] OF P32;
  guard2 := 16_2222;

PROCEDURE Locals () =
  VAR
    before := 16_3333;
    a := A16 {sm, -sm, sm * 2};
    mid := 16_4444;
    b: ARRAY [0..2] OF P32;
    c: ARRAY [0..2] OF C16;
    d: ARRAY [0..1] OF B32;
    e: ARRAY [0..1] OF P64;
    after := 16_5555;
  BEGIN
    FOR i := 0 TO 2 DO b[i] := sm * (i + 1);  c[i] := VAL (i, Color) END;
    d[0] := TRUE;  d[1] := FALSE;  e[0] := sm;  e[1] := -sm;
    IO.Put ("a: " & Fmt.Int (a[5]) & " " & Fmt.Int (a[6]) & " " & Fmt.Int (a[7]) & "\n");
    IO.Put ("b: " & Fmt.Int (b[0]) & " " & Fmt.Int (b[1]) & " " & Fmt.Int (b[2]) & "\n");
    IO.Put ("c: " & Fmt.Int (ORD (c[0])) & Fmt.Int (ORD (c[1])) & Fmt.Int (ORD (c[2])) & "\n");
    IO.Put ("d: " & Fmt.Bool (d[0]) & Fmt.Bool (d[1]) & "  e: " & Fmt.Int (e[0] + e[1]) & "\n");
    IO.Put ("sizes: " & Fmt.Int (BYTESIZE (a)) & " " & Fmt.Int (BYTESIZE (b)) & " "
            & Fmt.Int (BYTESIZE (c)) & " " & Fmt.Int (BYTESIZE (d)) & " "
            & Fmt.Int (BYTESIZE (e)) & "\n");
    IO.Put ("neighbours: " & Fmt.Unsigned (before) & " " & Fmt.Unsigned (mid) & " "
            & Fmt.Unsigned (after) & "\n");
  END Locals;

PROCEDURE Fields () =
  VAR r: R;  x := NEW (REF R);
  BEGIN
    r.before := 16_6666;  r.after := 16_7777;
    r.a := A16 {sm, sm + 1, sm + 2};
    FOR i := 0 TO 2 DO r.c[i] := VAL (2 - i, Color) END;
    x^ := r;
    IO.Put ("record: " & Fmt.Unsigned (x.before) & " " & Fmt.Int (x.a[5]) & " "
            & Fmt.Int (x.a[7]) & " " & Fmt.Int (ORD (x.c[0])) & Fmt.Int (ORD (x.c[2]))
            & " " & Fmt.Unsigned (x.after) & "\n");
  END Fields;

BEGIN
  FOR i := 0 TO 3 DO g16[i] := sm - i END;
  FOR i := 0 TO 2 DO g32[i] := sm + i END;
  Locals ();
  Fields ();
  IO.Put ("globals: " & Fmt.Int (g16[0]) & " " & Fmt.Int (g16[3]) & " " & Fmt.Unsigned (guard1)
          & " " & Fmt.Int (g32[0]) & " " & Fmt.Int (g32[2]) & " " & Fmt.Unsigned (guard2) & "\n");
END Main.
