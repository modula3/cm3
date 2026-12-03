(* An array whose rows of elements under a byte are padded, against an
   open array of them, whose rows are not: compared, assigned and passed
   by value, each element by its own layout.  The CG walk could do none of
   these (#1522 made each an error); MSIR does them all.  A VAR or
   READONLY formal, which sees the actual's own storage, needs a strided
   dope (#1559) and is still an error. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  Nib = BITS 4 FOR [0 .. 15];
  Row = ARRAY [0 .. 2] OF Nib;      (* 12 bits of elements; 16 as an element *)
  Fix = ARRAY [0 .. 1] OF Row;      (* rows at bits 0 and 16 *)
  Opn = ARRAY OF ARRAY OF Nib;      (* rows at bits 0 and 12 *)
  Mid = ARRAY [0 .. 2] OF Row;      (* 48 bits *)
  Cub = ARRAY [0 .. 1] OF Mid;

VAR
  f, g: Fix;
  o := NEW (REF Opn, 2, 3);
  p := NEW (REF Opn, 2, 3);
  i := 1;
  c, d: Cub;
  o3 := NEW (REF ARRAY OF ARRAY OF ARRAY OF Nib, 2, 3, 3);

PROCEDURE Hex (READONLY a: Opn): TEXT =
  VAR t := "";
  BEGIN
    FOR r := 0 TO LAST (a) DO
      FOR c := 0 TO 2 DO t := t & Fmt.Int (a[r, c], 16) END;
    END;
    RETURN t;
  END Hex;

PROCEDURE HexF (READONLY a: Fix): TEXT =
  VAR t := "";
  BEGIN
    FOR r := 0 TO 1 DO FOR c := 0 TO 2 DO t := t & Fmt.Int (a[r][c], 16) END END;
    RETURN t;
  END HexF;

(* by value: the formal's own copy, in its own layout *)
PROCEDURE ValO (a: Opn): TEXT =
  BEGIN
    a[1, 0] := 15;                 (* the copy, not the actual *)
    RETURN Hex (a);
  END ValO;

PROCEDURE ValF (a: Fix): TEXT =
  BEGIN
    a[1][0] := 15;
    RETURN HexF (a);
  END ValF;

PROCEDURE Ret (READONLY a: Opn): Fix =
  BEGIN RETURN a END Ret;

PROCEDURE B (t: TEXT;  x: BOOLEAN) =
  BEGIN IO.Put (t & "=" & Fmt.Bool (x) & " ") END B;

BEGIN
  f := Fix {Row {1, 2, 3}, Row {4, 5, 6}};
  FOR r := 0 TO 1 DO FOR c := 0 TO 2 DO o[r, c] := 3 * r + c + 1 END END;

  (* equality, both ways round *)
  B ("eq", f = o^);  B ("eq'", o^ = f);  B ("ne", f # o^);
  o[1, 2] := 0;  B ("eq0", f = o^);  B ("ne0", o^ # f);  o[1, 2] := 6;
  IO.Put ("\n");

  (* assignment, both ways *)
  p^ := f;  IO.Put ("open:=fixed " & Hex (p^) & "\n");
  o[1, 1] := 9;  g := o^;  IO.Put ("fixed:=open " & HexF (g) & "\n");
  o[1, 1] := 5;
  VAR h: Fix := o^;  BEGIN IO.Put ("initial " & HexF (h) & "\n") END;
  IO.Put ("return " & HexF (Ret (o^)) & "\n");
  B ("after", g[i][1] = 9 AND p[i, 2] = 6);  IO.Put ("\n");

  (* by value, both ways *)
  IO.Put ("value fixed->open " & ValO (f) & " " & HexF (f) & "\n");
  IO.Put ("value open->fixed " & ValF (o^) & " " & Hex (o^) & "\n");

  (* three dimensions *)
  FOR x := 0 TO 1 DO FOR y := 0 TO 2 DO FOR z := 0 TO 2 DO
    c[x][y][z] := (9 * x + 3 * y + z) MOD 16
  END END END;
  o3^ := c;
  VAR t := "";
  BEGIN
    FOR x := 0 TO 1 DO FOR y := 0 TO 2 DO FOR z := 0 TO 2 DO
      t := t & Fmt.Int (o3[x, y, z], 16)
    END END END;
    IO.Put ("cube open:=fixed " & t & "\n");
  END;
  o3[1, 2, 2] := 0;  d := o3^;
  B ("cube eq", d = o3^);  B ("cube ne", c # o3^);  B ("cube elt", d[1][1][1] = c[1][1][1]);
  IO.Put ("\n");
END Main.
