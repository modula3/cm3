(* Equality of closures: two are equal if they are of one nested procedure
   and of one activation of the procedure it is declared in.  The cases
   p376 does not have: a nested procedure that captures nothing, in two
   activations; closures built in the parent, in a sibling and in a
   procedure nested deeper; an inner procedure that uses only the
   variables of the outermost, from two activations of the middle one;
   procedures declared in an inner block and in a block of the module's
   body.  Comparing the code alone is not enough: two activations give
   two closures of one procedure that are not equal, and closures of one
   activation built at different depths must be equal. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE PP = PROCEDURE (i: INTEGER): INTEGER;
     PV = PROCEDURE ();

VAR bad := 0;  g := 5;

PROCEDURE Chk (what: TEXT;  got, want: BOOLEAN) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got " & Fmt.Bool (got) & " want " & Fmt.Bool (want) & "\n");
    END;
  END Chk;

PROCEDURE ChkI (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got " & Fmt.Int (got) & " want " & Fmt.Int (want) & "\n");
    END;
  END ChkI;

PROCEDURE Eq (x, y: PP): BOOLEAN = BEGIN RETURN x = y END Eq;
PROCEDURE Ne (x, y: PP): BOOLEAN = BEGIN RETURN x # y END Ne;
PROCEDURE EqV (x, y: PV): BOOLEAN = BEGIN RETURN x = y END EqV;
PROCEDURE Top (i: INTEGER): INTEGER = BEGIN RETURN i END Top;
PROCEDURE Call (p: PP;  i: INTEGER): INTEGER = BEGIN RETURN p (i) END Call;

(* a nested procedure that captures nothing, in two activations *)
PROCEDURE NoCap (outer: PV;  depth: INTEGER) =
  PROCEDURE N () = BEGIN INC (g) END N;
  BEGIN
    IF depth = 0 THEN
      Chk ("nocap same", EqV (N, N), TRUE);
      NoCap (N, 1);
    ELSE
      Chk ("nocap two", EqV (outer, N), FALSE);
      Chk ("nocap two'", EqV (N, outer), FALSE);
      Chk ("nocap outer", EqV (outer, outer), TRUE);
      outer ();  N ();
    END;
  END NoCap;

(* closures built in the parent, in a sibling and in a deeper procedure *)
PROCEDURE Places (k: INTEGER) =
  VAR v := k;  w := 0;
  PROCEDURE N (i: INTEGER): INTEGER = BEGIN INC (w);  RETURN i + v END N;
  PROCEDURE M (i: INTEGER): INTEGER = BEGIN RETURN i - v END M;
  PROCEDURE Sib (x: PP) =
    PROCEDURE Deep (y: PP) =
      BEGIN
        Chk ("deep N", Eq (y, N), TRUE);  Chk ("deep M", Eq (y, M), FALSE);
        Chk ("deep N'", Eq (N, N), TRUE);  Chk ("deep ne", Ne (N, M), TRUE);
        ChkI ("deep call", Call (N, 1) + Call (y, 2) + N (3), 6 + 3 * k);
      END Deep;
    BEGIN
      Chk ("sib N", Eq (x, N), TRUE);  Chk ("sib M", Eq (x, M), FALSE);
      Chk ("sib top", Eq (x, Top), FALSE);  Chk ("sib nil", Eq (x, NIL), FALSE);
      Deep (x);  Deep (N);
    END Sib;
  BEGIN
    Sib (N);
    Chk ("par", Eq (N, N), TRUE);  Chk ("par M", Eq (N, M), FALSE);
    ChkI ("w", w, 6);
    ChkI ("calls", Call (N, 10) + Call (M, 10), 20);
  END Places;

(* two levels: closures of an inner procedure from two activations of the
   middle one, in one activation of the outer *)
PROCEDURE Levels () =
  VAR a := 100;  saved: ARRAY [0 .. 1] OF INTEGER;
  PROCEDURE Mid (outer: PP;  depth: INTEGER) =
    VAR b := depth;
    PROCEDURE In (i: INTEGER): INTEGER = BEGIN RETURN i + a END In;    (* uses only Levels' *)
    PROCEDURE In2 (i: INTEGER): INTEGER = BEGIN RETURN i + a + b END In2;
    BEGIN
      IF depth = 0 THEN
        Mid (In, 1);
        Mid (In2, 2);
      ELSIF depth = 1 THEN
        Chk ("lev In two", Eq (outer, In), FALSE);
        Chk ("lev In same", Eq (In, In), TRUE);
        saved[0] := Call (outer, 1) + Call (In, 1);
      ELSE
        Chk ("lev In2 two", Eq (outer, In2), FALSE);
        Chk ("lev In2 same", Eq (In2, In2), TRUE);
        Chk ("lev In/In2", Eq (In, In2), FALSE);
        saved[1] := Call (outer, 1) + Call (In2, 1);
      END;
    END Mid;
  BEGIN
    Mid (NIL, 0);
    ChkI ("lev s0", saved[0], 202);  ChkI ("lev s1", saved[1], 101 + 103);
  END Levels;

(* a procedure declared in an inner block, with locals of the block *)
PROCEDURE Blocks (n: INTEGER) =
  VAR sum := 0;
  BEGIN
    FOR r := 1 TO 2 DO
      VAR loc := n * r;
      PROCEDURE B (i: INTEGER): INTEGER = BEGIN RETURN i + loc END B;
      PROCEDURE B2 (i: INTEGER): INTEGER = BEGIN RETURN i * loc END B2;
      BEGIN
        Chk ("blk", Eq (B, B), TRUE);  Chk ("blk2", Eq (B, B2), FALSE);
        INC (sum, Call (B, 1) + Call (B2, 2));
      END;
    END;
    ChkI ("blk sum", sum, (1 + n) + 2 * n + (1 + 2 * n) + 4 * n);
  END Blocks;

BEGIN
  NoCap (NIL, 0);  ChkI ("g", g, 7);
  Places (7);
  Levels ();
  Blocks (3);
  VAR m := 4;
  PROCEDURE MB (i: INTEGER): INTEGER = BEGIN RETURN i + m END MB;
  BEGIN
    Chk ("main blk", Eq (MB, MB), TRUE);  Chk ("main top", Eq (MB, Top), FALSE);
    Chk ("top", Eq (Top, Top), TRUE);  Chk ("top nil", Eq (Top, NIL), FALSE);
    Chk ("nil", Eq (NIL, NIL), TRUE);  ChkI ("main call", Call (MB, 1), 5);
  END;
  IF bad = 0 THEN IO.Put ("ok\n") ELSE IO.Put (Fmt.Int (bad) & " bad\n") END;
END Main.
