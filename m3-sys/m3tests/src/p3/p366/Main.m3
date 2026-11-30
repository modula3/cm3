(* A variable of a fixed array type whose initial value is a named constant
   of an open array type.  The constant is represented with a dope; the
   variable is the fixed array, of its own size, holding the elements.
   (A global was allocated a dope's space and initialized with the dope, so
   it overlapped the next global and its elements were not the
   constant's.) *)
MODULE Main;
IMPORT IO, Fmt;

TYPE Row = ARRAY [0 .. 1] OF INTEGER;

CONST
  Names = ARRAY OF TEXT {"one", "two", "three"};
  Nums  = ARRAY OF INTEGER {1, 2, 3, 4, 5};
  Grid  = ARRAY OF ARRAY OF INTEGER {ARRAY OF INTEGER {1, 2},
                                     ARRAY OF INTEGER {3, 4},
                                     ARRAY OF INTEGER {5, 6}};
  Small = ARRAY [0 .. 1] OF INTEGER {7, 8};

VAR
  before := 11;
  names: ARRAY [0 .. 2] OF TEXT := Names;
  mid := Small;
  nums: ARRAY [1 .. 5] OF INTEGER := Nums;
  grid: ARRAY [0 .. 2] OF Row := Grid;
  after := 13;

PROCEDURE Show (tag: TEXT;  READONLY t: ARRAY OF TEXT;
                READONLY n: ARRAY OF INTEGER;
                READONLY g: ARRAY OF ARRAY OF INTEGER) =
  VAR s := 0;
  BEGIN
    IO.Put (tag & ":");
    FOR i := 0 TO LAST (t) DO IO.Put (" " & t[i]) END;
    FOR i := 0 TO LAST (n) DO s := 10 * s + n[i] END;
    IO.Put (" " & Fmt.Int (NUMBER (n)) & " " & Fmt.Int (s));
    s := 0;
    FOR i := 0 TO LAST (g) DO
      FOR j := 0 TO LAST (g[i]) DO s := 10 * s + g[i, j] END;
    END;
    IO.Put (" " & Fmt.Int (NUMBER (g)) & " " & Fmt.Int (s) & "\n");
  END Show;

PROCEDURE Local () =
  VAR
    b := 21;
    t: ARRAY [0 .. 2] OF TEXT := Names;
    n: ARRAY [1 .. 5] OF INTEGER := Nums;
    g: ARRAY [0 .. 2] OF Row := Grid;
    a := 23;
  BEGIN
    Show ("local", t, n, g);
    IO.Put ("around: " & Fmt.Int (b) & " " & Fmt.Int (a) & "\n");
  END Local;

BEGIN
  Show ("constant", Names, Nums, Grid);
  Show ("global", names, nums, grid);
  IO.Put ("around: " & Fmt.Int (before) & " " & Fmt.Int (mid[0]) & " "
          & Fmt.Int (mid[1]) & " " & Fmt.Int (after) & "\n");
  Local ();
  names[1] := "TWO";  nums[5] := 9;  grid[2, 1] := 0;
  Show ("changed", names, nums, grid);
  Show ("constant", Names, Nums, Grid);
END Main.
