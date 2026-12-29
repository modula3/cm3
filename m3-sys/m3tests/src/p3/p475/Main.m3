(* The elements of a set constructor, and of IN's left operand, are range
   checked as they were computed, before they are narrowed to an index into
   the set: S {257} with S = SET OF [0..7] is an error and not S {1}, and an
   element above LAST (the index type's bytes) is no error. *)

MODULE Main;

IMPORT IO, Fmt;

TYPE
  Small = SET OF [0..7];         (* elements narrower than the index *)
  High  = SET OF [125..132];
  Neg   = SET OF [-3..4];
  Wide  = SET OF [0..70];
  Short = SET OF [0..15];

VAR
  small: Small;  high: High;  neg: Neg;  wide: Wide;  short: Short;

PROCEDURE Id (i: INTEGER): INTEGER = BEGIN RETURN i END Id;

PROCEDURE Small257 () = BEGIN small := Small {Id (257)} END Small257;
PROCEDURE Small8   () = BEGIN small := Small {Id (8)} END Small8;
PROCEDURE SmallM1  () = BEGIN small := Small {Id (-1)} END SmallM1;
PROCEDURE SmallR   () = BEGIN small := Small {Id (1) .. Id (258)} END SmallR;
PROCEDURE SmallOk  () = BEGIN small := Small {Id (1), Id (3) .. Id (5)} END SmallOk;
PROCEDURE High130  () = BEGIN high := High {Id (130)} END High130;
PROCEDURE HighR    () = BEGIN high := High {Id (126) .. Id (132)} END HighR;
PROCEDURE High124  () = BEGIN high := High {Id (124)} END High124;
PROCEDURE High386  () = BEGIN high := High {Id (386)} END High386;
PROCEDURE NegOk    () = BEGIN neg := Neg {Id (-3), Id (4)} END NegOk;
PROCEDURE Neg253   () = BEGIN neg := Neg {Id (253)} END Neg253;
PROCEDURE Wide1000 () = BEGIN wide := Wide {Id (1000)} END Wide1000;
PROCEDURE Wide256  () = BEGIN wide := Wide {Id (256 + 70)} END Wide256;
PROCEDURE WideOk   () = BEGIN wide := Wide {Id (70), Id (60) .. Id (65)} END WideOk;
PROCEDURE Short64K () = BEGIN short := Short {Id (65537)} END Short64K;

PROCEDURE Try (name: TEXT;  p: PROCEDURE ()) =
  BEGIN
    TRY p () EXCEPT ELSE <*NOWARN*> IO.Put (name & ": range fault\n");  RETURN END;
    IO.Put (name & ": ok\n");
  END Try;

BEGIN
  Try ("Small {257}", Small257);
  Try ("Small {8}", Small8);
  Try ("Small {-1}", SmallM1);
  Try ("Small {1..258}", SmallR);
  Try ("Small {1, 3..5}", SmallOk);
  <*ASSERT small = Small {1, 3, 4, 5} *>
  Try ("High {130}", High130);
  <*ASSERT high = High {130} AND 130 IN high AND NOT 129 IN high*>
  Try ("High {126..132}", HighR);
  <*ASSERT high = High {126 .. 132} *>
  Try ("High {124}", High124);
  Try ("High {386}", High386);
  Try ("Neg {-3, 4}", NegOk);
  <*ASSERT neg = Neg {-3, 4} *>
  Try ("Neg {253}", Neg253);
  Try ("Wide {1000}", Wide1000);
  Try ("Wide {326}", Wide256);
  Try ("Wide {70, 60..65}", WideOk);
  <*ASSERT wide = Wide {60 .. 65, 70} *>
  Try ("Short {65537}", Short64K);
  IO.Put (Fmt.Bool (Id (257) IN Small {1}) & " " & Fmt.Bool (Id (386) IN high)
          & " " & Fmt.Bool (Id (256 + 60) IN wide) & "\n");
END Main.
