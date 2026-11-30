(* Equality of an array constructor of an open array type with an open
   array, a fixed array or another constructor.  The constructor is compared
   as an open array, through its dope; it was represented as a fixed array
   with none, and the comparison took its first elements for one. *)
MODULE Main;
IMPORT IO;
TYPE
  OA = ARRAY OF INTEGER;
  O2 = ARRAY OF ARRAY OF INTEGER;
  F4 = ARRAY [0 .. 3] OF INTEGER;
CONST K = OA {1, 2, 3, 4};
VAR
  n := 2;
  r := NEW (REF OA, 4);
  m := NEW (REF O2, 2, 3);
  f := F4 {1, 2, 3, 4};
PROCEDURE Y (v: BOOLEAN) = BEGIN IF v THEN IO.Put ("T") ELSE IO.Put ("F") END END Y;
PROCEDURE Eq (READONLY a, b: OA): BOOLEAN = BEGIN RETURN a = b END Eq;
BEGIN
  FOR i := 0 TO 3 DO r[i] := i + 1 END;
  FOR i := 0 TO 1 DO FOR j := 0 TO 2 DO m[i, j] := 1 + 3 * i + j END END;
  Y (OA {1, 2, 3, 4} = r^);  Y (OA {1, n, 3, 4} = r^);  Y (r^ = OA {1, n, 3, 4});
  Y (OA {1, n, 3} = r^);  Y (r^ = OA {1, n, 3, 5});  Y (OA {1, n, 3, 4} # r^);
  IO.Put (" ");
  Y (OA {1, n, 3, 4} = OA {1, 2, 3, n + 2});  Y (OA {1, n} = OA {1, n, 3});  Y (K = r^);  Y (K = OA {1, n, 3, 4});
  IO.Put (" ");
  Y (OA {1, n, 3, 4} = f);  Y (f = OA {1, n, 3, 5});  Y (Eq (OA {1, n, 3, 4}, r^));
  IO.Put (" ");
  Y (O2 {OA {1, n, 3}, OA {4, 5, 6}} = m^);  Y (m^ = O2 {OA {1, n, 3}, OA {4, 5, 7}});
  Y (O2 {OA {1, n, 3}} = m^);  Y (m[1] = OA {4, 5, 2 * n + 2});
  IO.Put ("\n");
END Main.
