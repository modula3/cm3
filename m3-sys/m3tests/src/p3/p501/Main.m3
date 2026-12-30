(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* A parameter named slot, with a local variable a: msir named the parameter
   and the variable's memory both "a.slot", and LLVM rejected the module. *)

MODULE Main;

IMPORT Test;

PROCEDURE ByValue (slot, n: INTEGER): INTEGER =
  VAR a := n * 2;
  BEGIN
    INC (a, slot);
    RETURN a;
  END ByValue;

PROCEDURE ByReference (VAR slot: INTEGER;  READONLY alias: TEXT): INTEGER =
  VAR a := 3;
  BEGIN
    INC (slot, a);
    WITH a = slot DO INC (a) END;
    IF alias # NIL THEN INC (a) END;
    RETURN a;
  END ByReference;

VAR x := 10;
BEGIN
  Test.checkI (ByValue (5, 7), 19);
  Test.checkI (ByReference (x, "t"), 4);
  Test.checkI (x, 14);
  Test.done ();
END Main.
