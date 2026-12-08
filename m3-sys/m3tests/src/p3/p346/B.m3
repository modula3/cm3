MODULE B;
IMPORT A;
VAR creator_g := NewCreator ();  atom_g := 0;
PROCEDURE NewId (<*UNUSED*> c: A.Creator; <*UNUSED*> n: INTEGER): A.Id =
  BEGIN INC (atom_g); RETURN NEW (T, atom := atom_g) END NewId;
PROCEDURE NewCreator (): A.Creator =
  TYPE C = A.Creator OBJECT OVERRIDES new := NewId END;
  BEGIN RETURN NEW (C) END NewCreator;
PROCEDURE Make (): T = BEGIN RETURN A.Make (creator_g, 0) END Make;
BEGIN END B.
