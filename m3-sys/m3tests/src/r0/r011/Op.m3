(* The full revelation, which does not make T a subtype of OpPart.S.
   This module does not import OpPart, so the compiler never sees both. *)
MODULE Op;
REVEAL T = BRANDED "r011.T" OBJECT y: INTEGER END;
PROCEDURE New (): T = BEGIN RETURN NEW (T) END New;
BEGIN
END Op.
