(* A NIL dereference is reported in the procedure that makes it.  A method
   call loads the object's method suite through the reference.  Through
   MSIRToC unoptimised that load was a call to a helper (m3_ld_ADDRESS,
   MSIR-design O24 decision 2), so the fault's pc fell outside Call and the
   report named whichever procedure the helper was laid out after (First,
   with clang), or none (gcc).  The pc line is compared without its
   addresses (NormalizePCLines in the m3tests m3makefile). *)
MODULE Main;

TYPE T = OBJECT METHODS m (): INTEGER END;

VAR t: T := NIL;

PROCEDURE M (<*UNUSED*> self: T): INTEGER =
  BEGIN
    RETURN 1;
  END M;

(* a procedure before Call that also loads a method suite *)
PROCEDURE First (x: T): INTEGER =
  BEGIN
    RETURN x.m ();
  END First;

PROCEDURE Call (x: T): INTEGER =
  BEGIN
    RETURN x.m ();
  END Call;

BEGIN
  EVAL First (NEW (T, m := M));
  EVAL Call (t);
END Main.
