(* An inconsistent partial revelation is reported when the program starts,
   before any module body runs. *)
MODULE Main;
IMPORT IO, Op, OpPart;
VAR t: OpPart.S := Op.New ();
BEGIN
  IO.Put ("not reached: ");  IO.PutInt (t.x);  IO.Put ("\n");
END Main.
