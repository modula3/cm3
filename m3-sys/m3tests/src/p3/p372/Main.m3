(* A DEBUG pragma in a nested procedure that names variables of the
   procedure around it, and names them nowhere else.  The pragma's
   condition and messages capture them as any statement's expressions do. *)
MODULE Main;
IMPORT IO, Fmt;

PROCEDURE Outer (k: INTEGER) =
  VAR x := 5;  t := "outer text";  on := k > 0;

  PROCEDURE N () =
    BEGIN
      <*DEBUG "in N: " & t & " " & Fmt.Int (x) *>
      IO.Put ("N done\n");
    END N;

  PROCEDURE Cond () =
    BEGIN
      <*DEBUG on, "condition holds, k = " & Fmt.Int (k) *>
      IO.Put ("Cond done\n");
    END Cond;

  PROCEDURE Deep () =
    PROCEDURE Inner () =
      BEGIN
        <*DEBUG "in Inner: " & Fmt.Int (x + k) *>
      END Inner;
    BEGIN
      Inner ();
      IO.Put ("Deep done\n");
    END Deep;

  BEGIN
    N ();
    x := 6;  t := "changed";
    N ();
    Cond ();
    Deep ();
  END Outer;

BEGIN
  Outer (1);
  Outer (0);
END Main.
