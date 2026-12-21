MODULE RTStackGrows;

PROCEDURE Downward () : BOOLEAN =
  VAR result := Get ();
  BEGIN
    <* ASSERT result = 1 OR result = -1 *>
    RETURN result = -1;
  END Downward;

BEGIN
  EVAL Get ();
  EVAL Downward ();
END RTStackGrows.
