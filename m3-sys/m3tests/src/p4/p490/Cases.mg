GENERIC MODULE Cases ();

(* A dereference that forms a designator and reads nothing, or reads it only
   after something else has happened. *)

IMPORT Child;

TYPE
  R = RECORD a, b: INTEGER END;
  O = OBJECT f: INTEGER END;
  NoFields = RECORD END;
  NoElements = ARRAY [1 .. 0] OF INTEGER;

VAR
  r   : REF R := NIL;
  u   : UNTRACED REF R := NIL;
  o   : O := NIL;
  v   : REF ARRAY OF INTEGER := NIL;
  f   : REF ARRAY [0 .. 9] OF INTEGER := NIL;
  nf  : REF NoFields := NIL;
  nf1 : NoFields;
  ne  : REF NoElements := NIL;
  ne1 : NoElements;
  a   : ADDRESS;
  sum := 0;
  two := 2;

(*----------------------------------------------------------------- WITH ---*)

PROCEDURE WithField () = BEGIN <*NOWARN*> WITH z = r.b DO Child.Passed () END END WithField;
PROCEDURE WithDeref () = BEGIN <*NOWARN*> WITH z = r^ DO Child.Passed () END END WithDeref;
PROCEDURE WithObject () = BEGIN <*NOWARN*> WITH z = o.f DO Child.Passed () END END WithObject;
PROCEDURE WithLater () =
  BEGIN WITH z = r.b DO Child.Passed ();  sum := sum + z END END WithLater;

(*------------------------------------------------------------- arguments ---*)

PROCEDURE NoUse (<*UNUSED*> VAR x: INTEGER) = BEGIN Child.Passed () END NoUse;
PROCEDURE Late (VAR x: INTEGER) = BEGIN Child.Passed ();  x := two END Late;
PROCEDURE NoRead (<*UNUSED*> READONLY x: R) = BEGIN Child.Passed () END NoRead;
PROCEDURE LateRead (READONLY x: R) = BEGIN Child.Passed ();  sum := x.a END LateRead;

PROCEDURE VarField () = BEGIN NoUse (r.b) END VarField;
PROCEDURE VarFieldLate () = BEGIN Late (r.b) END VarFieldLate;
PROCEDURE VarObject () = BEGIN NoUse (o.f) END VarObject;
PROCEDURE VarObjectLate () = BEGIN Late (o.f) END VarObjectLate;
PROCEDURE VarOpen () = BEGIN Late (v[0]) END VarOpen;
PROCEDURE VarFixed () = BEGIN Late (f[two]) END VarFixed;
PROCEDURE Readonly () = BEGIN NoRead (r^) END Readonly;
PROCEDURE ReadonlyLate () = BEGIN LateRead (r^) END ReadonlyLate;

(*---------------------------------------------------- ADR, SUBARRAY, sizes ---*)

PROCEDURE AdrField () = BEGIN a := ADR (r.b);  Child.Passed () END AdrField;
PROCEDURE AdrDeref () = BEGIN a := ADR (r^);  Child.Passed () END AdrDeref;
PROCEDURE AdrUntraced () = BEGIN a := ADR (u.b);  Child.Passed () END AdrUntraced;
PROCEDURE Subarray () =
  BEGIN <*NOWARN*> WITH s = SUBARRAY (v^, 0, 0) DO Child.Passed () END END Subarray;
PROCEDURE SubarrayFixed () =
  BEGIN <*NOWARN*> WITH s = SUBARRAY (f^, 0, 0) DO Child.Passed () END END SubarrayFixed;
PROCEDURE ToNoFields () = BEGIN nf^ := nf1;  Child.Passed () END ToNoFields;
PROCEDURE FromNoFields () = BEGIN nf1 := nf^;  Child.Passed () END FromNoFields;
PROCEDURE ToNoElements () = BEGIN ne^ := ne1;  Child.Passed () END ToNoElements;
PROCEDURE FromNoElements () = BEGIN ne1 := ne^;  Child.Passed () END FromNoElements;

PROCEDURE Run (n: TEXT) =
  BEGIN
    Child.Case (n, "WithField", WithField);
    Child.Case (n, "WithDeref", WithDeref);
    Child.Case (n, "WithObject", WithObject);
    Child.Case (n, "WithLater", WithLater);
    Child.Case (n, "VarField", VarField);
    Child.Case (n, "VarFieldLate", VarFieldLate);
    Child.Case (n, "VarObject", VarObject);
    Child.Case (n, "VarObjectLate", VarObjectLate);
    Child.Case (n, "VarOpen", VarOpen);
    Child.Case (n, "VarFixed", VarFixed);
    Child.Case (n, "Readonly", Readonly);
    Child.Case (n, "ReadonlyLate", ReadonlyLate);
    Child.Case (n, "AdrField", AdrField);
    Child.Case (n, "AdrDeref", AdrDeref);
    Child.Case (n, "AdrUntraced", AdrUntraced);
    Child.Case (n, "Subarray", Subarray);
    Child.Case (n, "SubarrayFixed", SubarrayFixed);
    Child.Case (n, "ToNoFields", ToNoFields);
    Child.Case (n, "FromNoFields", FromNoFields);
    Child.Case (n, "ToNoElements", ToNoElements);
    Child.Case (n, "FromNoElements", FromNoElements);
  END Run;

BEGIN
END Cases.
