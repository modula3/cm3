(* Assigning arrays when one side or both are open: the shapes are compared
   at run time, and a difference is a checked runtime error (2.3.1).  The
   check was made only when the right side was an array constructor. *)

MODULE Main;
IMPORT IO, RuntimeError;

TYPE
  F = ARRAY [0..2] OF INTEGER;
  V = ARRAY OF INTEGER;
  F2 = ARRAY [0..1] OF F;
  M = ARRAY OF V;
  MF = ARRAY OF F;

CONST
  C = F {1, 2, 3};
  CO = V {1, 2, 3, 4};

VAR
  f: F;  f2: F2;
  r5 := NEW (REF V, 5);  r3 := NEW (REF V, 3);  r2 := NEW (REF V, 2);
  m23 := NEW (REF M, 2, 3);  m24 := NEW (REF M, 2, 4);  m33 := NEW (REF M, 3, 3);
  mf2 := NEW (REF MF, 2);  mf3 := NEW (REF MF, 3);
  n := 3;

(* Shapes that match: no error. *)

PROCEDURE OkFixedOpen () = BEGIN f := r3^ END OkFixedOpen;
PROCEDURE OkOpenFixed () = BEGIN r3^ := f END OkOpenFixed;
PROCEDURE OkOpenOpen () = BEGIN r3^ := NEW (REF V, n)^ END OkOpenOpen;
PROCEDURE OkNamed () = BEGIN r3^ := C;  f := C END OkNamed;
PROCEDURE OkSub () =
  BEGIN SUBARRAY (r5^, 1, 3) := SUBARRAY (r5^, 2, n);  f := SUBARRAY (r5^, 0, 3) END OkSub;
PROCEDURE Ok2D () = BEGIN f2 := m23^;  m23^ := f2;  mf2^ := m23^;  m23^ := mf2^ END Ok2D;
PROCEDURE OkRow () = BEGIN f := m23[1];  m23[0] := f;  m23[1] := r3^ END OkRow;
PROCEDURE OkFormalIn (READONLY a: V;  VAR b: V) = BEGIN f := a;  b := f;  b := a END OkFormalIn;
PROCEDURE OkFormal () = BEGIN OkFormalIn (r3^, r3^) END OkFormal;
PROCEDURE RetOk (): F = BEGIN RETURN r3^ END RetOk;
PROCEDURE OkReturn () = BEGIN f := RetOk () END OkReturn;

(* Shapes that differ. *)

PROCEDURE FixedOpenLong () = BEGIN f := r5^ END FixedOpenLong;
PROCEDURE FixedOpenShort () = BEGIN f := r2^ END FixedOpenShort;
PROCEDURE OpenFixed () = BEGIN r5^ := f END OpenFixed;
PROCEDURE OpenOpen () = BEGIN r3^ := r5^ END OpenOpen;
PROCEDURE OpenOpenShort () = BEGIN r5^ := r3^ END OpenOpenShort;
PROCEDURE NamedFixed () = BEGIN r5^ := C END NamedFixed;
PROCEDURE NamedOpen () = BEGIN r5^ := CO END NamedOpen;
PROCEDURE Sub () = BEGIN SUBARRAY (r5^, 0, 2) := SUBARRAY (f, 0, n) END Sub;
PROCEDURE SubFixed () = BEGIN f := SUBARRAY (r5^, 0, n + 1) END SubFixed;
PROCEDURE Inner () = BEGIN f2 := m24^ END Inner;
PROCEDURE Outer () = BEGIN f2 := m33^ END Outer;
PROCEDURE Inner2 () = BEGIN m23^ := m24^ END Inner2;
PROCEDURE OuterMF () = BEGIN mf3^ := m23^ END OuterMF;
PROCEDURE InnerMF () = BEGIN mf2^ := m24^ END InnerMF;
PROCEDURE Row () = BEGIN f := m24[1] END Row;
PROCEDURE RowOpen () = BEGIN m23[0] := r5^ END RowOpen;
PROCEDURE FormalIn (READONLY a: V;  VAR b: V) = BEGIN b := a END FormalIn;
PROCEDURE Formal () = BEGIN FormalIn (r5^, r3^) END Formal;
PROCEDURE FormalFixedIn (READONLY a: V) = BEGIN f := a END FormalFixedIn;
PROCEDURE FormalFixed () = BEGIN FormalFixedIn (r5^) END FormalFixed;
PROCEDURE RetBad (): F = BEGIN RETURN r5^ END RetBad;
PROCEDURE Return () = BEGIN f := RetBad () END Return;

PROCEDURE Try (name: TEXT;  p: PROCEDURE ()) =
  BEGIN
    TRY
      p ();
      IO.Put (name & ": no error\n");
    EXCEPT RuntimeError.E (e) =>
      IO.Put (name & ": " & RuntimeError.Tag (e) & "\n");
    END;
  END Try;

BEGIN
  Try ("OkFixedOpen", OkFixedOpen);
  Try ("OkOpenFixed", OkOpenFixed);
  Try ("OkOpenOpen", OkOpenOpen);
  Try ("OkNamed", OkNamed);
  Try ("OkSub", OkSub);
  Try ("Ok2D", Ok2D);
  Try ("OkRow", OkRow);
  Try ("OkFormal", OkFormal);
  Try ("OkReturn", OkReturn);
  Try ("FixedOpenLong", FixedOpenLong);
  Try ("FixedOpenShort", FixedOpenShort);
  Try ("OpenFixed", OpenFixed);
  Try ("OpenOpen", OpenOpen);
  Try ("OpenOpenShort", OpenOpenShort);
  Try ("NamedFixed", NamedFixed);
  Try ("NamedOpen", NamedOpen);
  Try ("Sub", Sub);
  Try ("SubFixed", SubFixed);
  Try ("Inner", Inner);
  Try ("Outer", Outer);
  Try ("Inner2", Inner2);
  Try ("OuterMF", OuterMF);
  Try ("InnerMF", InnerMF);
  Try ("Row", Row);
  Try ("RowOpen", RowOpen);
  Try ("Formal", Formal);
  Try ("FormalFixed", FormalFixed);
  Try ("Return", Return);
END Main.
