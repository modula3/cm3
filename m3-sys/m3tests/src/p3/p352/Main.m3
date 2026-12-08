(* A nested procedure's use of the variables of the procedures around it.
   Whatever a nested procedure does with such a variable it does to the
   variable itself: the variable can change while the nested procedure, or
   a closure of it, is live, and can be reached through its address. *)

UNSAFE MODULE Main;
IMPORT IO, Fmt, Word;

TYPE
  O = OBJECT METHODS
        get (k: INTEGER;  VAR v: INTEGER): BOOLEAN := Get;
        set (VAR v: INTEGER) := Set;
      END;
  Thunk = PROCEDURE ();
  Fn = PROCEDURE (): INTEGER;

PROCEDURE Get (<*UNUSED*> self: O;  k: INTEGER;  VAR v: INTEGER): BOOLEAN =
  BEGIN v := k + 5;  RETURN TRUE END Get;
PROCEDURE Set (<*UNUSED*> self: O;  VAR v: INTEGER) = BEGIN v := 8 END Set;
PROCEDURE Show (READONLY v: INTEGER): INTEGER = BEGIN RETURN v END Show;
PROCEDURE Apply (p: Thunk) = BEGIN p () END Apply;
PROCEDURE Call (p: Fn): INTEGER = BEGIN RETURN p () END Call;
PROCEDURE SetAndCall (p: Fn;  VAR v: INTEGER): INTEGER =
  BEGIN v := 7;  RETURN p () END SetAndCall;
PROCEDURE PokeAndCall (p: Fn;  a: UNTRACED REF INTEGER): INTEGER =
  BEGIN a^ := 7;  RETURN p () END PokeAndCall;
PROCEDURE Twice (p: Fn;  q: Thunk): INTEGER =
  VAR a := p ();  BEGIN q ();  RETURN 10 * a + p () END Twice;
PROCEDURE Sum3 (p: Fn;  VAR v: INTEGER): INTEGER =
  VAR t := 0;
  BEGIN FOR i := 1 TO 3 DO v := i;  INC (t, p ()) END;  RETURN t END Sum3;
PROCEDURE Second (p: Fn;  <*UNUSED*> k: INTEGER): INTEGER =
  BEGIN RETURN p () END Second;

PROCEDURE Put (name: TEXT;  n: INTEGER) =
  BEGIN IO.Put (name & " = " & Fmt.Int (n) & "\n") END Put;

(* The nested procedure needs the variable's address. *)

PROCEDURE MethodVar (e: O): INTEGER =
  VAR x := 1;
  PROCEDURE In () = BEGIN IF e = NIL OR e.get (3, x) THEN INC (x) END END In;
  BEGIN In ();  RETURN x END MethodVar;

PROCEDURE MethodStmt (e: O): INTEGER =
  VAR x := 1;
  PROCEDURE In () = BEGIN e.set (x) END In;
  BEGIN In ();  RETURN x END MethodStmt;

PROCEDURE Adr (): INTEGER =
  VAR x := 1;
  PROCEDURE In () = BEGIN LOOPHOLE (ADR (x), UNTRACED REF INTEGER)^ := 7 END In;
  BEGIN In ();  RETURN x END Adr;

PROCEDURE WithAlias (): INTEGER =
  VAR x := 1;  c: CHAR := 'a';
  PROCEDURE In () =
    BEGIN
      WITH w = x DO w := 6 END;
      WITH w = c DO w := 'e' END;
    END In;
  BEGIN In ();  RETURN x + ORD (c) - ORD ('a') END WithAlias;

PROCEDURE WithRead (): INTEGER =
  VAR x := 3;
  PROCEDURE In (): INTEGER = BEGIN WITH w = x DO RETURN w + 1 END END In;
  BEGIN RETURN In () END WithRead;

PROCEDURE LoopholeStore (): INTEGER =
  VAR x := 1;
  PROCEDURE In () = BEGIN LOOPHOLE (x, Word.T) := 5 END In;
  BEGIN In ();  RETURN x END LoopholeStore;

PROCEDURE LoopholeRead (): INTEGER =
  TYPE Bits32 = BITS 32 FOR [0 .. 16_7FFFFFFF];
  VAR r: REAL := 1.0;
  PROCEDURE In (): INTEGER =
    BEGIN RETURN Word.RightShift (LOOPHOLE (r, Bits32), 23) END In;
  BEGIN RETURN In () END LoopholeRead;

PROCEDURE ReadonlyActual (n: INTEGER): INTEGER =
  VAR t := 0;
  BEGIN
    FOR i := 1 TO n DO
      WITH w = 10 * i DO
        VAR
          PROCEDURE In (): INTEGER =
            BEGIN RETURN Show (i) + Show (w) + Show (n) END In;
        BEGIN
          INC (t, Call (In) + In ());
        END;
      END;
    END;
    RETURN t;
  END ReadonlyActual;

(* The variable changes while a nested procedure that only reads it is
   live. *)

PROCEDURE ViaParameter (): INTEGER =
  VAR x := 1;
  PROCEDURE Bump () = BEGIN INC (x) END Bump;
  PROCEDURE In (p: Thunk): INTEGER = BEGIN p ();  RETURN x END In;
  BEGIN RETURN In (Bump) END ViaParameter;

PROCEDURE ViaVarFormal (): INTEGER =
  VAR x := 1;
  PROCEDURE In (VAR y: INTEGER): INTEGER = BEGIN y := 5;  RETURN x END In;
  BEGIN RETURN In (x) END ViaVarFormal;

PROCEDURE ClosureThenVar (): INTEGER =
  VAR x := 1;
  PROCEDURE In (): INTEGER = BEGIN RETURN x END In;
  BEGIN RETURN SetAndCall (In, x) END ClosureThenVar;

PROCEDURE ClosureThenAdr (): INTEGER =
  VAR x := 1;
  PROCEDURE In (): INTEGER = BEGIN RETURN x END In;
  BEGIN RETURN PokeAndCall (In, ADR (x)) END ClosureThenAdr;

PROCEDURE SiblingWrites (): INTEGER =
  VAR x := 1;
  PROCEDURE In (): INTEGER = BEGIN RETURN x END In;
  PROCEDURE Bump () = BEGIN x := 5 END Bump;
  BEGIN RETURN Twice (In, Bump) END SiblingWrites;

PROCEDURE Loop (): INTEGER =
  VAR x := 100;  c: CHAR := 'a';
  PROCEDURE In (): INTEGER = BEGIN RETURN x + ORD (c) - ORD ('a') END In;
  BEGIN RETURN Sum3 (In, x) END Loop;

PROCEDURE LaterArgument (): INTEGER =
  VAR x := 1;
  PROCEDURE In (): INTEGER = BEGIN RETURN x END In;
  PROCEDURE Set9 (): INTEGER = BEGIN x := 9;  RETURN 0 END Set9;
  BEGIN RETURN Second (In, Set9 ()) END LaterArgument;

PROCEDURE Deep (): INTEGER =
  VAR x := 1;
  PROCEDURE Mid (): INTEGER =
    PROCEDURE Rd (): INTEGER = BEGIN RETURN x END Rd;
    VAR a: INTEGER;
    BEGIN Apply (Wr);  a := x;  RETURN 10 * a + Rd () END Mid;
  PROCEDURE Wr () = BEGIN x := 4 END Wr;
  BEGIN RETURN Mid () END Deep;

(* A reads x and calls B, B reads x and calls C, ...; only D writes it. *)
PROCEDURE Chain (): INTEGER =
  VAR x := 1;
  PROCEDURE A (): INTEGER = VAR a := x;  BEGIN RETURN 1000 * a + B () END A;
  PROCEDURE B (): INTEGER = VAR a := x;  BEGIN RETURN 100 * a + C () END B;
  PROCEDURE C (): INTEGER = VAR a := x;  BEGIN D ();  RETURN 10 * a + x END C;
  PROCEDURE D () = BEGIN INC (x) END D;
  BEGIN RETURN A () END Chain;

BEGIN
  Put ("MethodVar", MethodVar (NEW (O)));
  Put ("MethodStmt", MethodStmt (NEW (O)));
  Put ("Adr", Adr ());
  Put ("WithAlias", WithAlias ());
  Put ("WithRead", WithRead ());
  Put ("LoopholeStore", LoopholeStore ());
  Put ("LoopholeRead", LoopholeRead ());
  Put ("ReadonlyActual", ReadonlyActual (3));
  Put ("ViaParameter", ViaParameter ());
  Put ("ViaVarFormal", ViaVarFormal ());
  Put ("ClosureThenVar", ClosureThenVar ());
  Put ("ClosureThenAdr", ClosureThenAdr ());
  Put ("SiblingWrites", SiblingWrites ());
  Put ("Loop", Loop ());
  Put ("LaterArgument", LaterArgument ());
  Put ("Deep", Deep ());
  Put ("Chain", Chain ());
END Main.
