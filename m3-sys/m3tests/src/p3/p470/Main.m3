(* Integers narrower than a register passed to and returned from C, in
   both directions: to C functions, from Modula-3 procedures C calls, and
   as the arguments C passes them.  Where the target's C convention makes
   the caller extend an argument (x86-64 and Apple arm64 below 32 bits,
   s390x below 64) or the callee its result, C trusts it, so each value is
   read from memory, where a load may leave other upper bits.  The C side
   is compiled with optimisation (Test.common's -O3 under MSIR's LLVM
   lowering), where C relies on the extension.  The C functions return
   long long, so that an unsigned int's value fits on 32-bit targets too. *)

MODULE Main;
IMPORT XN, Ctypes, IO, Fmt;

VAR
  gsc: Ctypes.signed_char := -1;
  guc: Ctypes.unsigned_char := 255;
  gss: Ctypes.short := -2;
  gus: Ctypes.unsigned_short := 65534;
  gsi: Ctypes.int := -3;
  gui: Ctypes.unsigned_int := 16_FFFFFFFD;
  gbo := TRUE;
  gch := '\377';
  fails := 0;

PROCEDURE Check (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (fails);
      IO.Put (what & ": " & Fmt.Int (got) & ", expected " & Fmt.Int (want) & "\n");
    END;
  END Check;

PROCEDURE CheckL (what: TEXT;  got, want: LONGINT) =
  BEGIN
    IF got # want THEN
      INC (fails);
      IO.Put (what & ": " & Fmt.LongInt (got) & ", expected " & Fmt.LongInt (want) & "\n");
    END;
  END CheckL;

PROCEDURE Sc (): Ctypes.signed_char = BEGIN RETURN gsc END Sc;
PROCEDURE Uc (): Ctypes.unsigned_char = BEGIN RETURN guc END Uc;
PROCEDURE Ss (): Ctypes.short = BEGIN RETURN gss END Ss;
PROCEDURE Us (): Ctypes.unsigned_short = BEGIN RETURN gus END Us;
PROCEDURE Si (): Ctypes.int = BEGIN RETURN gsi END Si;
PROCEDURE Ui (): Ctypes.unsigned_int = BEGIN RETURN gui END Ui;
PROCEDURE Bo (): BOOLEAN = BEGIN RETURN gbo END Bo;
PROCEDURE Ch (): CHAR = BEGIN RETURN gch END Ch;

PROCEDURE Args (a: Ctypes.signed_char;  b: Ctypes.unsigned_char;
                c: Ctypes.short;  d: Ctypes.unsigned_short;
                e: Ctypes.int;  f: Ctypes.unsigned_int;
                g: BOOLEAN;  h: CHAR): Ctypes.long =
  BEGIN
    Check ("signed char from C", a, -4);
    Check ("unsigned char from C", b, 252);
    Check ("short from C", c, -400);
    Check ("unsigned short from C", d, 65000);
    Check ("int from C", e, -70000);
    Check ("unsigned int from C", f, 16_EE6B2800);  (* 4000000000 *)
    Check ("BOOLEAN from C", ORD (g), 1);
    Check ("CHAR from C", ORD (h), ORD ('q'));
    RETURN a + b + c + d + e;
  END Args;

BEGIN
  CheckL ("signed char to C", XN.sc (gsc), -1L);
  CheckL ("unsigned char to C", XN.uc (guc), 255L);
  CheckL ("short to C", XN.ss (gss), -2L);
  CheckL ("unsigned short to C", XN.us (gus), 65534L);
  CheckL ("int to C", XN.si (gsi), -3L);
  CheckL ("unsigned int to C", XN.ui (gui), 16_FFFFFFFDL);
  CheckL ("BOOLEAN to C", XN.bo (gbo), 1L);
  CheckL ("CHAR to C", XN.ch (gch), 255L);
  CheckL ("signed char result to C", XN.csc (Sc), -1L);
  CheckL ("unsigned char result to C", XN.cuc (Uc), 255L);
  CheckL ("short result to C", XN.css (Ss), -2L);
  CheckL ("unsigned short result to C", XN.cus (Us), 65534L);
  CheckL ("int result to C", XN.csi (Si), -3L);
  CheckL ("unsigned int result to C", XN.cui (Ui), 16_FFFFFFFDL);
  CheckL ("BOOLEAN result to C", XN.cbo (Bo), 1L);
  CheckL ("CHAR result to C", XN.cch (Ch), 255L);
  CheckL ("arguments from C", XN.args (Args), VAL (-4 + 252 - 400 + 65000 - 70000, LONGINT));
  Check ("int result from C", XN.rsi (-5), -5);
  Check ("signed char result from C", XN.rsc (-6), -6);
  IF fails = 0 THEN IO.Put ("OK\n") ELSE IO.Put (Fmt.Int (fails) & " failed\n") END;
END Main.
