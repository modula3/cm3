(* The collector scans each thread's stack and registers conservatively:
   a word there that refers into a page keeps that page's objects where
   they are.  For the thread that collects, the registers are saved into
   a buffer on its stack, which the stack scan reads a pointer at a time,
   at pointer-aligned addresses.  If the buffer is not pointer-aligned
   (Darwin's sigjmp_buf is an array of int), each saved register straddles
   two of the words read, and a reference held only in a callee-saved
   register is missed: the collector moves the object, and the register
   refers to the old copy.

   Each round makes an object that the global g refers to, so that the
   collector keeps it and may move it, and calls Collect through XR.Hold,
   which keeps the object's address only in a callee-saved register
   across the call.  The collector must see that register and leave the
   object in place: XR.Hold's result must still be g.  The object is
   allocated after a large filler, on a page of its own, and the stack
   below is cleared before the call, so that no other word refers to its
   page. *)

UNSAFE MODULE Main;

IMPORT IO, Fmt, RTCollector, XR;

CONST Rounds = 16;  Fill = 25000;

TYPE
  Obj = REF RECORD v: INTEGER END;
  Filler = REF ARRAY OF INTEGER;

VAR
  g: Obj;
  junk: Filler;

PROCEDURE Make (i: INTEGER) =
  BEGIN
    junk := NEW (Filler, Fill);
    g := NEW (Obj, v := i);
    junk := NIL;
  END Make;

PROCEDURE Collect () =
  BEGIN
    RTCollector.Collect ();
  END Collect;

PROCEDURE Round (i: INTEGER): BOOLEAN =
  (* TRUE if the object moved under the register *)
  VAR held: ADDRESS;
  BEGIN
    Make (i);
    XR.Scrub ();
    held := XR.Hold (ADR (g), Collect);
    RETURN held # LOOPHOLE (g, ADDRESS);
  END Round;

VAR moved := 0;

BEGIN
  FOR i := 1 TO Rounds DO
    XR.Scrub ();
    IF Round (i) THEN INC (moved) END;
  END;
  IO.Put (Fmt.Int (moved) & " moved\n");
END Main.
