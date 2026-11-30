(* LOOPHOLE between a structure and an address-like scalar of its size (a
   one-word record and ADDRESS).  Both are addresses on the code generator's
   stack, the structure as where it is and the scalar as its value, so the
   LOOPHOLE was taken for a no-op: a record's address was its bits as an
   ADDRESS, and a pointer's target was its bits as a record. *)
UNSAFE MODULE Main;
IMPORT IO, Fmt;
TYPE
  R1 = RECORD x: INTEGER END;
  A1 = ARRAY [0 .. 0] OF INTEGER;
  RP = RECORD p: ADDRESS END;
VAR
  target: INTEGER := 16_1234;
  a: ADDRESS := ADR (target);
  r: R1;  arr: A1;  rp: RP;  b: ADDRESS;  ref: REF INTEGER;
PROCEDURE P (t: TEXT;  ok: BOOLEAN) =
  BEGIN
    IO.Put (t & ": " & Fmt.Bool (ok) & "\n");
  END P;
PROCEDURE FA (): ADDRESS = BEGIN RETURN a END FA;
PROCEDURE FR (): R1 = BEGIN RETURN R1 {16_5678} END FR;
BEGIN
  (* a scalar seen as a structure *)
  P ("designator as record", LOOPHOLE (LOOPHOLE (a, R1).x, ADDRESS) = a);
  P ("designator as array", LOOPHOLE (LOOPHOLE (a, A1)[0], ADDRESS) = a);
  P ("value as record", LOOPHOLE (LOOPHOLE (FA (), R1).x, ADDRESS) = a);
  P ("value as array", LOOPHOLE (LOOPHOLE (FA (), A1)[0], ADDRESS) = a);
  r := LOOPHOLE (a, R1);
  P ("assigned record", LOOPHOLE (r.x, ADDRESS) = a);
  r := LOOPHOLE (FA (), R1);
  P ("assigned record from value", LOOPHOLE (r.x, ADDRESS) = a);
  (* a structure seen as a scalar *)
  r.x := 16_5678;
  b := LOOPHOLE (r, ADDRESS);
  P ("record as address", LOOPHOLE (b, INTEGER) = 16_5678);
  P ("not its address", b # ADR (r));
  arr[0] := 16_9ABC;
  b := LOOPHOLE (arr, ADDRESS);
  P ("array as address", LOOPHOLE (b, INTEGER) = 16_9ABC);
  b := LOOPHOLE (FR (), ADDRESS);
  P ("record value as address", LOOPHOLE (b, INTEGER) = 16_5678);
  rp.p := a;
  P ("wrapped pointer", LOOPHOLE (rp, ADDRESS) = a);
  P ("wrapped pointer target", LOOPHOLE (LOOPHOLE (rp, ADDRESS), UNTRACED REF INTEGER)^ = 16_1234);
  ref := LOOPHOLE (R1 {0}, REF INTEGER);
  P ("record as reference", ref = NIL);
  (* same kinds either side: unchanged *)
  P ("record as record", LOOPHOLE (r, RP).p = LOOPHOLE (16_5678, ADDRESS));
  P ("address as integer", LOOPHOLE (a, INTEGER) = LOOPHOLE (ADR (target), INTEGER));
END Main.
