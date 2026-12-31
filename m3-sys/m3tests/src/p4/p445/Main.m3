(* Stores into LONGREAL variables of interfaces from a library.  A module
   reaches such a variable through the import link of its interface, a
   pointer in the module's global data.  Where an address is 4 bytes and
   LONGREAL is 8-aligned (I386_NT since #1662), the front end took the
   address it loaded from a link to be aligned only as far as the link's
   own offset was: 4-aligned for a link at an offset of 4 MOD 8.  A store
   into a LONGREAL of that interface was then an internal error, "unaligned
   partial-word store_indirect, type=LReel s/a=64/32" (#1717).

   An interface compiled earlier by the same cm3 process hid it, so the
   interfaces here are m3core's, compiled elsewhere.  Their links are 12
   bytes and next to each other, so one of the two is at 4 MOD 8.  The
   stores put back the values they read. *)

MODULE Main;
IMPORT IO, IEEESpecial, Time;

VAR grain, inf: LONGREAL;
BEGIN
  grain := Time.Grain;
  inf := IEEESpecial.LongPosInf;
  Time.Grain := grain;
  IEEESpecial.LongPosInf := inf;
  IF Time.Grain = grain AND IEEESpecial.LongPosInf = inf
     AND grain > 0.0D0 AND inf > 1.0D308 THEN
    IO.Put ("OK\n");
  ELSE
    IO.Put ("FAILED\n");
  END;
END Main.
