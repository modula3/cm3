(* A variable declared without an initial value starts with an arbitrary
   value of its type (2.4.3), arbitrary but fixed: two reads agree, and a
   branch on it goes one way.  Where some bit pattern of its storage is not
   a value of its type (a reference, a subrange that does not fill it) the
   front end has always stored a value of the type.  Where every pattern
   is one (INTEGER, CHAR, a float), SRC stored nothing, since native code's
   uninitialised storage already holds a value.  It does not in C or LLVM:
   reading an automatic object that was never stored is undefined in C
   (M3C zeroes ordinary locals, but not the up-level variables nested
   procedures share), and an LLVM alloca that was never stored holds undef,
   so two reads may differ and a branch on it is undefined.  The front end
   now gives every local the value zero, cm3's choice, on every back end,
   where it is declared (so a block's local on every entry);
   RegEx.Compile ("") read such a CHAR (#1839).  Through MSIR the store is
   in MSIR, so every MSIR back end inherits it (MSIR-design, "Uninitialised
   locals"); before, through MSIRObj, the unoptimized procedures read
   whatever an earlier frame left and the optimized ones read values that
   disagreed with themselves.

   Checked, unoptimized and optimized: INTEGER, CHAR and LONGREAL locals,
   a returned local, a record and an array, a nested procedure's up-level
   variables (read only, and written) and its own local, a block's local
   on each entry, and a local read by an earlier initializer before its
   own. *)
MODULE Main;
IMPORT IO, Help, LocalsO0, LocalsO2;
BEGIN
  LocalsO0.Run ("unoptimized");
  LocalsO2.Run ("optimized");
  IF Help.fails = 0 THEN IO.Put ("ok\n") END;
END Main.
