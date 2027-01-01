(* Copyright (C) 2027 The Modula-3 contributors.  See COPYRIGHT. *)

INTERFACE M3CG_Once;

(* In a safe module a race may give a wrong value, and nothing worse
   (docs/notes/memory-model.md), so a value that passed a check must be the
   value that is then used.  But C, gcc and LLVM may load an ordinary variable
   again instead of keeping the value they loaded, as gcc does for some switch
   statements: the check and the use could then see different values.

   Mark finds the loads, from memory that another thread could write, of a
   value that is tested, itself or in a computation, and used again.  A back
   end then has to keep the values they load.  The loads themselves stay
   ordinary ones.

   A variable of a procedure's frame, and the result of a procedure, count as
   one value, whole records and arrays too: it is tested if it is tested
   anywhere, and holds all that is stored in it.  A call passes its arguments
   to the formals of the procedure, and its result back, since the back end
   may compile the procedure in line.  A procedure called through a variable
   may be any one whose address is taken. *)

IMPORT M3CG, M3CG_MultiPass;

TYPE
  Marks = REF ARRAY OF BOOLEAN;
  (* For each operation, by its index in the pass's data: what it loads must be
     kept.  It may be a load or a load_indirect, whose value it pushes; a copy
     or a copy_n; or the declare_param of a formal that is a structure passed by
     value, for the copy that the call makes. *)

PROCEDURE Mark (ops: M3CG_MultiPass.T): Marks;
(* ops must have seen its end_unit. *)

PROCEDURE New (child: M3CG.T): M3CG.T;
(* A code generator that passes each operation on to child, all of them at
   end_unit, and uses the operation once to keep what the marked ones load. *)

END M3CG_Once.
