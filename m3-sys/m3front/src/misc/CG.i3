(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: CG.i3                                                 *)
(* Last modified on Tue Jun 20 15:58:36 PDT 1995 by kalsow     *)
(*      modified on Tue May 25 14:29:03 PDT 1993 by muller     *)

INTERFACE CG;

IMPORT M3CG;

(*
What remains of the front end's veneer over M3CG: the M3CG types its
clients still name, and GCD.  The front end emits no M3CG; MSIRToM3CG
and MSIRToLLVM build the unit from its MSIR module.
*)

TYPE (* see M3CG for the interpretation of these types *)
  Type        = M3CG.Type;
  MType       = M3CG.MType;
  IType       = M3CG.IType;
  RType       = M3CG.RType;
  AType       = M3CG.AType;
  ZType       = M3CG.ZType;
  Sign        = M3CG.Sign;
  Name        = M3CG.Name;
  Var         = M3CG.Var;
  Proc        = M3CG.Proc;
  Offset      = M3CG.BitOffset;
  Size        = M3CG.BitSize;
  Alignment   = M3CG.Alignment;
  (* NOTE: Notwithstanding the comment at M3CG.Alignment, alignments
           this interface are in *bits*. *)
  TypeUID     = M3CG.TypeUID;
  Label       = M3CG.Label;
  Frequency   = M3CG.Frequency;
  Cmp         = M3CG.CompareOp;
  Cvt         = M3CG.ConvertOp;
  AtomicOp    = M3CG.AtomicOp;
  MemoryOrder = M3CG.MemoryOrder;
  RuntimeError = M3CG.RuntimeError;
  CallingConvention = M3CG.CallingConvention;

CONST (* see M3CG for the interpretation of these values *)
  No_label  = M3CG.No_label;

CONST (* see M3CG for the interpretation of these values *)
  Never  : Frequency = M3CG.Never;
  Maybe  : Frequency = M3CG.Maybe;
  Likely : Frequency = M3CG.Likely;
  Always : Frequency = M3CG.Always;

TYPE Val <: REFANY; (* a stack value: R-value or L-value *)

PROCEDURE GCD (a, b: INTEGER): INTEGER;
(* return the greatest x that divides both a and b. *)

END CG.
