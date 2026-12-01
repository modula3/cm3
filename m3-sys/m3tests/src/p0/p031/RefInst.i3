(* ----------------------------------------------------------------------1- *)
(* File RefInst.i3 for Modula3 compiler test p031                           *)
(* Copyright 2017, Rodney M. Bates.                                         *)
(* rodney.m.bates@acm.org                                                   *)
(* Licensed under the MIT license.                                          *)
(* ----------------------------------------------------------------------2- *)

INTERFACE RefInst

; TYPE ParamTyp1 = REFANY
(* Not BITS BITSIZE ( ParamTyp1 ) FOR ParamTyp1, as for the other types:
   BITS cannot be applied to a type that is or contains a traced reference
   (a CM3 restriction; m3tests e043). *)
; TYPE ParamTyp2 = ParamTyp1
; CONST Name = "Reference"

; VAR Val1 : ParamTyp1  
; VAR Val2 : ParamTyp1 

; END RefInst
. 
