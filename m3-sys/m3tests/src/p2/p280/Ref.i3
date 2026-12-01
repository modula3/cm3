INTERFACE Ref 

; IMPORT Word 

(* Parameterizing values: *)

(* Used in instantiation of Modes: *)
; CONST Label = "Ref"
; TYPE Referent = INTEGER
; TYPE MainType = REF Referent
; CONST BitCt = BITSIZE ( MainType )
(* Not BITS BitCt FOR MainType, as for the other types: BITS cannot be
   applied to a type that is or contains a traced reference (a CM3
   restriction; m3tests e043).  The type that differs from MainType and
   is assignable to and from it is here a supertype of it. *)
; TYPE ShortType = REFANY
; TYPE BytesType = REFANY
; CONST DoPacked = FALSE  
; CONST IsArray = FALSE

; VAR Val1 , Val2 , NondesigVal1 : MainType 

; PROCEDURE Equal ( Left , Right : MainType ) : BOOLEAN 

; PROCEDURE Image ( Val : MainType ) : TEXT 

(* Internal: *)

; CONST PadBits = BITSIZE ( MainType )
; CONST PadLast = Word . RightShift ( - 1 , BITSIZE ( Word . T ) - PadBits + 1 )
; CONST PadFirst = - PadLast - 1 
; TYPE PadType = BITS PadBits FOR [ PadFirst .. PadLast ] 

; END Ref
.
