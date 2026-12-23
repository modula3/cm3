(* Copyright (C) 1995, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* Last modified on Thu May  4 09:11:40 PDT 1995 by kalsow     *)
(*      modified on Thu Jun 25 18:20:47 PDT 1992 by muller     *)

UNSAFE INTERFACE RTStackC;
FROM RTStack IMPORT Closure, Frame;

(* In practise, Closure is a nested function in Modula-3 and this layer
* glues that to C that does not know how to call it.
*)
TYPE FlatCallback = PROCEDURE (closure: Closure; frame: Frame);

(* Call closure with current frame.
* Internal to RTStack.CallWithCurrentFrame to deal with closures.
*)
<*EXTERNAL "RTStackC__CallWithCurrentFrame"*>
PROCEDURE CallWithCurrentFrame (closure: Closure; flatCallback: FlatCallback);

END RTStackC.
