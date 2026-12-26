(* Copyright (C) 1994, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* Last modified on Tue Sep 27 11:02:16 PDT 1994 by kalsow     *)

INTERFACE M3Backend;

IMPORT Wr, M3CG, M3ID;
IMPORT Target;

PROCEDURE Open (library (* or program *): TEXT;
                source_base_name (* lacks .m3 or .i3 *): M3ID.T;
                target_wr: Wr.T;
                target_base_name (* Has suffix*): TEXT;
                f_ir_name (* Has suffix .ic or .mc *): TEXT;
                backend_mode: Target.M3BackendMode_t;
                fromFront := TRUE
               ): M3CG.T;
(* With fromFront, the unit's M3CG comes from the front end, and, when
   MSIREmit.LowersM3CG (), Close lowers the unit's MSIR into the backend
   instead (D25 step 6a); otherwise (the generated main program) the
   caller's M3CG goes straight to the backend. *)

PROCEDURE Close (cg: M3CG.T;  ok := TRUE);

PROCEDURE NoMSIRC (name, unit: TEXT): BOOLEAN;
(* Does @M3nomsirc send the unit to M3C: @M3nomsirc with no list, or a list
   naming it, as unit ("Foo.m3", "Foo.i3") or as name ("Foo", for both)?
   Close asks it of each unit's MSIR module, wherever MSIRToC is selected;
   the Builder asks it of a unit's file before compiling it, to name the C
   file (plain C, O24 step 7d). *)

VAR typedC := FALSE;
(* After Close: whether MSIRToC wrote the unit's C (@M3msirc, M3_MSIRC).  Its C is
   typed and states its arithmetic, so the C compiler's own rules hold for
   it, and the Builder tells compile_c so (M3_C_TYPED; MSIR-design O24
   step 6). *)
(* ok: the front end compiled the unit without error.  If not, there is
   nothing to lower, and nothing more to report. *)

END M3Backend.
