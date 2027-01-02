(* Copyright (C) 1995, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* Last modified on Thu May  4 09:11:40 PDT 1995 by kalsow     *)
(*      modified on Thu Jun 25 18:20:47 PDT 1992 by muller     *)

UNSAFE MODULE RTStack;
IMPORT RTIO, RTParams, RTStack, RTUnwind;
VAR debug := FALSE;

(* Given config and code availability, decide what to do,
* favoring available code over config.
*)
PROCEDURE ResolveConfig (config:ConfigType): ConfigType =
VAR unwinder_present := RTUnwind.Present ();
    stack_walker_present := RTStack.Has_walker ();
    message := "";
BEGIN

  (* If config is specifically None (i.e. for test coverage), then None is the result. *)

  IF config = ConfigType.None THEN
    message := "config=none";
    config := ConfigType.None;

  (* If not None and there is only one walker, use it (presumably
  * slow/complex RTStack is acceptable, better than nothing, or will go away). *)

  ELSIF unwinder_present AND NOT stack_walker_present THEN
    message := "Unwind only one available";
    config := ConfigType.Unwind;
  ELSIF NOT unwinder_present AND stack_walker_present THEN
    message := "Stack only one available";
    config := ConfigType.Stack;

  (* If both walkers are operational, chose which is configured, and auto favors Unwind. *)

  ELSIF unwinder_present AND (config = ConfigType.Auto OR config = ConfigType.Unwind) THEN
    message := "Unwind config is auto or unwind";
    config := ConfigType.Unwind;
  ELSIF stack_walker_present AND (config = ConfigType.Auto OR config = ConfigType.Stack) THEN
    message := "Stack config is stack";
    config := ConfigType.Stack;

  (* If there are no operational walkers then None. *)

  ELSE
    message := "none available";
    config := ConfigType.None;
  END;
  IF debug THEN
    RTIO.Flush (); (* flush to help test automation, redirection RTIO, see untorn varying lines to ignore *)
    RTIO.PutText ("ResolveConfig:");
    RTIO.PutText (message);
    RTIO.PutText ("\n");
    RTIO.Flush ();
  END;
  RETURN config;
END ResolveConfig;

BEGIN
  debug := RTParams.IsPresent("debug");
END RTStack.
