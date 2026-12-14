(* Copyright 1996-2000 Critical Mass, Inc. All rights reserved.    *)
(* See file COPYRIGHT-CMASS for details. *)

INTERFACE Makefile;

IMPORT TextTextTbl, Wr, Thread, Quake;

PROCEDURE ScanCommandLine () : TextTextTbl.T RAISES {Wr.Failure, Thread.Alerted};
(* Scan the command line arguments to determine the major mode
   we're operating in, and note any requested help or version information.
   Return a set of pre-defined values for the quake evaluation.
*)

PROCEDURE InfoRequested (): BOOLEAN;
(* Did the command line ask for help or version information
   ("-?", "-help", "-version" or "-config")?  If so, the caller
   evaluates the configuration file as for a build, with the
   command-line definitions, then calls "PrintInfo". *)

PROCEDURE StartInfo (mach: Quake.Machine;  config: TEXT);
(* Print the version header, up to the host, before "config"
   is evaluated in "mach". *)

PROCEDURE PrintInfo (target: TEXT);
(* Print the target the configuration file chose, then any requested
   help, and exit. *)

PROCEDURE Build (src_dir: TEXT): TEXT;
(* Create and return the name of an m3makefile based on
   the command line arguments, the existing m3makefile,
   and the contents of the source directory. *)

END Makefile.
