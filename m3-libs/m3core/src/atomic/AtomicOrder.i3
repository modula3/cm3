(* Copyright (C) 2005, Purdue Research Foundation                  *)
(* All rights reserved.                                            *)
(* See the file COPYRIGHT-PURDUE for a full description.           *)

(* This experimental interface mirrors <stdatomic.h> in the proposed C1x
   standard: http://www.open-std.org/JTC1/SC22/wg14/www/docs/n1425.pdf *)

INTERFACE AtomicOrder;

TYPE
  T = { Relaxed, Release, Acquire, AcquireRelease, Sequential };
  (* "Relaxed": The operation does not order memory. The values are untorn,
                not read or written, byte-by-byte, bit-by-bit, or
                repeatedly, merged with neighbors, or open to use as temporaries.

     "Release": Performs a release operation on the affected memory locations,
     thus making regular memory writes visible to other threads through the
     variable to which it is applied.

     "Acquire": Performs an acquire operation on the affected memory
     locations, thus making regular memory writes in other threads released
     through the atomic variable to which it is applied, visible to the
     current thread.

     "AcquireRelease": The operation has both acquire and release semantics.

     "Sequential": The operation has both acquire and release semantics, and
     in addition, has sequentially-consistent operation ordering. *)

CONST Relaxed = T.Relaxed;
CONST Release = T.Release;
CONST Acquire = T.Acquire;
CONST AcquireRelease = T.AcquireRelease;
CONST Sequential = T.Sequential;

END AtomicOrder.
