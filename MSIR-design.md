# MSIR Design Spine

Running record of cross-cutting design decisions for the Modula-3 Semantic
IR. Companion to `MSIR.md` (which holds the strategic narrative for why we
are bypassing M3CG). This document captures *what we have decided* and
*what we have not yet decided*.

Format:

- **Axes** name the orthogonal concerns the IR must address coherently.
- **Decided** entries record commitments, with the reason and the practical
  consequence of holding to them.
- **Open** entries record questions deferred, with the latest we can defer
  them to.

Update on every walkthrough that forces a new commitment or surfaces a new
open question. If a decision turns out wrong, edit it in place and note
the rationale in the commit.

## Status

| Item                           | State                          |
| ------------------------------ | ------------------------------ |
| Type system kinds              | Pinned at low resolution       |
| Procedure / CFG / SSA shape    | Pinned                         |
| GC contract                    | Pinned (MVP)                   |
| EH contract                    | Implemented (D26, 2026-11-21): the front end builds exception scopes and never emits `invoke`/`landingpad`/`resume`; the EH lowering produces them for MSIRToLLVM, and MSIRToM3CG lowers the same scopes to `ex_stack` or `ex_frame`. |
| Module / init contract         | Pinned                         |
| Intrinsic surface              | Pinned for OBJECT/EH/opens/sets/RTTI; growing |
| Procedure attributes           | Pinned                         |
| Non-local control              | Pinned                         |
| Opacity / visibility           | Pinned (D21); not yet wired    |
| Verifier                       | Sketched (see A9 / D20)        |
| `m3-sys/msir` v0 package       | Built; ships; 181/181 LLVM link test checks; 286/288 p0/p1/p2 tests clean in MSIRObj mode (0 genuine abandons, 2 TIMEOUTs); smoke test 124/124 exit 0 |
| `m3-sys/m3middle` MSIRObj build | **Clean** — 50/50 object files produced, zero crashes, zero llc errors |
| **Uninitialised locals (2026-12-25)** | **On branch `msir-zeroinit`, for Tony.**  A variable declared without an initial value starts with an arbitrary value of its type, arbitrary but fixed.  SRC's front end stored a value only where some bit pattern of the storage is not a value of the type (`Type.InitCost` > 0: references, subranges that do not fill their storage) and left INTEGER, CHAR, floats and full-range words alone, since native code's uninitialised storage already holds a value.  An LLVM alloca that is never stored holds none: a load from it is `undef`, so two reads may differ and a branch on it is undefined (`freeze` per load does not help: each may choose differently).  C has the same rule (C11 6.3.2.1p2), which is why M3C stores `={0}` to every local and MSIRToC zeroes its scalar slots; MSIRToLLVM stored nothing.  Found by the std packages on ARM64_LINUX (O23 item 5: `RegEx.Compile ("")` read an unset CHAR, 16_94); at -O2 LLVM also folded `i = i` on such a local to FALSE.  *Where:* in MSIR, not MSIRToLLVM.  `Variable.AddLocal` already gave every aggregate local a value (zeroing non-solid ones and zero-cost solid ones) and every InitCost > 0 scalar its default; it now stores zero to the remaining scalar locals too, so every MSIR back end (MSIRToLLVM, MSIRToC, MSIRToM3CG) sees the same initialised local and none has to work out which slots need one (MSIRToLLVM could not tell a front-end-initialised slot from a bare one without an analysis of its own).  Not a variable its statement binds (FOR, WITH, TYPECASE, an exception's argument: `needs_init` FALSE), which it stores first; a variable with an initializer only if an earlier initializer reads it first (`ForceInit`, master's deferral, now zeroes a local before its language default).  Lambda-lifted nested procedures' locals and the up-level variables they capture (by value or by address) are AddLocal's like any other; there is no frame record.  Zero is cm3's choice; the store is at the declaration, so a block's local is zero on every entry, as SRC's defaults are (M3C's `={0}` runs once per call, so on the C path a block's local used to keep its value on re-entry).  MSIRToC's own zeroing of scalar slots stays, as it also covers compiler temporaries, and so does M3C's; on the MSIRToM3CG path the front end's store now repeats M3C's `={0}` (free at -O; at -O0 the sizes below).  Not done, for Tony: MSIRToC could leave its `= 0` to the front end for user variables if it could tell them from temporaries.  *Cost* (ARM64_DARWIN, `__text`): MSIRObj unoptimised m3core +1,948 bytes (+0.30%), libm3 +1,424 (+0.14%), cm3 +8,244 (+0.09%); with `opt -O2` +192, +404 and +1,712 (under 0.1%): DSE removes the stores but those to an address-taken local that escapes into a call, and the zero a phi now carries where one path was `undef` (`movi d9, #0` before a loop); 32 of m3core's 2,198 functions change.  Through C (MSIRToM3CG, M3C) m3core +1,860 (+0.18%) and libm3 +1,400 unoptimised, +12 and +28 bytes at -O.  Frames do not change (4 of m3core's 2,159 functions, +80 bytes in all), so O23 item 5's 2.2 times stack use is unrelated.  *Run time:* cm3 compiling m3front through MSIRObj (AMD64_LINUX, magpie, NUMA node 1, ten rounds each), the compiler's own front-end time (`-times`, "Modula-3 -> IL"): unoptimised best 9.68 s before, 9.43 s after; optimised 3.69 s and 3.80 s; the medians (13.2/12.4 s, 4.6/5.8 s) are noise from a busy machine.  No measurable difference.  *Test:* p472, the same procedures unoptimised and optimised (a generic module instantiated twice, `m3_optimize` per unit): INTEGER, CHAR and LONGREAL locals, a returned local, a record, an array, a nested procedure's up-level variables and own local, a block's local on each entry, a local read by an earlier initializer.  Before, through MSIRObj on ARM64_DARWIN: 9 failures unoptimised (what an earlier frame left) and 15 optimised (reads that disagree with themselves); through C, the block's local on re-entry.  After: none.  `RegEx.Compile ("")` with 0368f341b1's library fix reverted now compiles the empty pattern through MSIRObj at -O0 and -O2, as through C.  *Results:* ARM64_DARWIN m3tests C 616/620 and MSIRObj 619/620 (known failures only: p452 p495 r014 r015; p495), the LLVM link test 181/181.  AMD64_LINUX (magpie, msirv): m3tests C 616/620 and MSIRObj 619/620, known failures only; link test 181/181; no abandons; the `.m3x` files unchanged.  ARM64_LINUX (ermine, LLVM 22.1.8, the ladder from the d5.12.2 bootstrap): m3tests MSIRObj 619/620 (p495), fixpoint ir-1 = ir-2 = ir-3 (1,451 files); p472 before: 11 unoptimised and 15 optimised failures; the RegEx probe before: `\224` (16_94) optimised, `\245` unoptimised after a deep frame, now NUL in both.  msir CI on the branch: run 51790418883. |
| **LLVM target from the configuration (2026-12-23)** | **Done, on msir (O19; 607c5f9f92).**  `LLVM_TRIPLE` and `LLVM_DATALAYOUT` in the target's configuration, read into `Target` by the Builder; MSIREmit's three-target table is gone, and MSIRObj or MSIRAsm without a triple is a fatal error.  ARM64_DARWIN, AMD64_DARWIN and AMD64_LINUX keep their strings (IR byte-identical, 1,231 units); ARM64_LINUX, AMD64_FREEBSD and S390X_LINUX gain LLVM 22's.  `check-llvm-target.sh` checks a configuration against the installed LLVM, in each ladder job.  ARM64_LINUX natively (ermine): the ladder, m3tests MSIRObj 615/616 (p495) and C 612/616, both known only; new advisory ARM64_LINUX ladder job.  ARM64_DARWIN: m3tests MSIRObj 615/616 and C 612/616, known only; LLVM link test 181/181.  AMD64_FREEBSD and S390X_LINUX cross-compiled (m3core) through `llc` and `opt -O2`; S390X's two byte-order faults are in O23's table (fixed 2026-12-24: the *MSIRToLLVM byte order* row). |
| **Big-endian (2026-12-21)** | **On msir since 2026-12-21.** MSIRBuilder's packed fields follow the target's byte order as CG's do (D27, *Big-endian*): on a big-endian target a field's most significant bit comes first and a byte's first bit is its top one.  Little-endian output unchanged (13 compiler packages byte-identical on AMD64_LINUX, C and MSIRObj).  New test p516.  LOOPHOLE of a value to a structure is stored at the value's own width (Swap's byte-order check failed on S390X).  S390X_LINUX through MSIR: IBM's s390x runner 610 tests, none failing (run 50675173096), as master's nightly; qemu-user (run 50675169136) master's known failures and p425 (msir's, not big-endian: a field store through a local's address was not volatile in M3C's setjmp procedures, #1638, and g++ 14 dropped it; fixed 2026-12-21, see *MSIRToM3CG: a local's parts as the local*). |
| **MSIRToLLVM byte order (2026-12-24)** | **Done, on msir (980de9be9e..da568131a7).**  MSIRToLLVM's memory follows `Target.endian` where it assumed a little-endian target (O23's S390X_LINUX row): a typecell's fingerprint (`FPHex`, the eight bytes in memory order, byte k at `MSIRLayout.OddIntShift (k, 8)`); a set wider than a word (an `iN` value, in memory its words with element 0 in word 0: on a big-endian target `Load`, `Store`, the global-initialiser constructor and a C call's buffers load and store it as a `<k x iW>` vector, reversed and cast, `EmitWideSetLoad`/`EmitWideSetStore`); an odd-width integer's constant (`LLWideMem`, its bytes in the target's order).  Little-endian IR unchanged (ARM64_DARWIN: m3core, libm3, m3middle and m3front, 1,231 units, the same bytes but for the install directory's name in five generic units; their objects likewise); m3tests C 612/616 and MSIRObj 615/616, known only; LLVM link test 181/181.  S390X_LINUX, cross-compiled with the big-endian refusal bypassed (scratch) and run under qemu-user: a probe of wide sets (constants, globals, records, the heap, C-built sets, LOOPHOLE, SUBARRAY, TextConv), odd-width fields, fingerprints and exceptions prints exactly what the C back end's build prints, with m3core and libm3 built through C and through MSIRObj alike; 607c5f9f92's MSIRToLLVM gets every set word-reversed, the fields' bytes and the fingerprints byte-reversed, and with C-built libraries crashes in TextConv.  The refusal stayed (O23) until the next row's branch. |
| **S390X through MSIRToLLVM (2026-12-24)** | **Done, on msir (d11bbf6b02..8ac0848f89).**  What O23's S390X_LINUX row still asked for is done, and MSIRToLLVM no longer refuses a big-endian target.  *The s390x C convention* (`MSIRCAbi`, `ABI.S390X`): a record of 1, 2, 4 or 8 bytes by value in a general register as an integer of its size (`noext`), unless its only member, through nested records but not an array, is a float or a double (then a floating-point register); any other record by reference to a caller's copy; every record result through `sret`; checked against clang 22 and 23 for `s390x-linux-gnu`.  *Narrow integers, every target* (`MSIRCAbi.Extension`): MSIR passes and returns integers at their own width (`i1`, `i8`, `i16`, `i32`), not widened as M3CG's stack is, and MSIRToLLVM stated no extension; now every definition, declaration and call, direct or through a procedure value, carries `signext`/`zeroext` from the MSIR type's signedness wherever clang puts them for the same C prototype: below 32 bits on x86-64 (Linux, Darwin, FreeBSD) and Apple arm64, below 64 on s390x (`int` too), never on AArch64 Linux.  A latent bug on ARM64_DARWIN: a `signed char` or `short` loaded from memory reached an optimised C function as 255 for -1, and a Modula-3 procedure returned one to C unextended (p470, C side at -O3: four checks failed before).  On s390x every `int` argument and result needed it: with the compiler before (its refusal bypassed), p470 fails 15 of its 19 checks there and p471 is refused at compile time.  Found the same way in MSIRToM3CG: an unsigned parameter or result (CHAR, `unsigned char`, `unsigned short`, `unsigned int`) was declared signed to M3C, so C sign-extended it (six of p470's checks failed under the C back end at -O3; master's passes); `SigType` now declares W8, W16, W32 unsigned.  What remained, MSIRToC's own signatures (`SigInt` declared every integer signed), is done too (2026-12-25, branch `msirc-unsigned`; O24 step 6): an integer narrower than INTEGER is declared at its own signedness, and p470 through MSIRToC at -O3 passes.  *ex_stack for MSIRObj only* (Tony, 2026-12-24): S390X_LINUX's configuration asks for the stack walker when the back end is MSIRObj or MSIRAsm, before its includes, and links through g++; C stays ex_frame; m3core then builds `ex_stack/` and `unwind_walker/`.  `LLVM_DATALAYOUT` stays LLVM 22's (no `-S64`), the version msir.yml pins; the new CI job runs `check-llvm-target.sh` against it.  *Little-endian:* ARM64_DARWIN's MSIRObj IR differs from msir's only by those attributes (527 of 1,231 units of m3core, libm3, m3middle, m3front; `zeroext i1` 10,231 times, `zeroext i8` 3,185, `zeroext i16` 600, `signext i8` 456, `signext i16` 6); AMD64_LINUX's likewise (500 of 1,179 units), its C by the unsigned declarations and, in 53 files, a parameter now loaded through a cast where its declared and loaded types differ in sign; AArch64 Linux's is unchanged by construction (`Extension` is None there, its record rules untouched).  m3tests: ARM64_DARWIN C 615/619 (p452 p495 r014 r015) and MSIRObj 618/619 (p495); AMD64_LINUX (magpie) the same; LLVM link test 181/181.  *S390X_LINUX*, cross-compiled on AMD64_LINUX (LLVM 22, s390x-linux-gnu-g++) and run under qemu-user: the C-interop tests p411, p426, p434, p454, p470, p471 and the byte-order probes print through MSIRObj what they print through C and what is expected; m3tests through MSIRObj 611/619 (984 s, 24 shards), through C 612/619, the difference p495, the rest qemu's thread-signal failures in both (p005 p006 p007 p442 p446, and p459 p461 added to the qemu lists); IR fixpoint: the compiler built for S390X through MSIRObj, run under qemu, compiles m3core, libm3, m3middle and m3front (1,231 units) to the same LLVM IR as the cross compiler.  New: p470, p471, `S390X_LINUX-msir-qemu`, and an advisory msir.yml job (`ci-s390x-qemu.sh`; run on magpie in the cross image from the d5.12.3 release: m3tests 689 s, only the list's eight). |
| **CI: master's targets through MSIR (2026-12-20)** | **D25 step 9's CI prerequisite, on msir since 2026-12-21 (`862040a2f0`).** `msir.yml` calls master's own per-target workflows, as `integration.yml` does, each with the new input `known-failures: msircg` (lists `<TARGET>-msircg`, `-msircg-<backend>`, with master's `-O2` and `-qemu` suffixes; the lists mirror master's, with master's comments) and the Windows ones with `advisory: true`; it keeps the MSIRObj ladder and MSIRToC on ex_frame, and drops the `m3cg` and `m3cg-windows` jobs, whose targets those workflows cover with a larger build (`all`, not `upgrade`).  master's scheduled targets (AMD64_FREEBSD, S390X_LINUX under qemu-user, the AMD64_LINUX tools, the release dry run) and its nightly S390X_LINUX on IBM's runner run only by hand (`workflow_dispatch`, input `jobs`).  **Pass through MSIR:** AMD64_LINUX c, gcc, llvm, c -O2, c -O2 clang; ARM64_LINUX c; AMD64_DARWIN c; ARM64_DARWIN c; I386_LINUX c, gcc; I386_NT c, integrated; AMD64_MINGW c; AMD64_FREEBSD c; the AMD64_LINUX tools (m3gdb, m3pp); the release dry run (its two builds, and every distribution verified by building its bootstrap on its own target, all eight); the ladders and MSIRToC (runs 50622588791 at `5ef9cfb058` and 50620980448).  **Failed until 2026-12-21:** AMD64_NT c and ARM64_NT c (cm3 overflowed the Windows main thread's stack in `Builder.GetLibraries.Recurse` building obliqlib3D: that recursion was as deep as the unit list, and MSIRToM3CG's frame for it was about four times the CG walk's at -O0, 592 bytes to 144 on ARM64_DARWIN, from one local per spilled value and the captured variables passed as parameters).  Both pass since `msir-stack` (run 50655649508: m3tests 605/609, the four known failures p452 p495 r014 r015, master's own lists), after MSIRToM3CG's slot reuse and an iterative `GetLibraries` (see the *MSIRToM3CG slot reuse* row), and gate from 2026-12-21; I386_NT and AMD64_MINGW stay advisory, as on master.  **Fail:** S390X_LINUX, under qemu and natively (big-endian: `InsertBitField`, `ExtractRawBits` and `PackConstBits` lay a packed field's bytes out little-endian, while a whole-byte field at a byte offset is also read and written with a natural load or store, so a `BITS 32 FOR` field that `NEW` initializes byte by byte reads back byte-reversed: m3linker's `Mx.TypeName` in `NEW (Mx.Revelation, lhs := ...)`, and the bootstrap cm3 stops in m3core with "missing opaque object info", TextClass's revelation recorded as `7465f850 62472f7e` for `50f86574 7e2f4762`; the fix in the lowering D27 foresees; **fixed on msir 2026-12-21** (S390X native run 50706731723: 610 tests, 0 failing), see the *Big-endian* row).  The llvm back end needed MSIRToM3CG and M3CG_LLVM fixes (a type named only once declared; file scope for a type named before any procedure; a placeholder for ReportFault until `set_runtime_proc`; no dummy return after a terminator; a revelation only of a declared type), and its list is master's less p387 (passes: D15) plus p426 and p454 (records by value to C, msir's own tests: they fail as p411 does on master, since M3CG_LLVM passes records by address, #1539, whatever M3CG it is given).  Also fixed: msir's `m3overrides`, `CMakeLists.txt` and root `m3overrides` entry (cross bootstraps and the release build), `check-type-uids.py` calling msir's body procedures as binders, coverage's `basename` under clang++, and ARM64_DARWIN's MSIRObj default overriding concierge's `cm3.cfg` (so its c job had tested MSIRObj against C-built libraries, where p005 and p040 crashed at -O3 with LLVM 22 and 23 alike: m3core's register save for the collector, a `sigjmp_buf` only 4-aligned on Darwin, hid a reference held in a callee-saved register; fixed in `ThreadPThreadC.c`, a master bug). |
| **MSIRToM3CG slot reuse (2026-12-21)** | **On msir since 2026-12-21.**  M3C ignores `free_temp` and gives every `declare_temp` a C local of its own, so the block-local temporaries MSIRToM3CG freed (6b.2's gate 1) were never shared on the C path, only by the integrated back end.  MSIRToM3CG now shares them itself (`MSIRToM3CG.m3`, "Slot reuse"): pools of procedure-wide locals, one per ZType and one per aggregate size and alignment; a block-local value takes a slot where it is defined and gives it back once the instruction that reads it last is generated (in the order of generation, as `PlanFrees` already computed); an instruction's scratch (an aggregate `Def`'s source, `PushWideConst`, the wide overflow checks) goes back after the outermost instruction generated in place, never while a call tree's code is still on the M3CG stack (M3C has not emitted it).  Values read in another block, block parameters, allocas and the EH locals keep locals of their own, so nothing live into a handler, into FINALLY code or across a setjmp's second return shares a slot, and #1638's volatile locals are as before.  No `declare_temp` or `free_temp` remains, so every back end sees the same frames.  *Why not a liveness allocator over the whole CFG:* block-local values are 97% of the temporaries (m3front: 27,193 of 28,081, `@M3msircgstats`), and sharing the other 3% needs MSIR's implicit EH edges (pads, `end_finally`'s continuations, re-raises to outer pads) made explicit; disproportionate now, and MSIRToC is the strategic C path.  *Measured* (ARM64_DARWIN, C mode, m3core, libm3, m3front and cm3, 5,639 procedures): temporaries 62,460 -> 26,978, their bytes 544,116 -> 228,016 (median per procedure 48 -> 32); -O0 frames 1,311,616 -> 966,880 bytes (median 144 -> 128, largest 8,448 -> 3,056); `GetLibraries.Recurse` 37 temporaries (296 bytes) -> 6 (48), frame 592 -> 352 (master's CG walk: 144).  M3C's output changes only in which local each temporary names and in their declarations (checked over m3core, libm3 and m3front's 1,179 C files: with the temporaries' names blanked and their declarations dropped the files agree, and each old temporary maps to one slot throughout).  What remains of Recurse's frame: its ten captured variables, each a parameter (lambda lifting, D15; one environment pointer is O16), and eight front-end temporaries (`%tN = alloca`, the results of AND and OR), which a block parameter would make SSA values.  Separately, `Builder.GetLibraries` (the same on master) visits the units from an array instead of recursing. |
| **MSIRToM3CG: a local's parts as the local (2026-12-21)** | **On msir since 2026-12-21.**  A scalar or odd-width load or store whose address is a constant offset into an alloca (`field.addr`, `ptr.add`, `array.elem_addr` at a constant index, nested to any depth, wholly inside the local) is generated as `load`/`store` of the local at that offset, as the CG walk accesses a field of a local record or an element at a constant index (`MSIRToM3CG.m3`, "Accesses to a part of a local": `AllocaPart`, `LocalAddrOperand`, `LocalPart`), not as `load_address`, `add_offset` and `load_indirect`/`store_indirect`.  *Why:* M3C makes every access to an automatic of a procedure that calls setjmp (ex_frame) volatile (#1638, `Var_Volatile`), but only an access it can see is to the variable; through an address it is a plain `*(T*)(off+(char*)&r)`.  g++ 14 on S390X_LINUX (msir CI's qemu job, debian:trixie) then deleted `r.b := r.b * 7 + n` before `Raise (n)` as dead (it is overwritten by `r.b := 0` after the call) and the handler read the old value: p425's Field=2 for 15.  Reproduced by compiling msir's C for p425 with that g++ at -O2 (the store before the call is gone; master's, `*(volatile INT64*)(8+(char*)&r)`, keeps it); not by gcc 13 or 15 or clang 22 on AMD64_LINUX under `M3_EX_FRAME`.  Under qemu, before the fix, a store to a nested field and to an element at a constant index were lost too (probe: Field, Nested and ConstIdx 2 for 15); a `WITH` of a local's field is now such an access too.  The address computation, now unread there, is not noted as a use (`ChooseDeferred`, `PlanFrees`), so it is dead and not generated unless something else reads it; a store into a part of a local pushes its value first (`FirstPushed`), so a call's result is left on the stack for it as for a whole local.  *Why not #1638's later step* (marking the locals live across a TRY in MSIR): M3CG has no volatile indirect access to mark them with, and M3C already makes every automatic volatile; what was missing was the variable in the access.  *Still through an address, in M3C as on master:* an element at a run-time index, an aggregate copy or zeroing (`copy`, `zero`), and master's `WITH` of a local's field (a pointer temporary).  In C11 terms each is a non-volatile access to a volatile object; none was lost by g++ 14 on s390x in the probes (the address comes from a volatile temporary, or a copy is a call), but a fix belongs in M3C (keep a volatile variable's address volatile through `add_offset`, `index_address` and the indirect ops) or comes with MSIRToC, whose accesses are typed lvalues of the slot.  *Measured* (AMD64_LINUX, C mode, M3CG of m3core, libm3, m3front): `load_indirect` 57,659 -> 55,331, `store_indirect` 20,778 -> 9,907, `load_address` 57,496 -> 44,694, `add_offset` 34,519 -> 26,202, `load` +1,277, `store` +10,217, locals -120; C 190.8 MB -> 188.9 MB; the C and M3CG of 47 units of m3core, 78 of libm3 and 180 of m3front change.  MSIRObj byte-identical.  *Verified:* p425 under qemu-user S390X_LINUX with g++ 14 passes (cross bootstrap on magpie, m3core and libm3 built under qemu, the test at -O2; Field=2 with the compiler before, the same run), and p425 is off `S390X_LINUX-msircg-qemu`; ARM64_DARWIN m3tests C 607/611 and MSIRObj 610/611, known only; LLVM link test 181/181; magpie (msirv) C 607/611 and MSIRObj 610/611, known only, no abandons; the c leg (whole tree, ci-m3cg 959 units lowered, none fallen back) and gcc leg known only; ex_frame (`M3_EX_FRAME`, -O) through M3C and through MSIRToC, gcc and clang, 611/611 and the EH test; stress (aj, exs, exs2, p447, C and MSIRObj, default and -O2) 9,680 runs, none failing. |
| **CI (2026-11-29)** | **All green (2026-11-29); supersedes the two rows below.** `.github/workflows/msir.yml` runs `ci-ladder.sh` from a clean d5.12.1 bootstrap on the three `ex_stack` targets (ARM64_DARWIN, AMD64_DARWIN, AMD64_LINUX: m3tests in MSIRObj and the three-stage IR fixpoint), and `ci-m3cg.sh` on I386_LINUX through MSIRToM3CG.  All four judge m3tests against `known-failures/<TARGET>-msir` (or `-msircg`), and all four lists are empty.  Earlier: run 44617989732 (`b13b4b26f9`, 2026-11-20) was the first all-green run, from d5.12.0. |
| **Clean re-validation (2026-11-19)** | **Superseded by the row above.** Fresh `ci-ladder.sh` runs on ARM64_DARWIN: m3tests under the stage-2 driver **290/292** before the master merge (p165 regression, stale e020 expected output); full three-stage IR fixpoint holds (1416/1416 `.mb`/`.ib` files). See *Merge from master (2026-11)*. |
| **Latest validation (2026-07-24)** | *Not reproducible from a clean build (see above).* **m3tests 292/292, 0 errors**, both with the C-backend driver and with the MSIR-built stage-2 driver, under live incremental + generational GC. Three-stage bootstrap reaches a fixpoint (see *Validation Ladder* below). Supersedes the 2026-07-14 "26 errors" figures in the rows below. Last run of the `msir` branch HEAD (`b28fd265c3`). |
| **Platform coverage**           | **CI on all three `ex_stack` targets, all green (2026-11-20); ARM64_LINUX advisory from O19 (2026-12-23), gating from 2026-12-25.** The x86_64 code-generation bugs found on the way are fixed (see *CI results on the x86_64 targets*). |
| **Front end decoupled from M3CG** | **Done (D25 step 6b, 2026-12-09, `07769b65a7`): no C walk and no `CG`; master's driver with MSIR's payload alone (D29).  See O17 and D25.**  Before that, largely done (2026-11-23 to 26): under D29 one driver with two payloads, not a separate MSIR walk: in MSIRObj the per-body C walk is off, the MSIR walk reaches master's entry points (`Type.Compile` and the rest), and the `.m3x` matches C's in every base package.  The step 6 rehearsal (C-only steps skipped) left nothing before step 6 (2026-11-29): MSIR's link information has every record C's does, and its extras are allowed (D37: the version stamps of static method suites, and repeated opaque-type records).  The imports MSIR was missing in nine std packages are examined (2026-11-29 progress entry): none is an MSIR omission, and one exposed a front-end bug on master (magic-offset notes cached across units).  The two link-note gaps it found are closed (rehearsed again 2026-11-29 at `8556e2d929`, in MSIRObj mode, with each C-only step switched off): mscheme's 61 units and http's 17 keep identical `.m3x` records with C's `Scope.InitValues` or `InitTypecell` skipped.  http's `RTHooks.CheckLoadTracedRef` came from C's needless barrier on a constant, which D30 removed.  The sgml crash found there was B33, fixed (rechecked 2026-11-29: every sgml unit compiles through MSIR).  See the 2026-11-26 progress entry. |
| **Code review and documentation** | **Done for the MSIR modules (2026-11-27); the front end waits for D25.**  Four reviews (MSIRToLLVM, MSIRToM3CG, MSIR, MSIRBuilder/MSIREmit) led to: a bug batch (`4a1fc240e0`: packed one-byte stores unmasked, code after RETURN/RAISE failing verification, helper-procedure context, source lines, unbound runtime hooks, MSIRToM3CG on 32-bit, proc_info symbols, unlowered ops; m3tests p332, p333); the D31 deletions (`aa912bbb1c`, 884 lines); and runtime constants from M3RT, shared helpers (DeclareMethod, FormalParam), stale comments, and an overview at the head of each module's interface with a section map in the large implementations.  MSIRChecks became MSIRRuntime.  Deferred, recorded here: (1) the EH exit logic MSIREH and MSIRToM3CG duplicate (scope queries, selector codes, the Finally exit walk) could be one shared module; (2) MSIRToM3CG recognises block copies and zeroing by the callee's name (memcpy, memmove, memset), a contract with MSIRBuilder a structural op would state; (3) MSIRToLLVM's DWARF type dedup can merge unrelated types by name and field count, and silently caps large types; (4) the RT0 padding walk is written three times in MSIRToLLVM; (5) verifier gaps (IUDiv, IURem, the rotates, Select, CallIndirect, the atomics' operand types, the open-array ops) and printer gaps (invoke targets, alloca counts; the atomic orderings are printed since 2026-12-14); (6) ProcSetNoReturn and ProcSetCallingConvention are set by nothing and lowered by nothing (A7); (7) 64-bit assumptions, left to the 32-bit review below; (8) MSIRBuilder's front-end decisions (D23, done 2026-12-13).  The front end's documentation is part of D25 step 8, after the CG paths are excised and the MSIR names renamed, so it describes the MSIR-only front end. |
| **32-bit and ex_frame review** | **Done for the 32-bit targets (2026-11-28).**  I386_LINUX through MSIRToM3CG passes 478/478 and is a gating ladder job; I386_NT through MSIRToM3CG fails exactly the tests C mode fails on the same tree, with every unit lowered (787 units, no fallbacks); ex_frame through MSIRToM3CG passes 478/478 on ARM64_DARWIN.  See the 2026-11-28 progress entry.  AMD64_NT and AMD64_MINGW through MSIRToM3CG were run on 2026-11-29: neither fails a test that C mode passes, and every unit is lowered (2026-11-29 progress entry).  **Planned (Tony, 2026-11-27); before D25.**  Development has targeted the three 64-bit `ex_stack` targets only.  The LLVM path needs `ex_stack`, so today 32-bit never reaches MSIR, but D25 makes MSIR the front end's only output: every target master's CI builds (I386_LINUX, I386_NT, AMD64_NT, AMD64_MINGW) would go through `MSIRToM3CG`, with `ex_frame` on the Windows and 32-bit targets.  Steps: (1) decide which targets MSIR must support at D25 (expected: all of master's CI targets through MSIRToM3CG; LLVM only on `ex_stack` targets); (2) audit `m3-sys/msir` and `m3front/src/msir` for 64-bit assumptions (hard-coded `i64`, `Address.size = 64`, 8-byte pointer alignment, 64-bit set indices and debug types; the 2026-11-27 module review found several, and `MSIRToM3CG.Lower` asserts a 64-bit target), making each use `Target`/`M3RT` or be explicitly LLVM-only; (3) add a 32-bit C-mode target (I386_LINUX through `MSIRToM3CG`) to the MSIR ladder, non-gating at first, since running it is what will find the bugs that matter.  32-bit through MSIRToLLVM is not a D25 goal; O21 lists what it would take. |
| **Merge from master (2026-12-11)** | **Merged** master through #1668 (`9e75175a9f`) into msir-cc (`7c996b1f55`).  CG-walk conflicts took msir's side; master's semantics ported to MSIR: #1655's three diagnostics in one place (`Procedure.CheckExternalValue`, no duplicate warning), atomics (#1624) through MSIRToM3CG and with operands typed by `Rep.T`, and #1633's RAISES check on `ex_stack` as a landing pad around the body (MSIRToM3CG and MSIREH), with a new `CheckRaises` runtime hook.  Found on the way: WIDECHAR was signed in MSIR (now `TW`).  ARM64_DARWIN through MSIRToM3CG and M3C: 585/585; llvm link test 181/181; mixed c/llvm all four pairs pass.  magpie AMD64_LINUX: c 585/585 (msircg and c lists), gcc 585 with p418 known; scoreboard 273/273 SAME.  CI: msir-cc run 48638491116 and merge run 48648991935 green on every gating job; msir fast-forwarded to `c05e3113e9`.  Open: I386_NT integrated through MSIRToM3CG fails p417 (new with #1623; the failing checks are the three folded EXTENDED constants that need correct rounding, `XChain`, `XTinyHalf`, `XTiny3Half`; I386_NT c and I386_LINUX pass; suspect, unverified: the I386_NT compiler, now itself compiled through MSIRToM3CG and M3x86, folds them with x87 excess precision; to check on the Windows VM) and p434/p411 (MSIRToM3CG imports an EXTERNAL record-result procedure with a Void result, so M3x86's #1664 rules do not apply: the call-convention step; **fixed 2026-12-22**, MSIRToM3CG imports it with a `Struct` result and the result's typeid where `standard_structs` is FALSE, as master's front end does, and p411 and p434 pass on I386_NT integrated); #1629's big-endian left-justify of a packed struct copied into a word (Formal.m3, CG code msir deleted) is not yet checked through MSIR on S390X (checked 2026-12-21: `BitsToValue` left-justifies a record or array value on a big-endian target; p280 and p516 pass there, D27 *Big-endian*). Earlier: `593cb56d0c`, then `15ab336899` for #1251, #1253, #1254; see *Merge from master (2026-11)* below. |
| **Optimised m3tests**           | **Done (2026-11-23).** MSIRObj and MSIRAsm are in `m3tests/src/m3makefile`'s `-O3` clause, as master's llvm backends are (`a03e61e15b`), so the LLVM ladder's m3tests run optimised. The first run failed only p280, which found B32; with B32 fixed all 304 pass. |
| **EXTENDED on AMD64_LINUX**     | **Passing (2026-11-28).** The ladder's AMD64_LINUX job runs m3tests in MSIRObj mode (p113, p118, p123 and p131 among them) with an empty `known-failures/AMD64_LINUX-msir`, and fails on any fixpoint difference; it has been green since the 2026-11-28 master merge. History: **Failing (2026-11-19).** fp128 comparisons, negation and constants fixed (`544b07b7c9`), but the MSIR-built stage-2 compiler still differs from stage 1 in three files and p113/p118/p123/p131 fail: probably fp128 arithmetic in the compiler's own constant folding. Original note: **Unvalidated.** MSIR lowers EXTENDED to `fp128` there. Peter needed parameter-alignment (`99e4d7c0ca`) and pickle (`cf2fa27f90`) fixes for the 128-bit change, so the first AMD64_LINUX ladder run should include an EXTENDED test. Revisit when #1249 (upgrade across extended128) and #1251 (`_Float128` with older g++, cross-host size) merge. |
| **Full compiler self-hosting**  | **Achieved 2026-07-14**: m3middle+m3linker+m3front+m3quake+m3objfile+m3back+cm3 all built from 100% LLVM IR objects (MSIRObj mode). Resulting `cm3` binary runs, compiles M3 programs, and passes the same 292-test suite as the C-backend cm3 (26 errors in both — all pre-existing C-backend failures). Zero new regressions. |
| **Full stack self-hosting**     | **Achieved 2026-07-14**: m3core (311 objects) + libm3 (299 objects) also build clean in MSIRObj mode. Full m3tests with MSIRObj runtime+stdlib: 292 tests, 26 errors — identical to C-backend baseline. The entire CM3 system (runtime, stdlib, compiler) runs from LLVM IR. |
| **Bootstrap fixpoint stability** | **Confirmed 2026-07-14**: Two consecutive three-stage fixpoint tests pass. Stage-1 (C-backend cm3) and stage-2 (MSIRObj cm3) generate bit-for-bit identical .ll files for all 383 compiler-package modules (m3middle×26, m3linker×12, m3front×299, m3quake×18, m3objfile×4, cm3×15). Stage-3 repeats the result. The MSIR code generator is fully deterministic and self-consistent. |
| **`do-cm3-base` clean**         | **2026-07-14**: All 24 base packages (m3core, libm3, m3middle, m3quake, tcp, …) build and ship in MSIRObj mode with zero failures. |
| **`do-cm3-std` clean**          | **2026-07-14**: 195 of 196 attempted packages build and ship in MSIRObj mode. One failure (`caltech-other/voronoi`) is a pre-existing C89 `void*` cast rejected by clang — reproduces identically with the C backend; zero MSIR codegen failures. 3 packages omitted on Darwin (tapi, serial, tcl).  **Rechecked 2026-12-25 on ARM64_LINUX:** 230 of 231 through MSIRObj, as through C, none failing for MSIRObj (O23, item 5). |

Walkthroughs done (updated 2026-07-14): OBJECT + METHOD, TRY/EXCEPT/FINALLY, open arrays,
module init, nested procedures, VAR/READONLY, SUBARRAY,
NARROW/TYPECASE/ISTYPE, sets + subrange, packed/compact fields,
open-array equality, struct-by-value return,
BITS-N-FOR-T bitfield read/write (ByteArrayFallback + shift/mask helpers),
sub-byte packed-element array subscript (ExtractBitFieldDyn/InsertBitFieldDyn),
packed integer subrange return widening (ZExt/SExt/INarrow in ReturnStmt.CompileMSIR),
compact subrange coercion in global/local init stores and ICmp/FOR loop contexts,
LONGINT elimination (msir/src + m3front/src/msir — all INTEGER now),
IByte-width type coercion in INC/DEC/MIN/MAX builtins,
Enum/GcSlot zero constants and `..'` array constructor guard (ConstZero),
global variable deduplication (GlobalMapAddStruct dedup + EmitGlobal alias dedup),
non-constant ConstArray element guard (Abandon before emitting bad global init),
READONLY TEXT dispatch (CompileLValueMSIR alloca spill + Formal.EmitArgMSIR in virtual dispatch),
Word built-in ops (Plus/Minus/Times/Divide/Mod/Rotate/Extract/Insert),
import-chain variable access (GlobalMapAddImport + ImportChainAddr),
MSIRObj end-to-end smoke test (124/124 checks, exit 0 against real CM3 runtime).


### CI results on the x86_64 targets (2026-11-19)

First runs of the ladder on AMD64_DARWIN and AMD64_LINUX.  Fixes found and
pushed on the way:

| Problem | Target | Fix |
|---|---|---|
| Homebrew builds LLVM from source on Intel macOS; job hit the 4 h limit | AMD64_DARWIN | Take `llvm-tools` from conda-forge (`4c48ed7c66`) |
| Stack-walker build linked with `gcc`: undefined `__cxa_throw` etc. | AMD64_LINUX | `SYSTEM_CXXXC = g++` when `M3_USE_STACK_WALKER` (`a0092c5aa9`) |
| `=`, `#`, unary minus on EXTENDED emitted integer ops; fp128 constants printed as doubles | AMD64_LINUX | `MSIR.IsFloat`; `0xL` fp128 literals (`544b07b7c9`) |
| `llvm.roundeven` becomes a `roundevenf` libcall macOS lacks | AMD64_DARWIN | Lower ROUND with `llvm.rint` (`544b07b7c9`) |
| `constdope_N` globals duplicated across units at link | AMD64_LINUX | Internal linkage (`GlobalSetPrivate`, `5b8b606ed4`) |
| `_M3Exc` typeinfo emitted in the arm64 form (hidden, name pointer high bit) on all Darwin; x86_64 libc++abi matches by address, so a RAISE caught in a program linked to `libm3core.dylib` never matched (smoke) | AMD64_DARWIN | Emit clang's x86_64 form there: exported `linkonce_odr`, plain name pointer |
| Multi-word sets (`i128`, `i192`) loaded/stored with LLVM's 16-byte ABI alignment though M3 aligns them to 8; real x86_64 faults on `movaps` (ARM64 and Rosetta don't) | both x86_64 | `align 8` on IWide loads and stores |
| fp128 constants written high half first; LLVM's `0xL` form is low half first. `LAST(LONGREAL)` became -inf in the MSIR-built compiler (the stage-1/stage-2 diff) | AMD64_LINUX | Emit low 64 bits then high 64 bits |

Open failures as of run 44512471173, all since fixed (run 44617989732 is green on all three targets):

| Failure | Targets | Notes |
|---|---|---|
| Set tests p053, p156, p157, p159, p160, p162 (SEGV) and p280 | both x86_64 | Fixed: `align 8` on IWide loads and stores (`03cd4e515a`). |
| RAISE in a module body not caught (smoke) | AMD64_DARWIN | Fixed: x86_64 typeinfo form (`03cd4e515a`). |
| p223 (.M3SHIP Library) build failure | AMD64_DARWIN | Missing expected output (Darwin ships `.dylib`, the default expects `.so`); added on msir (`b13b4b26f9`) and master (`30e5bbacf9`) for both Darwin targets. |
| Stage 1 vs stage 2 IR differs (RTCollector, ThreadPThread, AutoFlushWr); p113, p118, p123, p131 | AMD64_LINUX | Fixed: fp128 constant half order (`03cd4e515a`). |
| p165 | all | Fixed: `MSIREmit.RegisterImport` skipped RTHooks' binder, so a program's import chain never reached RTHooks and its typecells went unregistered (`7067f7d3be`). |

ROUND semantics note: MSIR rounds ties to even (FloatMode.RoundDefault),
as the language definition requires; the C backend calls C `round()`,
which rounds ties away from zero, so `ROUND(2.5)` is 2 under MSIR and 3
under the C backend.

## Terminology: what "structured" means here

MSIR is structured *in its ops*, not in its control flow. The CFG is a
graph of basic blocks with block parameters; ordinary control flow
(`IF`/`WHILE`/`FOR`) lowers to `br`/`cond_br` terminators, and CASE to
a `case` terminator (B54), just as in Swift SIL or Rust MIR. What
carries Modula-3 language meaning are the *composite ops* — `typecase`
with parameterized clause blocks, `try { … } except { … }` envelopes,
`dispatch`, `narrow`, `subarray`, `range_check`, `gc.load`, and so on.
Each is checked structurally by the verifier (A9).

This split — graph CFG, structured ops — is what SIL and MIR actually
are. It is *not* a tree IR (STG, Wasm text, MLIR's structured
dialects). All Modula-3 safety properties we care about (typecase
exhaustiveness, narrowing safety, GC trace completeness, opacity,
cross-envelope control rules) are op-level or type-level invariants,
not control-flow-shape invariants. Making the surrounding flow
tree-shaped does not tighten any of these checks; it costs every
analysis pass an impedance mismatch with the optimization
infrastructure that follows. See D20.

---

## Goal: one ABI per target

**Back-end interoperability on each target.**  There is one ABI per
target, modulo the EH model (Tony, 2026-12-09).  Units from any back end
on a target link together: M3C through MSIRToM3CG, the gcc back end,
MSIRToLLVM, and the integrated back end while it exists.  The one
exception is the EH model: `ex_stack` and `ex_frame` units are
incompatible and are never linked together.

### The ABI contract

Every back end on a target meets these six items.

1. **Cross-unit data layout.**
   - *What is shared.*  A unit's global data starts with its ModuleInfo
     (the M3RT layout).  The interface's VARs follow, at the offsets the
     front end assigns (`Variable.AllocGlobalVarSpace`).  Each VAR's offset is in
     its fingerprint (`VAR <name>@<offset>`), so a unit built against
     other offsets fails the version-stamp check.
   - *How an importer reaches a VAR.*  It loads the owner's interface
     record from its own import chain (`@<Mod>_M3_imp.k`, field
     `II_import`) and adds the VAR's offset
     (`MSIRBuilder.GlobalMapAddImport`, `Variable.RegisterExternMSIR`).
   - *Everything else is private to the unit*, and its back end lays it
     out.  The 2026-12-09 findings show how each is reached:
     - Typecells: through each unit's own TypeLink {defn, uid}, which
       `RTLinker.ResolveTypeLinks` resolves by uid
       (`MSIRBuilder.TypeLinkValueForRef`).
     - Exception descriptors: through each unit's own
       `<Mod>__<Exc>_excptr`, matched by uid (`MSIRBuilder.ExcDescFor`).
     - Structured constants: an array or record constant's uses in a unit
       share that unit's image of it (`Constant.Image`); a set is
       materialized at each use.
     - Global initializers and other unit-private data.
   - *What the front end no longer reserves.*  It reserves no
     global-data slot for typecells, exception descriptors or a
     structured CONST's address (6b.3, 2026-12-09).  So the CONST and
     EXCEPT fingerprints carry no offset; only VAR's keeps one.
   - *Effect of the fingerprint change.*  It changes those units'
     version stamps.  Units built by master's CG path reached exceptions
     by offset, so they no longer link with these.
   - *Both lowerings meet the contract today.*  MSIRToM3CG packs the
     rest into the `M_`/`I_<Mod>` data and constant segments.
     MSIRToLLVM gives `@<Mod>_M3_info` as `%RT0_ModuleInfo_t` followed by
     the VAR bytes, and makes the rest separate internal globals
     (`EmitModuleBinder`).
2. **The EH model: one runtime protocol per target.**
   - *What the protocol fixes:* the thrown object, the personality, and
     the m3core runtime that raises and dispatches.  Every back end on
     the target emits for that one protocol.
   - *There were two `ex_stack` runtimes (one since #1682):*
     - `m3core/src/runtime/ex_stack/`: C++ `throw _M3Exc{act}` and
       `__gxx_personality_v0`, used by M3C and MSIRToLLVM;
     - `ex_stack_llvm/`: Peter's LSDA scan of uids, with no C++ runtime.
       It did not build (O22), and master retired it (#1682, merged
       2026-12-13); `RTEHScan` is in its history.
   - *"`ex_stack` on T" must become one protocol.*  O22 chooses its end
     state, and the change is made on all of T's back ends at once.
   - *`ex_frame`* is the setjmp protocol of `ex_frame/`, the same for
     every back end.
3. **Procedure closures and the static link.**
   - *What the contract fixes:*
     - the representation of a procedure value: a plain code pointer,
       or a closure `{CL_marker = -1, CL_proc, CL_frame}`, its address
       encoded by `Target.Closure_encoding` (O18);
     - how an indirect call tells them apart (O18);
     - how a nested procedure receives its environment.
   - *The two routes differ* (D15, "Static links on the C path"):
     - Master's CG route passes a static link last.
     - The MSIR route lambda-lifts and calls `shim(env, args...)`.

     They do not interoperate, so a closure made by one and called by
     the other fails.
   - *The target's convention.*  On msir, with D25 step 6, every unit
     takes the MSIR route, so the MSIR convention is the target's, for
     every back end.
4. **Aggregate passing and return.**  Tony (2026-12-09): large
   parameters and results follow one convention across the MSIR back
   ends on a target.  Master compatibility is not required; only
   MSIRToM3CG (→ M3C, gcc, integrated x86) and MSIRToLLVM must agree.
   - *Findings (2026-12-09, read-only).*

     | Question | Today |
     | --- | --- |
     | How MSIR represents them | Implicitly, by value.  A VALUE aggregate formal is a `ByValue` parameter of the aggregate type (`MSIRBuilder.FormalParam`); a large result is the procedure's result type, returned by `ret <agg>` (the "native large-result ABI" note in `MSIRBuilder.BeginProc`).  There is no hidden result parameter: parameters are `[captures…, formals…]`, and a closure shim is `(env, formals…)` returning the aggregate (`GetOrCreateClosureShim`).  Each lowering decides. |
     | MSIRToM3CG | It adds CG's hidden `_result` parameter itself (`DeclareParams`, `ResultParam`, `PassResult`; `RetType` makes the procedure void) and passes VALUE aggregates by address with a callee copy (`SigType` gives `Addr`; `_param_struct_pointer_`).  The result goes first iff `Target.DefaultCall.results_on_left` (`ResultFirst`); the call order follows `args_left_to_right` (`PassArgList`, `ResultBeforeArgs`).  `standard_structs` is read only for a C function's aggregate result (`StructResult`, since 2026-12-22): aggregates always go by address, and `pop_struct` is used only for an EXTERNAL record (`ExternalStruct`). |
     | M3C vs gcc on AMD64_LINUX | They disagree today, within msir.  `Target.InitCallingConventions` gives C `results_on_left = TRUE` and gcc `FALSE`, so M3C-built units take `_result` as the first parameter and gcc-built units as the last. |
     | Integrated x86 (I386_NT) | Only the M3CG stream order differs.  `args_left_to_right = FALSE` reverses the `pop_param` order so the pushes give the cdecl stack layout; `results_on_left = TRUE` with `ResultBeforeArgs = FALSE` pushes `_result` last, so it is the leftmost machine argument, as in M3C.  `standard_structs = FALSE` has no effect on a Modula-3 procedure, since MSIRToM3CG never calls `pop_struct` for one; it makes a C function's aggregate result `Struct`, with its typeid, as on master (see the next rows).  So the machine ABI of M3 procedures should match M3C's; no mixed link has checked it. |
     | MSIRToLLVM | No `sret` and no `byval`: it emits first-class aggregates, `define { i64, i64, i64, i64 } @Main__Mk(i64)` and `@Main__Sum({ i64, i64, i64, i64 } %a.r, i64)` (`EmitProc`, `EmitParamList`, `LLType`).  The machine ABI is whatever LLVM's codegen makes of them, which is neither C's nor M3C's (llc, 2026-12-09).  On arm64 a 4- or 5-word result comes back in x0..x4, and only a 9-word one through x8.  On x86_64 a 4-word result goes through a demoted hidden pointer in rdi.  `{ i8, i8, i8 }` comes back in al, dl, cl.  An aggregate parameter is split into one register or stack slot per field. |
     | EXTERNAL records by value (p411) | M3C passes and returns them as C does (#1551).  MSIRToM3CG → gcc and → integrated still pass by address with a hidden result pointer (p411 is a known failure there).  *Since:* gcc passes p411 and p426 with master's #1663 (m3cc applies C's rules to an import marked `external`); integrated passes p411 and p434 since 2026-12-22 (`msircg-ext-record`): MSIRToM3CG imports a C function's aggregate result as `Struct` with the result's typeid where `standard_structs` is FALSE, as the CG walk's `ProcType.CGResult` and `Procedure.Declarer` do, so M3x86's #1664 rules apply (a 1-, 2-, 4- or 8-byte record from EAX or EDX:EAX, and the hidden pointer not counted in `__stdcall`'s `@n`).  MSIRToLLVM declares them as first-class aggregates (`declare { i32, i32 } @XC_mk4(i32, i32)`), which matches C only by accident (e.g. AArch64 `{ double, double }`).  `{ i16, i16 }`, `{ i32, i32 }` and 32-byte records differ from C on both targets.  So the known-failures note "MSIRToLLVM still passes them by address" is inaccurate. |
     | Link guard | MSIRObj objects reference `m3_abi_msir_v1`, which only an MSIRObj-built m3core defines (`RTAbiMSIR.c`; `MSIRToLLVM.Module`).  That is how the divergence is fenced off today, and it rules out the mixed-link test until the conventions agree. |

   - **Decisions (Tony, 2026-12-09).**
     1. *MSIR fixes the convention before any lowering.*
        - A large result goes through an explicit hidden pointer, always
          first:
          - plain `(result, formals…)`;
          - lifted `(result, captures…, formals…)`;
          - closure shim `(result, env, formals…)`;
          - method `(result, self, …)`.
        - The callee stores through the pointer and does `ret void`.
          The caller always passes a fresh temporary.
        - VALUE aggregates go by address, and the callee copies them.
        - No `sret` for Modula-3 procedures.  MSIRToLLVM puts
          `noalias captures(none) writable dereferenceable(N) align(A)`
          on the hidden pointer, at the definition and at each call.
        - `m3_abi_msir_v1` becomes `m3_abi_msir_v2`.
        - Debug information keeps M3C's presentation for now: `void`
          plus an artificial `_result` parameter.
     2. *EXTERNAL procedures with records by value, in MSIRToLLVM.*
        - Implement C's aggregate ABI for SysV x86-64, AAPCS64 and Apple
          arm64: coercion, `byval` or indirect, and `sret` where C uses
          it.
        - On other targets, a record it cannot classify is a
          compile-time error.
        - Fix the inaccurate known-failures notes for p411; p411 must
          pass through MSIRToLLVM.
     3. *Timing.*  Its own step, after 6b.3 lands and before the
        msir → master merge.  Implementation starts only once 6b.3 is
        pushed and landed.
   - **The step: one calling convention for large values.**
     - *Which values are large.*  The MSIR kinds MSIRToM3CG already
       passes by address: `Struct`, `FixedArray`, and `IWide` (a set wider
       than a word).  That is CG's `Type.IsStructured` for a result or a
       VALUE formal.  A VALUE open array keeps its dope pointer, as today.
       One predicate, `MSIR.IsLarge`, says it for every user.
     - *What MSIR says* (`MSIR.i3`, `MSIR.m3`, `MSIRPrinter`).
       - Two parameter modes are added: `Result`, the hidden result
         pointer, and `Copied`, a VALUE aggregate passed by address that
         the callee copies.  A `Copied` parameter is not the same as a
         `ByValue` parameter of pointer type, which is a VALUE formal of
         type ADDRESS or REF.  The back ends key on these modes: the
         attributes, the `_result` name, the debug information.
       - A procedure with a `Result` parameter has it at index 0 and
         returns `void`.  The pointer's element type is the source result
         type, so nothing else records it.
       - Grey area G1 below: modes versus other encodings.
     - *Work, in order (one commit each; the tree builds and m3tests pass
       after each):*
       1. *MSIR*: the two modes, `IsLarge`, the printer (`result`,
          `copied`), the accessors.  Nothing uses them yet.
       2. *Front end: the convention*, in MSIRBuilder, node-agnostic.  It
          decides from MSIR types and modes only:
          - `BeginProc`, `LookupOrCreateProc` (stubs), and
            `GetOrCreateClosureShim` build the signature through one
            helper.  A large result gives `Result` first, before the
            captures (lifted) or `env` (shim).  A large VALUE formal gives
            `Copied`.  `FormalParam` and the stub reuse in `BeginProc`
            (`ProcSetParams`) keep the result first.  EXTERNAL
            procedures keep today's by-value form (item 6).
          - The callee copy: `Variable.BindFormalMSIR` allocates the
            formal's slot as it does now and copies into it from the
            `Copied` pointer (`EmitLoadBlock`/memcpy) instead of storing a
            value.  So the slot is still the formal's own variable for
            the debugger.
          - Calls: `EmitCall`, `EmitNestedCall`, `EmitCallIndirect`,
            `EmitClosureCall` and `EmitMethodCall` go through one helper.
            For a large result it allocates a fresh temporary, passes it
            first (before `self`, `env` or the captures), and returns the
            temporary loaded.  So every consumer of a call's value is
            unchanged.  `UserProc.LValueMSIR` takes the temporary itself
            (a new out-parameter), and its dead `isLargeResult` arm goes.
            For a `Copied` parameter, an address argument is passed as
            is; an aggregate value is spilled to a fresh temporary.
          - Actuals: `Formal.ArgValueMSIR` passes a large VALUE actual by
            the path READONLY aggregates already take (`StructRoArgMSIR`:
            the designator's address, or a temporary for any other
            expression), with the range and shape checks it makes today.
            So there is no copy in the caller, as on CG.
          - RETURN: `EmitRet` stores through parameter 0 and returns
            `void`, or `ret_through_envelope` with no value inside a
            FINALLY.  `ReturnStmt.CompileMSIR` coerces against the source
            result type (`MSIRBuilder.ResultType`), not
            `ProcResultType`.  MSIREH needs no change: a FINALLY's
            `retSlot` is only for scalar results now, and the store into
            the caller's fresh temporary before the FINALLY runs is
            discarded if the FINALLY raises.
          - The stale "native large-result ABI" comments go (`BeginProc`,
            `LookupOrCreateProc`, `UserProc`, `ReturnStmt`,
            `GetOrCreateClosureShim`, `EmitClosureCall`,
            `EmitMethodCall`).
       3. *The verifier* (`MSIRVerifier`): on a procedure that is not
          EXTERNAL, a large result type or a large `ByValue` parameter is
          an error.  `Result` must be parameter 0 of a `void` procedure
          and point to a large type.  `Copied` must point to a large type.
          The same rules hold for the signature a direct call is checked
          against.
       4. *MSIRToM3CG*: the Modula-3 arms of `HasAggResult`,
          `ResultParam`, `RetType`, `PassResult`, `ResultFirst`,
          `resultVar` and the prologue's aggregate copy go.  The
          parameter of mode `Result` is declared `_result` and the
          `Copied` one `_param_struct_pointer_<name>`, so M3C's C keeps
          its names.  The EXTERNAL `_return`/`pop_struct` paths and the
          `args_left_to_right` stream order stay.
       5. *MSIRToLLVM, Modula-3 procedures*:
          - On `Result`, at the definition and at each call (direct and
            indirect): `noalias captures(none) writable
            dereferenceable(N) align(A)`.
          - On `Copied`: `readonly captures(none) dereferenceable(N)
            align(A)`, but not `noalias`: the callee may write the
            actual through a VAR alias after its copy (G4).
          - Debug information: `void`, with `_result` an artificial
            parameter.
          - The dead first-class-aggregate return paths for Modula-3
            procedures go.
       6. *MSIRToLLVM, EXTERNAL procedures*:
          - Records by value follow the C ABI: classification and
            coercion, `byval` or an indirect pointer, and `sret`, for
            SysV x86-64, AAPCS64 and Apple arm64 (its variadic and
            HFA rules).
          - *Since 2026-12-31* also a record that MSIR has as bytes, as
            it has a field that is not whole bytes or is not aligned:
            the front end took only a struct for a record, and passed
            the address of these.  `MSIR.SetRecordBytes` says which of
            the bytes hold floating-point values, which the ABIs need
            (p513, p514).
          - Any other target, or a record the classifier cannot place,
            is a compile-time error naming the procedure.
          - Where the classifier lives is G5.
          - The p411 known-failures notes are corrected.
       7. *The guard*: `m3_abi_msir_v1` becomes `m3_abi_msir_v2` in
          MSIRToLLVM and `RTAbiMSIR.c`.  Which objects reference it, and
          what becomes of `m3_abi_cg_v1`, is G6.
       8. *Tests*: the mixed-back-end link test and the guard test
          (below), then this section's status.
     - *Verification:*
       - m3tests through MSIRToM3CG → M3C, ci-m3cg and plain
         (AMD64_LINUX on magpie, ARM64_DARWIN here), and → gcc
         (AMD64_LINUX, ex_frame); MSIRToLLVM: `run-llvm-link-test.sh`
         and MSIRObj m3tests where they run.  The integrated back end
         and the Windows targets through the msir CI (and the Windows VM
         if CI cannot show it).
       - The scoreboard, against the 894597ccdc snapshots.
       - M3C's output: every difference across the tree is classified,
         as for 6b.3.  Expected: the copy of a large VALUE formal (one
         local instead of a parameter value and its slot) and gcc's
         order.  It is no longer claimed to be byte-identical.
       - p411 through MSIRToLLVM (AMD64_LINUX and ARM64_DARWIN) and
         through M3C; still a known failure through gcc and integrated.
       - *The mixed-back-end link test* (new, `m3-sys/msir/test/mixed/`).
         - It has library units, each built by one back end, and a main
           program.  They call each other with:
           - records and arrays as results and as VALUE arguments;
           - wide sets;
           - nested procedures passed as closures;
           - methods, including overrides defined in another unit;
           - exceptions raised through the calls;
           - EXTENDED.
         - The units must share an EH model, so there are two groups:
           - `ex_stack` (AMD64_LINUX and ARM64_DARWIN): MSIRToM3CG→M3C
             and MSIRToLLVM.
           - `ex_frame` (AMD64_LINUX): MSIRToM3CG→M3C with the stack
             walker off, and MSIRToM3CG→gcc (cm3cg is `ex_frame` only).
             The integrated back end with M3C on I386_NT where the
             Windows VM allows.
         - Each unit's back end is chosen by a config of its own, the
           same compiler throughout.
       - *The guard test*: an object referencing `m3_abi_msir_v1`
         (compiled before this step) fails to link against the new
         m3core with an undefined `m3_abi_msir_v1`, and the same object
         rebuilt links.
       - The attribute check above on the real `.ll`: at `-O2`,
         `r := F (x)` into a local has no temporary and no memcpy.
       - The C sources of m3core and libm3 that call Modula-3
         procedures are checked for large results or VALUE records.  They
         already follow M3C's convention, which this step makes every
         back end's.
     - *Rulings (Tony, 2026-12-09).*  G1-G7 below are approved as
       proposed.
       - G3 conforms to the definition: "the order of evaluation of P
         and its actual arguments is undefined", and the formals are
         bound after the actuals are evaluated.
       - G7 adds a follow-up, a ninth commit after the eight (or a step
         of its own if it grows).  The front end warns when an EXTERNAL
         procedure is used as a procedure value: assigned, passed or
         compared.  This applies when its signature has a VALUE formal
         or a result that is a record, an array or a wide set, since a
         call through the value uses the Modula-3 convention.  A test
         comes with it.
       - The follow-up warns rather than errs.  Such a value is legal
         Modula-3, and it is often correct: handed back to C (a callback
         registered with a C library), it is called with C's convention.
         Only a call from Modula-3 through the value is wrong, and the
         front end cannot see where the value goes.
     - *Rulings (Tony, 2026-12-10).*
       - Upgrading: no transition support (option 1).  An install built
         from msir before this step upgrades in two steps (item 7 below);
         a release bootstrap upgrades as usual.
       - G7's follow-up is a level-2 warning, as written.
       - p426 fails through M3C on AMD64 (SysV): M3C writes a record's
         tail padding as an explicit field, so `{LONGREAL; REAL}` is a
         different C struct and goes in an integer register, not an SSE
         one.  The bug is master's too.  It is fixed on master, in a
         branch of its own: M3C no longer emits the padding fields the C
         compiler inserts anyway at natural alignment, with a master test
         of that shape against real C.  Until that fix merges into msir,
         p426 is a known failure in `AMD64_LINUX-c`, `AMD64_LINUX-msircg`
         and `AMD64_DARWIN-c`.
       - MSIRToM3CG folds an aggregate Load whose only use is a Store in
         the same block, with only pure instructions between, into one
         copy (a tenth commit).  `s := F (x)` went from one copy (the CG
         walk) to two with the hidden result; the fold makes it one again.
       - `run-llvm-link-test.sh` is fixed in a commit of its own.
       - Only records go to C by value (#1655, as master's M3C after
         #1551's regression).  C has no array or set values: an array
         formal is a pointer.  So a C function takes and returns
         fixed arrays and wide sets as a Modula-3 procedure does, Copied
         and through a Result pointer; MSIRCAbi, MSIRToLLVM's C calls
         and MSIRToM3CG's `ExternalStruct` see records only.  G7's warning
         is for records only, which master's agrees with (a level-2
         warning there too).
     - *Status (2026-12-10, branch msir-cc).*  Work items 1-8 are in, one
       commit each, then the G7 follow-up, the fold and the link test.
       - Item 6 is `MSIRCAbi` (msir).  It classifies a C function's large
         values for SysV x86-64 and AAPCS64/Apple arm64 from the MSIR
         types, as clang does; elsewhere it stops the compilation naming
         the procedure.  At a call, MSIRToLLVM stores each such argument to
         a buffer in the entry block and passes it from there.  A coerced
         result is read back through such a buffer as well, after an invoke
         in a block of its own.
       - New m3test p426: the shapes the conventions place differently.
         Those are `<2 x float>`, a float before padding, `{long,
         double}`, three bytes, HFAs, registers running out, and 24-byte
         records.  p411 and p426 pass through M3C and MSIRToLLVM on
         ARM64_DARWIN.  p411 is off the `-msir` known failures, and both
         are known failures through gcc and integrated (since passed: gcc with master's #1663, integrated with MSIRToM3CG's `Struct` result, 2026-12-22).
       - Item 7: `m3_abi_msir_v2` is referenced by MSIRToLLVM's objects
         and by M3C's on the `ex_stack` targets, and defined by every
         m3core (`RTAbiMSIR.c`).  `RTAbiCG.c` is gone.  Upgrading an
         install built from msir before this step takes two steps: rebuild
         m3back and cm3 first, then everything from m3core.  A release
         bootstrap upgrades as usual.
       - Item 8: `m3-sys/msir/test/mixed/`.
         - `run-mixed.sh LIB PROG` builds the library unit with one back
           end (`c`, `llvm`, `c-frame`, `gcc`) and the program with
           another, each through a config of its own (`M3CONFIG`).
         - `run-guard.sh` checks that m3core links an object referencing
           v2 and not one referencing v1 or `m3_abi_cg_v1`.
         - On ARM64_DARWIN, c-c, c-llvm, llvm-c, llvm-llvm and the guard
           test pass.
       - The G7 follow-up: `Procedure.CheckValueUse` warns (level 2) where
         an EXTERNAL procedure is used as a procedure value: assigned,
         passed or compared.  This applies when its signature has a VALUE
         formal or result that is a record (#1655: arrays and sets go to C
         by address).  m3test p427 checks it, and that an EXTERNAL
         procedure with an array by value, used as a value, draws no
         warning and is called correctly.
       - The fold: `ChooseDeferred` defers such a load to its Store
         (B59's mechanism), which copies from the source.  On
         ARM64_DARWIN M3C's output for `s := F (x)`, `a := b` and a
         RETURN of a local record each lose a copy and a local.
       - The link test builds through MSIRObj with
         `@M3m3front-msir-standalone` (the type-link constructor a
         runtime-less harness needs), and passes 181/181 on ARM64_DARWIN.
     - *Grey areas for Tony* (against the abstraction discipline;
       decided as proposed, see the rulings above):
       - *G1. How MSIR marks the hidden result and the copied formal.*
         Proposed: two `ParamMode`s, as above.  The alternatives are:
         - a per-procedure flag ("parameter 0 is the result"), plus a
           per-parameter one for the copy;
         - plain `Ptr` parameters recognised by name (`_result`), which
           puts meaning in names.
       - *G2. Where the convention is made.*  Proposed: in MSIRBuilder,
         at signature, call and RETURN, deciding from MSIR types only, as
         D15's lambda-lifting does.  The alternative is an MSIR → MSIR
         pass in the msir package, run before verification.
         - It would keep the front end unchanged, but it must rewrite
           calls and their uses.
         - It cannot tell a designator from a value, so it would copy
           every VALUE actual twice.
       - *G3. A large VALUE actual: address or copy.*  Proposed: the
         actual's own address, which the callee copies at entry, as CG
         does.
         - A later argument's side effect on that actual (`F (r, G ())`
           where G assigns `r`) is then seen by the callee, as on master.
         - A copy in the caller would snapshot the actual at its turn in
           left-to-right order, at the cost of a second copy.
       - *G4. Attributes beyond decision 1.*  `readonly captures(none)
         dereferenceable align` on `Copied`, without `noalias` (see work
         item 5).  Decision 1 named attributes only for the result.
       - *G5. Where the C aggregate classifier lives.*  Proposed: a
         module of its own in msir (`MSIRCAbi`), keyed by the target.
         - MSIRToLLVM uses it now.
         - MSIRToM3CG could use it later, for p411 through gcc and the
           integrated back end.
         - The alternative is code inside MSIRToLLVM.
       - *G6. The guard once the conventions agree.*  Proposed: every
         MSIR-route object references `m3_abi_msir_v2`, and every msir
         m3core defines it, whatever its back end.
         - M3C prints the reference where it prints `m3_abi_cg_v1` now
           (`Has_stack_walker`).
         - `RTAbiCG.c` and `m3_abi_cg_v1` retire on msir.
         - gcc and integrated objects carry no guard, as now.

         Without this, the mixed `ex_stack` test cannot link: an MSIRObj
         m3core does not define `m3_abi_cg_v1`, which M3C objects
         reference, and a C m3core does not define `m3_abi_msir_v*`.
         This touches m3back and m3core's build.
       - *G7. Procedure values of EXTERNAL procedures, and `<*WINAPI*>`
         procedures.*  A call through a procedure value uses the
         Modula-3 convention, since a procedure type does not say
         EXTERNAL.  So an EXTERNAL procedure with records by value,
         called through a variable, or a Modula-3 procedure with records
         by value called from C, mismatches.
         - That is so on master as well.  Proposed: record it as a
           limitation and do not change it in this step.
         - Proposed: `<*WINAPI*>` procedures written in Modula-3 keep
           the Modula-3 convention, as msir has them today
           (MSIRToM3CG ignores `standard_structs`).
   - *The proposal as assessed* (adopted as decision 1 above).  MSIR fixes the convention once,
     in MSIRBuilder, before any lowering:
     - a large result is an explicit hidden pointer parameter at a fixed
       position, first, with no `sret` (see below);
     - a VALUE aggregate is passed by address, and the callee copies it.

     The lowerings then see only pointers, and the back ends cannot
     diverge.  EXTERNAL procedures keep by-value aggregates in MSIR and
     follow the target's C ABI:
     - M3C does so already.
     - MSIRToLLVM implements the target's aggregate rules (SysV x86-64,
       AAPCS64 and Apple arm64 for the three `ex_stack` targets), or
       rejects what it does not classify.
     - The gcc and integrated back ends keep p411 as a known failure
       until they implement it.  (Both do now: gcc since master's #1663,
       integrated since MSIRToM3CG's `Struct` result, 2026-12-22.)
   - *Size, roughly.*
     - MSIRBuilder: `BeginProc`/`FormalParam`, the procedure stubs, the
       closure shims, `EmitCall`/`EmitCallIndirect`/`EmitClosureCall`/
       `EmitMethodCall`, RETURN (store through the result pointer, then
       `ret void`), the FINALLY return paths, and the verifier: a few
       hundred lines.
     - MSIRToM3CG: about 80 lines go (`HasAggResult`, `ResultParam` for
       M3 procedures, `RetType`, `PassResult`, `ResultFirst`).  It keeps
       the EXTERNAL `_return` and `pop_struct` paths, and still reverses
       the stream for `args_left_to_right = FALSE`.
     - MSIRToLLVM: nothing for M3 procedures.  The C ABI for EXTERNAL
       aggregates is the larger part, 250-400 lines for the three
       targets.
     - `m3_abi_msir_v1` becomes v2.
     - M3C's `_result` does not move when the position is first; its
       output changes in the callee's copy of a VALUE aggregate (see
       *Verification*).
   - *First or last.*
     - *First keeps M3C and the integrated back end unchanged*, since
       their `_result` is already leftmost; only gcc changes.
     - *First has a fixed position whatever the arity*, so methods
       (`result, self, …`) and procedure values need no arity to find it.
     - *First is in C's own hidden-pointer register on x86-64* (rdi).
       AArch64 C uses x8, so there it is an ordinary x0.  Modula-3
       procedures do not use `sret` either way (below), so nothing
       depends on the coincidence.
     - *Captures and closures.*  Put the result pointer first in every
       procedure-value form:
       - lifted procedure: `(result, captures…, formals…)`;
       - shim: `(result, env, formals…)`;
       - plain procedure: `(result, formals…)`.

       Then the closure arm of an indirect call only inserts `env` after
       the result.
     - *Last would collide with the static link.*  It is a trailing
       hidden parameter on master's CG route, so two trailing hidden
       parameters would need an order between them.  And last moves with
       the arity.
   - *Keep:* the caller always passes a fresh temporary for the result,
     never the destination's own address.  Otherwise a FINALLY that
     raises after the store has already changed the destination.  The
     fresh temporary also keeps `noalias` (below) true.
   - *Modula-3 procedures in MSIRToLLVM* (Tony, 2026-12-09).
     - No `sret`.  The large result goes through the plain hidden
       pointer parameter in the position MSIR fixes, so every MSIR back
       end does the same thing.
     - The optimizer's facts are recovered with attributes on that
       parameter, at the definition and at each call:
       `noalias captures(none) writable dereferenceable(<size>)
       align(<align>)`.
   - *Checked with LLVM 22.1.8* (`opt-22`, magpie `cm3-llvm22`,
     2026-12-09).  All five attributes parse; `nocapture` is accepted
     and upgraded to `captures(none)`.  The test is `r := Mk (n)` lowered
     as a temporary, a call, then a memcpy to the destination, and
     `-passes=memcpyopt` and `-O2` were run on it.  Call-slot
     optimization forwards the destination into the call, dropping the
     temporary and the memcpy, in these cases:

     | Hidden parameter's attributes | Local destination | The caller's own result parameter (`RETURN Mk (n)`), call `nounwind` | The same, call may unwind |
     | --- | --- | --- | --- |
     | none | kept | forwarded if the caller's parameter is `noalias writable dereferenceable` | kept |
     | `sret(%R) align 8` | kept | kept | kept |
     | `noalias captures(none) writable dereferenceable(32) align 8` | **forwarded** | **forwarded** | kept |
     | the same without `writable` | **forwarded** | kept (the destination must be `writable`) | kept |
     | the same without `captures(none)` | kept | kept | kept |

     - `captures(none)` is what lets a local destination be forwarded.
     - `writable` (with `noalias` and `dereferenceable`) on the
       procedure's own result parameter lets `RETURN F (x)` write
       straight into the caller's temporary.
     - When the call may unwind, LLVM never forwards a destination the
       caller can see.  That is the fresh-temporary rule above, enforced
       by the optimizer, so FINALLY semantics are safe.  Most Modula-3
       calls may unwind (any call can raise `RuntimeError.E`), so the
       local-destination case is the one that usually applies.
     - `sret` alone enables none of these.
   - *EXTERNAL (C-interface) procedures keep `sret`* and follow the
     target's full C ABI:
     - the hidden pointer is the first-argument register on x86-64 SysV
       (rdi) and Win64 (rcx), and x8 on ARM64;
     - on i386 the callee pops the hidden pointer (System V);
     - records small enough to go in registers are not `sret` at all:
       they are coerced as clang does (`i64`, `{ i64, i64 }`,
       `{ double, double }`, an HFA on AArch64), and passed in
       registers or by `byval`/indirect pointer per the target.

     This is the 250-400 lines above, per target family.
   - *Debug information* (assessed; decision 1 keeps M3C's `void` plus
     artificial `_result` for now).
     - A Modula-3 procedure could be described as returning the record,
       with the hidden pointer an artificial parameter (`DIFlagArtificial`)
       or left out of the DISubroutineType.  DWARF allows that.
     - Display works: backtraces and `frame variable` show
       `R Main.Mk (n)`.
     - But a debugger that calls the procedure or prints the value on
       `finish` assumes the platform C ABI for a record result.  That is
       right on x86-64 SysV for records over 16 bytes (rdi, rax), and
       wrong on ARM64 (x8, where we use x0) and for records in registers.
     - Feasible for display.  Before a debugger calls such a procedure,
       either mark the subroutine type with a non-C calling convention
       (DISubroutineType `cc:`) and check what lldb and gdb do with it,
       or keep `void` plus the artificial `_result` parameter as M3C
       does.  Not required.
5. **Target representations.**
   - EXTENDED: `_Float128` (`fp128`) on AMD64_LINUX, `double` elsewhere.
   - The sizes and encodings of BOOLEAN and CHAR.
   - `Target` is the one source, read by every back end.
6. **Symbol names.**
   - `M_<Mod>` and `I_<Mod>` for the module and interface data;
   - `<Mod>__<Proc>` for procedures;
   - the module init and binder procedures;
   - `main`.

### Follow-ups

- **m3linker rejects a mixed EH link.**  It records each unit's EH model
  in its link info and refuses a link that mixes them.  A small master
  change, after d5.12.3.
- **A mixed-link CI test on one `ex_stack` target.**  It comes after the
  large-value calling-convention step (contract item 4), which it
  depends on.  m3core goes through MSIRToM3CG and an application through
  MSIRToLLVM.  The test exercises:
  - exceptions raised and handled across units;
  - closures passed across units;
  - procedures returning records;
  - EXTENDED.

---

## Axes

### A1. Type system

Three families, each with deterministic LLVM lowering:

1. **Scalar** — `i1`, `i{8,16,32,64}`, `word{8,16,32,64}`, `f{32,64,128}`,
   `char`, `enum<UID, n>`. Bare LLVM scalars.
2. **Aggregate** — `record { fields }`, `array[N] of T`, `set<lo..hi>`,
   `subrange<lo..hi> of T`, `openarray<rank> of T`. LLVM struct / array /
   chosen scalar / dope-shape (TBD per A6).
3. **Reference** — `gc_ref T`, `untraced ptr T`, `proc(sig)`, `text`,
   plus the *slot* form `gc_slot T` for in-memory traced storage.

Commitments:

- Subrange and enum are *distinct* from their representation type; carry
  range/cardinality for check-elimination and TYPECASE folding.
- Open arrays are *shaped*: rank is part of the type.
- `EXTENDED` is parameterized: `f64` everywhere except `AMD64_LINUX`,
  where it is `f128`. Same rule the runtime already applies.

### A2. Procedure / CFG / SSA shape

- Procedures are typed-SSA over basic blocks with **block parameters**,
  not phi nodes. (Trivially lowered to phis.)
- Ordinary control flow is a **flat CFG**: no nested IF/WHILE/FOR
  constructs in the IR.
- EH is a **structured envelope** (`try`, `try_finally`) wrapping CFG
  fragments. This is the *only* nesting MSIR carries.
- Plain `ret` and `br` may not cross an envelope boundary. Cross-envelope
  exits use `ret_through_envelope` and `unwind_to label, args`.

### A3. GC contract

- Traced refs live in **`addrspace(1)`** at the LLVM level.
- **`gc_ref T`** = register-resident traced ref (SSA value).
- **`gc_slot T`** = memory-resident traced location (heap field, global,
  or address-taken local of traced type).
- **`gc.load`** reads a `gc_slot`, returning a `gc_ref`. Lowers to a
  software barrier check (test forwarding, cold-call to forward on miss),
  consistent with the collector's existing read barrier and the to-space
  stack invariant established at GC start.
- **`gc.store`** writes a `gc_ref` into a `gc_slot`. Lowers to a write
  barrier (call or inlined card-mark) plus the slot store.
- **Plain `load`/`store` on a `gc_ref` value** (e.g. reading a non-traced
  field of a heap object) is unguarded once the `gc_ref` is in SSA.
- Stack roots remain **conservative** under the existing collector model.
  Statepoint-based stack precision is a later refinement.
- **`gcmap`s and type descriptors are reused unchanged** from m3front.
  MSIR emits them as constant globals via the same `init_*`-equivalent
  ops the C backend uses.

### A4. EH contract

- Two structured constructs: **`try { body } except { clauses }`** and
  **`try_finally { body } finally { cleanup }`**.
- **`raise E, value`** raises a named exception. Permitted only with an
  exception declared in the enclosing procedure's `raises {…}` set or
  covered by an enclosing `try`.
- Each `EXCEPTION` declaration emits one **identity global**. M3
  exception identity is the address of that global, not a C++ RTTI type.
- C++-level catch is always for **`_M3Exc`** (existing runtime type).
  M3-level dispatch on which exception matched is a `switch` on the
  loaded identity address.
- Handlers are **parameterized blocks**; value-binding clauses
  (`Bad(msg) =>`) become block parameters loaded from the activation.
- `try_finally` lowers with the FINALLY body **duplicated**: once on the
  normal/return path, once in a cleanup landingpad.
- **TRY FINALLY and LOCK get `cleanup` landing pads, not catch clauses**
  (issue #1637; in the MSIR plan by Tony's decision, 2026-12-09).
  - *The problem.*  On `ex_stack`, M3C closes TRY FINALLY and LOCK with
    `catch (_M3Exc&)` (`M3C.end_try`), so the C++ search phase takes
    them for handlers.  An exception that no TRY EXCEPT handles then
    runs the FINALLY and LOCK clauses before it is reported, on a stack
    already unwound.  A FINALLY that returns or exits hides the error
    altogether.
  - *What the language says.*  By 2.3.7 an exception with no handler
    makes the RAISE itself the checked runtime error.  `ex_frame` and
    Windows SEH get this right.
  - *Why not in M3C.*  It won't be fixed there, because a C++
    destructor cannot express a FINALLY body that returns, exits or
    raises.
  - *Done (2026-12-16, branch msir-1637; on msir as 0bb10b919e).*
    - *Cleanup pads.*  `MSIREH.FinallyPad` gives a Finally scope a
      `landingpad ... cleanup` pad when nothing in the frame catches the
      exception anyway (`MSIREH.CaughtInFrame`: no Except scope encloses
      it and the procedure has no RAISES check).  The pad saves the
      landingpad value in the frame; the FINALLY code's `end_finally`
      then goes on to the next cleanup out in the frame (it stores the
      value in that scope's slot and enters its FINALLY code) or ends in
      `resume`.  With an Except scope or a RAISES check in the frame, the
      search stops there whatever the Finally pad is, so the pad stays a
      catch and re-raises as before.  A cleanup pad keeps the thrown
      address and the argument as a catching pad does (D26, "The
      activation a landing pad keeps") and stores the argument back
      before it goes on; it continues the exception itself.  MSIRToM3CG
      is unchanged.
    - *The report at the RAISE.*  `_Unwind_RaiseException`'s
      `_URC_END_OF_STACK` is not ours to see: `__cxa_throw` makes the call
      and hands that result to `std::terminate`.  Seeing it ourselves would
      mean building the C++ exception header (private layout, or more
      `__cxa_` calls, against O22), or throwing an exception of our own
      class, which M3C's `catch (_M3Exc&)` would no longer catch.  So
      `RTExStack.Raise` and `ResumeRaise` ask first:
      `RTStack.NoHandler` (in `RTExStackImpl.h`) walks the stack as the
      search phase does, with `_Unwind_Backtrace` and the context
      accessors only, and reads each frame's LSDA (call sites, actions,
      type table).  A landing pad that catches `_M3Exc` (by type name) or
      anything is a handler; a cleanup is not.  If the walk reaches the end
      of the stack with no handler, the RAISE invokes the backstop there,
      as `RTExFrame.Raise` does: the default one raises `RuntimeError.E
      (UnhandledException)` in its place and reports it if nothing takes
      that.  Anything the walk cannot read counts as a handler, so the
      throw goes ahead and `std::terminate` stays the fallback.  Windows
      (SEH) answers "handler" always.  The LSDA reader is the one the
      Modula-3 personality (O22) needs.  Cost: one more stack walk per
      raise, its frames' verdicts cached by pc: about a third more per
      raise with libgcc's or LLVM's unwinder (AMD64_LINUX 2.8 to 3.8 us
      caught one frame up, ARM64_DARWIN 15 to 19 us), and half as much
      through ten FINALLYs under MSIRObj (one throw, not eleven).  On
      AMD64_LINUX the base unwind ABI came from nongnu libunwind (linked
      for unw_*), whose walk made it 34 us; the AMD64_LINUX config now
      lists `-lgcc_s` first, which also makes M3C's raises 8 times faster
      there (32 to 3.8 us).  Adopted (Tony, 2026-12-16), on master too.
    - *Mixed M3C and MSIRObj code.*  Each frame behaves as its compiler
      made it: the search stops at an M3C frame's TRY FINALLY or LOCK (a
      catch) and passes over an LLVM frame's.  Every combination unwinds
      correctly (msir's C-mode m3tests are such programs: M3C code, MSIRObj
      libraries).  An unhandled exception is reported at the RAISE when
      only LLVM frames, and none of their TRY EXCEPTs, lie between the
      RAISE and the end of the stack.
    - *Still deviating under LLVM.*  The search takes any TRY EXCEPT, and
      a RAISES check, for a handler of every exception: their pads catch
      `_M3Exc`, whatever the clauses name.  So an exception that passes
      through a TRY EXCEPT that does not handle it runs the FINALLY and
      LOCK clauses inside it, and is then reported there.  This includes
      the top-level handler of `RuntimeError.E` that the documentation
      note recommends (m3tests p495, a known failure on the `-msir` lists
      too).  *Decided (Tony, 2026-12-16):* this waits for the Modula-3
      personality (O22), whose search compares exceptions by the uids in
      the LSDA's type table.  No interim scheme (such as tag clauses in the
      LSDA that `NoHandler` could read); p495 stays a known failure on the
      `-msir` lists until then.
    - *M3C on `ex_stack`* (item 1's options; *decided, Tony, 2026-12-16*).
      On ARM64_DARWIN, AMD64_DARWIN and AMD64_LINUX, the targets with
      MSIR's LLVM path, M3C keeps the documented deviation
      (`docs/notes/unhandled-exceptions.md`): TRY FINALLY and LOCK stay C++
      catches, and only the backstop at the RAISE is gained, when no M3C
      frame with a catch is in the way.  Switching those targets' M3C to
      `ex_frame` would take the LLVM path with it, since the exception
      model is the target's.  Targets where C is the only back end
      (I386_LINUX, ARM64_LINUX, the Windows targets) switch to `ex_frame`
      after item 4's measurement, which conforms with no further work
      (Windows has no `NoHandler` walk).  A runtime check for M3C (SRC's
      PC-range tables can't come from portable C; the LSDA with tagged
      catch clauses could) is not pursued.
    - *Tests.*  r014 (the issue's example: a FINALLY that RETURNs), r015
      (no RETURN; nested FINALLYs, a LOCK, two procedures), p452 (the
      backstop runs at the RAISE), p495 (a top-level handler of
      `RuntimeError.E`, above), p451 (FINALLY and LOCK on the way to a
      handler, cleanups and catches mixed).  The issue's example as written
      has no RAISES clause on P, which is `RAISES {}`, so since #1633 it is
      a RAISES violation, reported after P's FINALLY (r013); the tests use
      `RAISES ANY`.
    - *Documentation.*  `docs/notes/unhandled-exceptions.md`, the note
      below.
  - *A deliberate improvement over master*, which is still wrong here
    (M3C).  So master and msir will differ on these programs by design.
  - *Documentation, with the fix* (Tony).  Say how unhandled exceptions
    and cleanups interact, so that the note ships when the MSIR fix
    lands:
    - FINALLY and LOCK clauses run for any exception that something
      handles, `RuntimeError.E` included.
    - CM3 maps the 2.3.7 error (raising outside every handler) to
      `RuntimeError.E (UnhandledException)`; see
      `RTException.DefaultBackstop`.
    - So a long-running program or thread that wants its cleanups to run
      on unexpected failures should handle `RuntimeError.E` at its top
      level.  Unwinding to that handler runs every FINALLY and LOCK on
      the way, as Java does.
    - Without such a handler, an unhandled exception stops the program
      at the RAISE without running them, with the stack intact, as SEH
      does and as C# does for unhandled exceptions.

    *Rationale* (Tony, 2026-12-08): Modula-3 lets the programmer choose
    between surviving with cleanups and failing fast, where Java always
    survives per thread.  The definition (2.3.7) stays the rule.  The
    note goes in `docs/`: a short page there, or the exceptions section
    of the user guide.
- **The back ends' EH architecture** (adopted by Tony, 2026-12-08;
  amended 2026-12-09 to "one ABI per target, modulo the EH model", see
  *Goal: one ABI per target* above; plan only, nothing switches now).
  1. *Intended architecture.*
     - *The EH model is chosen per target, and every back end on that
       target implements it.*  It is part of the target's ABI (contract
       item 2): one thrown object, one personality, one m3core runtime.
       The 2026-12-08 split, "M3C → `ex_frame`, LLVM → `ex_stack`", is
       per target now, not per back end.
     - *On an `ex_stack` target M3C keeps C++ EH*, the target's protocol.
       #1637 is fixed there by the cleanup encoding (item 2 below) plus
       a runtime check on the C path that reports an exception no
       handler takes at the RAISE.  Or it stays M3C's documented known
       deviation until LLVM is the default back end on that target.
     - *LLVM via MSIR on an `ex_stack` target.*  Conforming once FINALLY
       and LOCK are cleanup landing pads (#1637, above), and zero-cost.
     - *Plain-C M3C, on `ex_frame`* (conforming with #1635, portable C,
       no C++ runtime), fits targets where C is the only back end, so
       nothing else has to share its EH model.

     *What else makes M3C emit C++* (a first scan of M3C's output, 2026-12-09):
     - The Builder names M3C's output `.cpp` (`Builder.m3`, `CCodeName`),
       so gcc and clang compile it as C++ by extension, with or without
       `-x c++`.
     - `m3_loophole` is a function template, used by every `loophole`
       (`m3_loophole<T>(x)`).  It is not under `#ifdef __cplusplus`.  C
       would need a macro (gcc/clang `__typeof__` with
       `__builtin_memcpy`, or a union) and something for MSVC's C.
     - `struct _M3Exc` sits between an unguarded `} /* extern "C" */`
       and `extern "C" {` in the prelude.
     - `INFINITY`/`NAN` fall back to `#include <limits>` and
       `std::numeric_limits` for compilers without the builtins (old
       MSVC).  C has them in `<math.h>`.
     - `M3_ALIGNED` uses `alignas` only under `__cplusplus`, after the
       gcc/clang/MSVC attributes, so it is already C-ready.

     The definitive check is compiling M3C's `ex_frame` output with `gcc
     -x c` across the tree.
  2. *M3CG cleanup encoding.*  Not needed for the LLVM path after all
     (2026-12-16): MSIRObj does not go through M3CG, and MSIREH reads the
     scope kinds directly.  It is needed by item 1's runtime check for
     M3C, if that is chosen (M3C must know which catches are cleanups);
     not done with #1637.
     - *Today.*  `landing_pad`'s catch list is `{0}` for TRY FINALLY,
       LOCK and EXCEPT ELSE (master's `TryFinStmt`, `LockStmt` and
       `TryStmt`; on msir, `MSIRToM3CG.FinallyPad`).  So M3CG cannot
       tell a cleanup from a catch-all.
     - *Proposal.*  An empty catch list (`NUMBER (catches) = 0`) means a
       cleanup.
     - *Consumers.*  M3C, the M3CG readers and writers, MSIRToM3CG, and
       the integrated LLVM back end while it exists.  The gcc back end is
       `ex_frame` and is unaffected.
     - *Watch.*  `MSIRToM3CG.ExceptPad` passes the named handlers' uids
       only, so a TRY whose only handler is ELSE gives an empty list
       today.  Under the proposal it must pass `{0}` (catch-all).
     - *When.*  With 6b.4, when the types move to `M3CG` anyway.
  3. *Switching a target from `ex_stack` to `ex_frame`.*  It switches
     every back end on the target at once, since the EH model is the
     target's (amended 2026-12-09).
     - For a target where M3C is the only back end: once the measurement
       below shows the cost is negligible.
     - Target by target, each with the reverse two-phase bootstrap, and
       the config, CI and known-failures updates.
  4. *Measurement* (after d5.12.3, on magpie, AMD64_LINUX, M3C).  The
     concrete commands, the micro-benchmark and the results table are
     prepared and kept outside the tree until the run.
     - Build the same tree twice: `ex_stack` (current) and `ex_frame`
       (`M3_USE_STACK_WALKER` unset).
     - Measure:
       - (a) cm3 compiling itself plus the full-upgrade package set,
         wall and user time, 3 runs each;
       - (b) the m3tests run time;
       - (c) micro-benchmarks: a TRY/FINALLY loop, a LOCK loop, a call
         to a RAISES-checked procedure, and a RAISE caught one frame up
         (the raise path, where `ex_frame` should win);
       - (d) the text size of m3core, libm3 and cm3.
     - Also note any `volatile` or setjmp handling the `ex_frame` build
       needs.  M3C marks no local `volatile` in a procedure that calls
       setjmp.  C11 7.13.2.1 leaves a non-volatile local that is
       modified between setjmp and longjmp indeterminate, so check that
       the `ex_frame` path keeps such locals in memory.
     - The results go here as a table.
- Lowering is **target-conditional**: `Has_stack_walker` targets emit
  `invoke`/`landingpad`/`resume`; non-stack-walker targets fall back to
  setjmp scaffolding, with the same MSIR input.
- Personality function, for now: **`__gxx_personality_v0`** (the standard
  Itanium C++ personality, used directly).  The originally-planned
  `__m3_personality_v0` was not built; the C++ personality is sufficient
  because M3 exception identity is handled at the M3 dispatch level, not
  inside the personality function itself.  It is not the end state: the
  goal is a Modula-3 personality on the base unwind ABI, with no C++
  runtime (O22, decided 2026-12-04).

### A5. Module / init contract

- Compilation units have explicit `imports {…}` / `exports {…}` lists.
- Module-init order is delegated to **the existing RTLinker mechanism**.
  MSIR emits a per-module init procedure with the same name discipline
  M3CG already uses.
- **Globals containing traced refs** require both a write barrier on
  every store and registration with the runtime as a GC root. MSIR's
  `gc_slot T` global form encodes this; lowering emits the registration
  side-table and the barrier call.

### A6. Intrinsic surface

M3-distinctive ops that are *not* runtime calls in MSIR (so LLVM can fold
them):

- **Object/RTTI**: `dispatch obj, Type.method`, `narrow obj, Type`,
  `istype obj, Type`, `typecase` (lowered to chained `istype`+branch).
- **Bounds/checks**: `range_check value, lo, hi`, `nil_check ref`,
  `subscript_check index, bound`.
- **Open arrays**: `openarray.size oa, k`, `openarray.data oa`,
  `openarray.elem_addr oa, idx…`, `openarray.deref ref`,
  `openarray.new <T, rank>, sz…`.
- **Sets**: `set_union`, `set_intersect`, `set_difference`,
  `set_member`, `set_singleton`, `set_construct`.
- **Bitfields**: `BITS N FOR T` packed fields are lowered inline via
  shift/mask on `i8` loads/stores (no dedicated op); see ByteArrayFallback
  convention in the Implementation Notes section.
- **Conversions**: `convert from_type to_type` with a documented set of
  permissible (from, to) pairs.  Between integers (decided, Tony,
  2026-12-19), widening follows the source type's signedness: i1 and the
  unsigned kinds (W8 .. W64, Enum) zero-extend, the signed kinds (I8 ..
  I64) sign-extend; narrowing truncates.  `zext` and `sext` extend as
  they say, whatever the source.  An integer narrower than an address
  converts to one by the same rule (Tony, 2026-12-20).

Each has a documented LLVM lowering and a fallback runtime call when
inlining is not profitable.

### A7. Procedure attributes

- **`raises {E, …}`** — drives the `call`-vs-`invoke` decision at every
  call site.
- **`noreturn`** — for `RAISE`-only or HALT-only paths.
- **`cc cc_kind`** — calling convention (`m3`, `c`, `winapi`, …).
- **`gc "modula3"`** — present once we adopt an LLVM GC strategy; absent
  for MVP conservative-stack model.
- **`personality @__m3_personality_v0`** — present iff procedure
  contains a `try` envelope.

### A8. Non-local control

- **`ret_through_envelope value`** — return through enclosing FINALLYs.
- **`unwind_to label, args`** — non-local jump through enclosing
  envelopes (e.g. `EXIT` from `LOOP` inside a `TRY`).
- These are the only ops permitted to cross envelope boundaries.

### A9. Verifier

The verifier checks invariants the optimizer and lowering passes
assume. It is *the* place where MSIR's safety claims are mechanized;
without it, every downstream pass would have to defend itself.

- **Op-level structural invariants.** TYPECASE clauses must be
  exhaustive (or have ELSE); `try` envelopes must contain at least
  one handler or be `try_finally`; `narrow`'s target type must permit
  the source type after runtime check; `gc.load`'s operand must have
  type `gc_slot T`; `gc.store`'s operands must agree; `dispatch`'s
  selector must name a method present on the operand's static type
  or a supertype.
- **Type consistency.** Operand types match the op's signature;
  block-call argument types match the target's parameter list;
  procedure return types match `ret` operand types; address-space
  annotations propagate consistently through GEPs and bitcasts.
- **Cross-envelope control rules** (D8). Plain `ret`/`br` may not
  cross an envelope boundary; only `ret_through_envelope` and
  `unwind_to` may.
- **SSA dominance.** Every operand use must be dominated by its def
  (or be a constant, procedure parameter, or block parameter of the
  use's containing block).
- **GC contract** (D5, D6, D17). Traced types appear only in
  permitted positions; the gcmap and addrspace(1) annotations agree;
  `addrspacecast` from 1→0 happens only at documented ABI boundaries.
- **Procedure-attribute consistency** (D10, D16). Procedures with
  `try` envelopes carry the personality attribute; calls inside
  envelopes use `invoke` iff the callee may raise; reference
  parameters carry `nocapture`; etc.

The verifier may compute a *structured projection* of the CFG on
demand (raising to structured control flow in the LLVM / MLIR sense)
for checks that are easier to phrase tree-recursively — for example,
checking that nested TYPECASE clauses cover the type lattice. The IR
storage form is the CFG; the structured view is a verifier
projection, not a second storage form.

---

## Decided axioms

### D1. Object header is a single word holding a typecell pointer.

**Why:** Standard M3 layout; matches existing runtime; minimizes object
size; supports both dispatch and RTTI through one indirection.

**Consequence:** Dispatch lowers to plain `load` (typecell ptr) + `gep`
into method table + indirect `call`. NARROW/ISTYPE walk the super-chain
through this same field.

### D2. Typecell pointer is not a traced ref.

**Why:** Typecells are immutable globals; they do not move; barrier on
header reads would be pure overhead.

**Consequence:** Header reads are plain LLVM `load` (the
`!invariant.load` once planned here is not used; see O25), not `gc.load`. Method-table slot loads inherit this.

### D3. Subclass layout is prefix-extension.

**Why:** Single inheritance + standard M3 layout rule.

**Consequence:** `%Subclass = type { ...%Super, own_fields... }`. No
coercion code on subtype assignment; upcast is a no-op.

### D4. Method-table slot assignment is a lowering-pass concern.

**Why:** MSIR uses named selectors; slot indices depend on inheritance
traversal order. Keeping slot assignment out of MSIR allows MSIR-level
devirtualization to rewrite `dispatch` → direct `call` without committing
to numbers.

**Consequence:** Two lowering passes (debug vs release, or different
targets) may assign different slot numbers if the rule is deterministic;
runtime sees only computed selectors.

### D5. `gc_ref T` (register) is distinct from `gc_slot T` (memory).

**Why:** With software read barrier, the barrier check belongs at slot
reads, not at every use. Mixing the two would force unnecessary checks
or unsound elision.

**Consequence:** `gc.load` is the only barrier-emitting load op. Once a
traced ref is in SSA, uses are plain LLVM operations.

### D6. m3front-emitted gcmaps and typemaps reused unchanged.

**Why:** They are computed from semantic information m3front owns; format
is runtime-defined and orthogonal to backend choice.

**Consequence:** MSIR object layout must match m3front's expectations
(one-word header, prefix-extension fields, declaration-order packing).
Diverging from this layout requires regenerating maps.

### D7. M3 exception identity = global address; one C++ catch type.

**Why:** Matches existing `_M3Exc` runtime; scales to thousands of
declared exceptions; M3-level dispatch is a `switch`, which LLVM
optimizes well.

**Consequence:** Every M3 landingpad has the same C++ shape. Per-handler
work is M3-level SSA after the catch. `_Unwind_Resume` propagates when
no clause matches.

### D8. Plain `ret` / `br` may not cross EH envelope boundaries.

**Why:** Cross-envelope exits must run intervening FINALLYs. Forcing
explicit ops makes the lowering pass mechanical instead of clever.

**Consequence:** MSIR has `ret_through_envelope` and `unwind_to`; the
verifier rejects any `ret`/`br` that would cross an envelope.

### D9. FINALLY is duplicated, not shared.

**Why:** Each path (normal completion, return, propagation) has different
post-conditions. Sharing would require a join with a "what to do next"
parameter. Duplication is SSA-cleaner.

**Consequence:** Large FINALLY bodies inflate code size briefly;
outliner / SimplifyCFG recovers most of it.

### D10. `raises {…}` is a first-class procedure attribute.

**Why:** Drives the `call`-vs-`invoke` decision and the `personality`
attribute. m3front already computes it.

**Consequence:** Every cross-procedure call inside a `try` envelope can
be classified locally. No global EH analysis.

**Amended (2026-11-22):** what is implemented is the RAISES *check*.
`ProcSetRaises` takes the allowed exceptions' descriptors (`ExcDesc`), and
is called only when the front end decides the clause must be enforced, on
the same conditions as CG's `Procedure.StartRaises` (`doRaisesChk`, the
body may raise something else, not RAISES ANY); `ProcChecksRaises` says
whether it was.  Using the set for the call-versus-invoke choice is not
done: every call in a protected block is still treated as possibly
raising (see D26).  Tony to review the representation.

### D11. Stack-precise GC is not on the MVP critical path.

**Why:** Existing collector is conservative-on-stack by design; the
software barrier + to-space stack invariant make conservative scanning
correct. Statepoint precision is a refinement.

**Consequence:** MVP emits no `gc.statepoint`. `addrspace(1)` is present
on traced refs purely to forbid LLVM from confusing them with untraced
pointers. Statepoint adoption is a later pass that retains MSIR shape.

### D12. `addrspace(1)` for traced refs from day one.

**Why:** Costs nothing on MVP target; preserves every future GC option;
gives LLVM alias separation for free.

**Consequence:** Every MSIR-emitted LLVM type for a traced ref carries
`addrspace(1)`. Pointer arithmetic on traced refs is permitted only
through MSIR's GC ops or through the type system's prefix-extension
rule.

### D13. Open arrays are structural fat-pointer types.

**Why:** `openarray<rank> T = { data, sz0, ..., sz(rank-1) }` carries
shape in the type. `REF ARRAY OF T` is a heap object with a
typecell-header + size-prefix + inline data layout (single allocation).
Address arithmetic (`openarray.elem_addr`) and bounds checks
(`subscript_check`) are separate ops so range analysis can eliminate
checks without rewriting the address computation.

**Consequence:** Multi-dim is row-major with explicit per-dim sizes in
the dope. `openarray.deref` of a `REF ARRAY OF T` carries the heap's
`addrspace(1)` through to the data pointer. Size loads of `REF ARRAY
OF T` were to carry `!invariant.load`; not used for now (O25).

### D20. Structure lives in ops, not in control flow.

**Why:** The Modula-3 safety properties we care about (TYPECASE
exhaustiveness, narrowing safety, EH cross-region control, GC trace
completeness, opacity) are all op-level or type-level, not
control-flow-shape-level. Swift SIL and Rust MIR are both CFGs with
composite ops; they validate this design at the language-feature
level we care about (typed-SSA dispatch, structured pattern-match
dispatch, typed exception flow). Going full-tree IR would buy nothing
for these properties and would force every analysis pass into
structural recursion, foreign to the optimization infrastructure that
consumes the IR.

**Consequence:** Ordinary control flow (`IF`/`WHILE`/`FOR`) lowers in
m3front-to-MSIR translation to flat CFG with `br`/`cond_br` and block
parameters — same as SIL/MIR. M3-distinctive constructs (TYPECASE,
TRY/EXCEPT/FINALLY, SUBARRAY, dispatch, narrow, set ops, range /
subscript / nil checks, `gc.load`/`gc.store`) are *composite ops*
carrying their semantic content into the IR. The verifier (A9)
checks structured invariants on these composite ops; it may compute a
structured projection of the CFG on demand for checks that benefit
from tree-recursive phrasing, but the IR storage is CFG-shaped.
Source positions are carried diligently on every op so debugger and
IDE tooling can reconstruct source structure when needed.

### D19. Sets and subranges are typed in MSIR; range checks are explicit.

**Why:** Sets are *typed bit patterns* with a domain; subranges are
*typed integer-like values* with bounds. Encoding both in the type
system buys (a) constant set folding at compile time, (b) range-check
elimination via LLVM's range analysis when subrange types pin the
domain, (c) explicit policy on which ops are intrinsics vs runtime
calls.

**Consequence:** `set<T, lo, hi>` lowers to an integer scalar when the
domain fits in a word, to `[N x i64]` aggregate otherwise. Set
intrinsics (`set_union`, `set_intersect`, `set_difference`,
`set_member`, `set_singleton`, `set_construct`, `set_card`) lower
inline for small sets, runtime call for large. `subrange<T, lo, hi>`
is an MSIR type kind distinct from its representation; m3front picks
the representation. `range_check` is a separate op from `convert`,
emitted by m3front when narrowing semantics demand it (mirroring
`subscript_check` from D13). `convert` is unchecked. ORD/VAL are
convert ops; VAL on enum/subrange may carry a preceding `range_check`
that LLVM's range analysis eliminates when bounds are provable.
Cardinality is an explicit loop today; LLVM's loop-idiom recognizer
maps it to `llvm.ctpop` opportunistically. A dedicated `set_card`
intrinsic remains an option if recognition proves unreliable.

### D18. NARROW / ISTYPE / TYPECASE are first-class MSIR intrinsics.

**Why:** They are the place where Modula-3 semantics meet LLVM
reasoning. Encoding them as runtime calls (the C-backend approach)
hides everything from the optimizer; encoding them as IR ops lets
MSIR-level peepholes fold them when the static type pins the answer
and lets a chosen algorithm (chain walk / Schubert / Cohen) replace
itself wholesale without IR-level churn.

**Consequence:** `istype obj, Type`, `narrow obj, Type`, and
`typecase` (with parameterized clause blocks and a mandatory ELSE) are
MSIR ops. Lowering uses a single internal helper for the chain walk,
which a later pass can swap for Schubert numbering or Cohen's algorithm
without touching MSIR. NARROW failure is a runtime error (not a
declared exception); does not enter `raises {…}`. TYPECASE clause
order is first-match-wins, preserved as authored. Value-binding
clauses (`Dog(d)`) are parameterized blocks — the binding is a retype,
not a memory operation. Typecell pointer loads and super-chain link
loads were to carry `!invariant.load` so LLVM could CSE across calls and
loops; not used for now (O25).

### D17. SUBARRAY is a single MSIR op; ABI uniform in addrspace(0).

**Why:** SUBARRAY constructs a new fat pointer over existing storage —
no allocation. M3 restricts it to 1D, which keeps the op simple. Open
arrays cross procedure boundaries with their data pointer in
`addrspace(0)`, regardless of source, so the ABI is single-shape.

**Consequence:** `subarray oa, lo, count` lowers to bounds-check + GEP +
struct construction. Result inherits source data-pointer address space
within the procedure; an `addrspacecast` from 1 to 0 happens at every
cross-procedure call carrying a heap-derived open. Heap-derived
subarrays rely on conservative interior-pointer pinning (Bartlett),
matching the C backend's existing equilibrium. Statepoint adoption
(O11) eliminates the addrspacecast and replaces conservative pinning
with precise tracking; the MSIR shape doesn't change.

### D16. VAR / READONLY parameters lower to `ptr` with explicit modes.

**Why:** M3 reference parameters cannot escape, but they can alias each
other (`Swap(x, x)` is legal). LLVM has the right attribute vocabulary
to express this precisely.

**Consequence:** MSIR carries `var` / `readonly` as parameter-level
modes; the verifier enforces them. Lowering emits `nocapture`
universally on M3 reference parameters; `readonly` when MSIR says so;
no default `noalias` (per-call-site only, when m3front proves
non-aliasing). `VAR` of a traced-ref type is a stack-located slot
(addrspace 0) whose contents are addrspace 1; writes go through
`gc.store_through`. Capture-by-pointer (D15) and `VAR` are the same
lowering pattern from two source-language entry points.

### D15. Nested procedures are lambda-lifted at MSIR construction.

**Why:** M3 §4.13 forbids nested-procedure values from escaping their
enclosing scope, which makes lambda-lifting safe (no closure ever
needs to be a first-class value). LLVM has no static-link concept;
lambda-lifting maps cleanly to ordinary parameters.

**Why not LLVM's `nest` attribute + trampolines?**
LLVM's `nest` attribute exists specifically to enable the
`llvm.init.trampoline` / `llvm.adjust.trampoline` intrinsics, which
lower to a libgcc/compiler-rt helper (`__trampoline_setup`) that writes
a small machine-code stub into a stack buffer and then makes it
executable. This requires a writable+executable stack — a W⊕X
violation. On **ARM64 Darwin** (Apple Silicon) W⊕X is enforced in
hardware via PAC and MMU page permissions; there is no supported path
to an executable stack short of `MAP_JIT` + the
`com.apple.security.cs.allow-jit` entitlement (a JIT engine privilege,
not appropriate here). The same restriction applies on **AMD64 Darwin**.
Trampolines work on AMD64 Linux but not on any of the Darwin targets,
so they cannot be the uniform strategy. Lambda-lifting is portable
across all three primary targets and produces better IR for LLVM to
optimize.

**Consequence:** Each nested proc becomes a top-level MSIR procedure
with `internal` linkage and a lexical-mangled name (`Outer.Inner`).
m3front's existing capture analysis classifies each uplevel reference
read-only vs read-write; read-only captures pass by value, read-write
captures pass by pointer (forcing the source local to be address-taken
in the outer). Traced-ref captures fall out of the same rule:
read-only by value (`ptr addrspace(1)`), read-write by pointer to a
stack slot containing the traced ref (which the conservative scan
finds). After inlining, mem2reg reverses any address-take introduced
purely for capture support.

**Procedure values** (first-class `PROCEDURE`-typed value of a nested proc):
represented as a stack-allocated M3RT fat-pointer closure struct
`{CL_marker: i64 = -1, CL_proc: ptr = shim, CL_frame: ptr = env}`
at byte offsets 0 / IP (8) / IP+AP (16) on 64-bit targets.
`CL_frame` points to a capture-env array `[nCaps x ptr]` where each
slot holds the `alloca` address of a captured outer-proc variable.
`CL_proc` points to a *closure shim*: a generated `internal` function
with signature `(ptr %__env, explicit_params...) → result` that unpacks
the env array and tail-calls the lambda-lifted nested proc.

Call sites that receive a `PROCEDURE`-typed value (indirect calls) emit a
runtime CL_marker check: load the first `i64` of the callee value, compare
to −1.  If equal: extract shim and env, call `shim(env, args...)`.  If not:
call the raw function pointer directly.  This is always emitted for indirect
calls — distinguishing closure from plain proc pointer requires only the
marker check, which is free at direct-call sites that prove the callee is
a plain proc.

Stack lifetime is guaranteed by M3 §4.13: nested-proc values cannot escape
their enclosing scope, so the closure struct and env array can safely live
on the outer proc's stack frame.

**Implementation status (2026-05-19): D15 is fully implemented,**
**including first-class nested-proc procedure values.**

**Design rationale — hybrid lambda-lifting + closure shim (vs universal env-ptr):**

An alternative design would unify all nested-proc calls under a single `ptr %__env`
ABI (no capture params; the env pointer carries all captures for every call,
whether direct or indirect).  This eliminates the shim entirely — procedure values
can be represented as a plain `(proc_ptr, env_ptr)` pair without a runtime marker
check.

The hybrid (lambda-lifting for direct calls, shim only for procedure values) is
better for the common M3 case:

- **Direct calls are the norm.** Most nested procs in M3 are called directly in
  the same enclosing scope.  Lambda-lifting passes captures as ordinary scalar or
  pointer arguments: readonly scalars go in registers, LLVM can inline freely,
  and mem2reg promotes away any remaining indirection.  No alloca+store+load
  per call.
- **Env-ptr imposes baseline overhead on ALL calls.** With universal env-ptr,
  even a direct `inner(x)` must spill captures to a stack struct and pass a
  pointer.  LLVM's SROA may recover this — but only when the call site is
  inlined.  For non-inlined nested procs (library callbacks, recursion), the
  overhead is permanent.
- **Register allocation.** Lambda-lifting surfaces captures as named SSA
  parameters; LLVM assigns them to registers via the normal calling convention.
  Readonly scalar captures benefit especially (no memory traffic at all for
  direct calls).  An env-ptr treats all captures as memory loads inside the
  callee regardless of access pattern.
- **Inlining and constant propagation.** When the outer proc is inlined into
  a call site that holds a constant capture value, LLVM can propagate that
  constant through the explicit parameter.  With env-ptr the constant is
  hidden behind a pointer, blocking propagation until IPSCCP loads the env
  field — a harder analysis.
- **Shim cost amortized.** A shim is generated only when the proc value is
  actually taken (`ProcExpr.CompileMSIR` detects `IsNested`).  Procs that are
  always called directly never generate a shim; the hybrid has zero overhead
  for the pure-direct-call case.

**Future optimisation:** if capture analysis can prove a nested proc *never*
escapes (its address is never stored in a PROCEDURE-typed slot), shim generation
can be suppressed entirely.  The proc stays purely lambda-lifted at zero
procedure-value overhead.  This is O16 territory — deferred until post-MVP.

Lambda-lifting replaced the earlier static-link / frame-struct approach. The initial
implementation used `%__env: ptr` with byte-offset GEPs and a back-patched frame
alloca — that approach diverged from D15 and introduced three structural costs
(forced inline compilation, chained `%__env` for multi-level nesting, opaque GEPs
limiting LLVM optimization). All three are now gone.

**Current implementation** (`CaptureAnalysis`, `Procedure` and `MSIRBuilder`;
since D23, 2026-12-13):
- `Stmt.Capture(body, ca)` pre-scans the nested proc's AST, recording each
  up-level variable reference as `(Variable.T, written: BOOLEAN)` through the
  values' `capture` methods.  A direct call of a nested procedure adds the
  callee's captures (`Procedure.CaptureCallee`); naming one as a value adds
  them and its frame variable (`Procedure.Capture`).  The result is kept on
  the `Procedure.T`.
- `Procedure.CapturesMSIR` hands them to the builder as `MSIRBuilder.Capture`
  records: the variable's handle (`cg_var`), whether it is written, its
  storage type, its value's type if it passes by value, and its parameter's
  name.  `MSIRBuilder.BeginProc(..., caps)` generates one explicit parameter
  per capture and binds the handle to it in the inner procedure's context, so
  `Variable.Load`/`LoadLValue` work transparently.
- `MSIRBuilder.EmitNestedCall(callee, caps, args)` passes, for each capture,
  the handle's value or address in the caller's context, then the explicit
  args.
- Up-level variables in the outer proc are ordinary `alloca` locals; no frame struct.
- Multi-level nesting works naturally: inner-inner procs receive outer capture ptrs
  directly, without chaining.

**Bindings per procedure context (a consequence of lambda-lifting; D23,
2026-12-13).**  Lifted, a variable has a binding in each procedure that uses
it: its alloca or parameter in the procedure that declares it, and a capture
parameter in each nested procedure that captures it.  Master needs one
`CG.Var` per variable, reaching it up-level through the static link.  So the
MSIR handle, `MSIRBuilder.Var` (a `Variable.T`'s `cg_var`, as master's
`CG.Var`), holds a global binding, one per unit, and a local one that counts
only in the procedure context that made it.  Each context (`BeginProc`,
`BeginHelperProc`, a closure shim, `BeginModuleInit`) has a serial number;
binding a handle locally records on a trail the binding it replaced, and the
context's end unwinds the trail.  These are the bindings the per-procedure
`varMap` held, saved and restored around a nested procedure: no new
machinery, only the map moved onto the handles, as master's are on the
nodes.

**Parameter explosion note**: a proc that captures many up-level variables acquires
many extra pointer parameters. LLVM's inliner and middle-end (mem2reg, SROA)
typically eliminate this overhead after inlining — pointers are promoted back to
registers and indirections disappear. Frame-struct grouping (O16) remains available
as a future performance tuning step for hot paths where inlining does not apply.

**Read-only scalar capture optimisation** (implemented): captures classified
`written=FALSE` by `CaptureAnalysis` and of scalar MSIR type (integer, float, or
untraced pointer) are passed by value instead of by pointer, giving LLVM's alias
analysis better information; GcRef captures always pass by pointer so the
conservative GC scanner keeps them on the stack.

**Static links on the C path (2026-11-22).**  Lambda-lifting happens once,
in m3front while the MSIR is built, not in the lowering to LLVM.  Both
lowerings therefore receive lifted procedures, and the MSIR route to C
(MSIR -> M3CG -> M3C) needs no static link either:

- `MSIRToM3CG` declares every procedure at level 0
  (`cg.declare_procedure (..., 0, ...)`) and calls a lifted procedure as
  an ordinary call with its captures.  It emits none of M3CG's static-link
  operations or frame structs; in the lowered compiler's generated C, the
  only occurrences of "static_link" are the names of m3front's own
  procedures (`CG.Pop_static_link` and the like).
- Static links remain on the direct CG route (m3front -> M3CG -> M3C, as
  on master), with their frame structs and the undefined static link that
  #1243 hit at `-O2`.  They go only when step 6 of D25 makes MSIR -> M3CG
  the default and deletes the per-node CG methods.
- Until then the two conventions coexist and do not interoperate: a
  lowered unit calls a closure as `shim(env, args...)`, a CG nested
  procedure takes its static link last.  Per Tony (2026-11-21) this
  lowered/CG boundary is not bridged, so a build must be all lowered or
  all CG (a mixed build crashed in `Utils.WriteFile` calling
  `M3Build.InstallFile.Emit`).
- Costs: a procedure gains one parameter per capture.  LLVM removes most
  of that after inlining; a C compiler may recover less, not yet measured.
  O16 (grouping captures into a frame struct) is the fallback for hot
  paths that are not inlined.  Indirect calls test for a closure by the
  target's encoding (O18): a tag bit of the value, or on I386 and ARM32
  the `CL_marker` word behind master's guards.

### D14. Module descriptors are first-class MSIR entities.

**Why:** Init order, root registration, type registration, and
exception registration are all data, not code. Making them declarative
in MSIR keeps them auditable and lets RTLinker do the ordering it
already does.

**Consequence:** Each module emits exactly one constructor (registers
the descriptor with `RTLinker__AddUnit`); RTLinker invokes per-module
init procedures in dependency order. Init procs have no internal
idempotency guard. Descriptor schema is runtime-defined; MSIR matches
the bytes the existing `RTLinker.Module` record expects, so the
runtime needs no changes. Traced globals listed in the descriptor are
GC-root-registered during the init walk — no separate `@llvm.used`
machinery required. Cross-module name mangling matches the C backend
(`Module__Proc`, etc.) so MSIR-compiled and C-compiled translation
units link together during incremental adoption.

### D21. Opacity is per-site visibility, not per-type identity.

**Why:** In M3, *type identity is global; revelation is unit-local*. By
the time m3front compiles a unit, every revelation visible to that unit
has been resolved, so the full layout is already in hand at the
front-end. What "opaque from here" actually controls is **which ops are
legal at this site** — `field_addr`, `dispatch` on a privately-added
method, layout queries — not whether the type's structure exists in the
global type table. Encoding opacity in the type itself would force the
same Modula-3 type to appear as two distinct MSIR types depending on
which unit was compiling, breaking type-identity-based reasoning
(NARROW, ISTYPE, TYPECASE, GC descriptor identity) that already works
correctly on identity alone.

**Consequence:** One MSIR `Type` per global type identity, carrying
whatever structure the *defining* module knows. Each MSIR module
carries per-import **visibility records** of the form `{ Full,
PartialAsSubtypeOf(U), Hidden }`. The verifier consults visibility for
layout-dependent ops (`field_addr`, `dispatch` on hidden methods,
`sizeof`); identity-only ops (`narrow`, `istype`, `typecase`,
assignment, NIL, equality) are always legal regardless of visibility.
TYPECASE exhaustiveness automatically goes conservative when an opaque
type appears in the lattice — the mandatory-ELSE rule (D18) already
forces this with no special case. Descriptors are emitted by the
*defining* module; opaque-importing units reference the descriptor by
symbol and let the linker resolve it. No "runtime-supplied tracer"
hand-off, and no Swift-style `sealed`/`open` attribute matrix —
opacity in M3 is binary at any given site (revealed-here or not), and
the partial-revelation supertype is the only additional bit needed.

---

## Open questions

### O1. Object header alignment / packed-object support.

**Defer to:** Walkthrough that introduces a packed record or pragma
alignment override.

**Constraint:** Cannot break existing gcmap byte offsets.

### O2. NARROW/TYPECASE algorithm.

Choices: super-chain walk (MVP), Schubert numbering, Cohen's algorithm.

**Defer to:** Performance work after MVP correctness.

**Constraint:** Per D18, the algorithm lives in a single internal
helper (`__istype_walk`). Replacement must be wholesale of that helper
plus its sibling fast paths; must not require IR-level changes. Must
coexist with the existing runtime's RTType layout (RTType is the
source of truth).

### O3. Open-array dope vector ABI.

**Resolved by D13.** Multi-dim and pass-by-reference are pinned. SUBARRAY
remains open (see O13).

### O4. Nested procedures: lambda-lift vs static link.

**Resolved by D15.** Lambda-lifting is implemented: `Stmt.Capture`
pre-scans nested proc bodies; explicit capture params replace `%__env`; multi-level
nesting works naturally. See D15 for implementation details and the parameter
explosion note.

### O5. LOCK statement.

**Resolved.** Falls out of TRY/FINALLY lowering; `[x]` in the ROADMAP
checklist.  No dedicated walkthrough needed.

### O6. Module init order.

**Resolved by D14.** Module descriptor + per-module constructor +
RTLinker-driven topological init. No runtime changes.

### O7. LLVM version pinning.

**Defer to:** Tooling phase, after MVP.

**Constraint:** Current bindings target LLVM 13/18/22. The MSIR backend
should adopt the binding with the most stable opaque-pointer support
(LLVM 18+).

### O8. Bootstrap path: when does m3core get compiled by MSIR/LLVM?

**Defer to:** After MVP runs at least one whole package
(a small subset of `m3-libs/m3core`).

**Constraint:** Two-phase bootstrap protocol from `CLAUDE.md` applies.
Until then, MSIR ships as a non-default backend mode.

### O9. Unsafe constructs: LOOPHOLE, ADR, ADDRESS arithmetic.

**Partially resolved.** `ADR`, `LOOPHOLE` (rvalue and lvalue), and
`ADDRESS` arithmetic (`PtrToInt`/`IntToPtr`/`PtrAdd`) are implemented
and tested (`[x]` in the ROADMAP checklist).  The `addrspace(1)`
invariant is preserved: LOOPHOLE between traced-ref and non-traced types
is encoded as an `addrspacecast` at the LLVM level and documented as
unsafe.  Full UNSAFE module compilation (arbitrary pointer casts, `BITS
FOR` overlays) has not been walked through end-to-end.

**Remaining constraint:** A dedicated unsafe-module walkthrough to shake
out any remaining edge cases (self-referential packed types, LOOPHOLE
into aggregate types, ADDRESS-of formal params in unsafe context).

### O10. VAR / READONLY parameter lowering.

**Resolved by D16.** `ptr` with `nocapture` always, `readonly` when M3
says so, `noalias` only at proven call sites.

### O11. Statepoint adoption strategy.

**Defer to:** Post-MVP performance work.

**Constraint:** Must be a *transformation pass* over already-built MSIR;
must not require rewriting the IR's GC shape.

### O12. GC liveness of `gc_ref` derivatives across calls.

The specific hazard is now the `addrspacecast` from 1→0 at open-array
ABI boundaries (D17): once the data pointer is treated as untraced,
LLVM may drop the originating `gc_ref` from registers. Bartlett-style
conservative interior-pointer pinning catches this — the resulting
addrspace(0) pointer still lands on a heap page on the stack and the
collector pins. Same mechanism the C backend already relies on.

**Proper fix:** Statepoint adoption (O11) eliminates the addrspacecast
and tracks the heap pointer precisely.

**Constraint:** MVP must not regress relative to current C-backend
behavior. Stress-test under heavy GC; if interior-pointer pinning
proves unreliable, fall back to per-call-site keepalive intrinsics
until statepoints land.

**Note (2026-12-16; O11 and O12).**  When MSIR's dataflow framework is built
for these, give it from the start an explicit view of exceptional edges
(from A4's EH scopes and cleanup pads) and a "place" abstraction over address
chains (a base and its field/element path), so that a later static checker
for moves and borrow exclusivity (research, not planned) and optimisation can
reuse it.

### O16. Frame-struct grouping for high-capture nested procs.

When a nested procedure has many captures, bundling them into a single
struct passed by pointer reduces parameter count, improves alias
analysis (one `noalias` pointer instead of N), and reduces register
pressure.

**Defer to:** Performance work after MVP correctness.

**Constraint:** Must produce identical observable behavior to the
per-parameter form. Probably triggered by a heuristic on capture count.

### O14. Unhandled exception during module init.

If `@Module__init` raises an exception not caught inside its own body,
RTLinker presumably catches it and terminates the process with a
diagnostic. MSIR's lowering must match whatever the existing runtime
does — the program-visible behavior cannot change.

**Defer to:** Runtime audit of `RTLinker.m3`'s init loop.

**Constraint:** No new behavior; preserve existing message format and
exit code.

### O15. Generic instantiations.

Each instantiation `MyMap = Map(Key, Value)` produces a distinct
module-like compilation unit with its own descriptor. How is its name
synthesized; how does init order treat it relative to the generic
itself; how is its typecell deduplicated across translation units that
instantiate the same combination?

**Defer to:** Generics walkthrough.

**Constraint:** Must match existing CM3 generic-instantiation discipline.
Linker-level deduplication is probably the path of least resistance
(weak symbols / COMDAT).

### O13. SUBARRAY semantics.

**Resolved by D17.** Single MSIR op; uniform `addrspace(0)` ABI;
heap-derived subarrays lean on conservative interior-pointer pinning
until statepoints replace it.

### O17. Decoupling MSIR emission from the M3CG pass.

**Done (D25 step 6b, 2026-12-07 to 09; `CG` gone at `07769b65a7`).**  The
front end has no M3CG pass; master's driver carries MSIR's payload alone
(D29).  What follows is the record.  When this was opened, MSIR was
produced *during* the M3CG pass, not instead of it:

- **Driver interleaving.** `Module.Compile` calls `CG.Begin_unit` then
  `MSIREmit.BeginUnit`.  `Procedure.GenBody` brackets each procedure with
  both `CG.Begin_procedure` and `MSIRBuilder.BeginProc`, and runs
  `Stmt.Compile` (CG) and then `Stmt.CompileMSIR` over the same body.
  Nested procedures differ: CG defers them, MSIR compiles them inline
  (`GenBodyMSIR`, which guards against being triggered twice).
- **Shared layout state.** Module globals use the same offsets as the
  CG path (`t.offset`), so importers agree on them (MSIR's own dense
  packing collided).  These offsets are assigned during type checking
  (`Module.TypeCheck` → `Module.SetGlobals` → `Variable.AllocGlobalVarSpace`),
  not by the CG pass, so they are already backend-independent.  What does
  hang off the CG pass is `DeclareGlobalMSIR`, called from inside
  `Variable.Declare`.  The module GC map is built after `CompileModule`
  "so the offsets are final"; with offsets fixed at type check this
  ordering is probably unnecessary (to verify).
- **Type and runtime metadata.** Typecells and initProcs have MSIR paths
  (`Type.GenCellsMSIR`, RefType/ObjectType) but are kept at parity with
  the CG output, not generated independently.
- **Breadth.** About 97 m3front files outside `src/msir/` contain MSIR
  code, with about 174 `*MSIR` procedures; 36 expression files and 20
  statement files have `CompileMSIR` / `LValueMSIR` methods.

Decoupling likely means: (1) a layout phase that is independent of any
backend, assigning global, frame and typecell layout before emission;
(2) a separate driver path that runs only MSIR in MSIRObj mode; and
(3) unifying nested-procedure ordering.  The per-node `CompileMSIR`
methods are already separate from `Compile`, so most of the work is in
the driver and the layout state, not the per-node code generation.

**Survey (2026-11-20), MSIRObj mode.**  The per-procedure CG walk is
already skipped (`p.cg_proc = NIL`, so `GenBody` runs only its MSIR
half), but the module-level CG walk still runs into `M3CG_DoNothing`.
What MSIR takes from it, by static reading of the `*MSIR` procedures
(not yet confirmed by a build with the walk switched off):

- **(A) The driver itself.**  MSIR bodies are emitted inside CG's
  `Procedure.GenBody`, reached through `ProcBody.EmitAll` from
  `CompileModule`/`CompileInterface`; nested procedures through
  `LangInit` → `GenBodyMSIR` from `Scope.InitValues`.  The fragile
  ordering hangs off this: the `msirSkip`/`ProcMapContains` guard
  (`Procedure.GenBody`), `Variable.m3`'s "CG's ProcBody.EmitAll fires
  before GenBodyMSIR", the `msirInitDone` patch.
- **(B) Link information, needed by every backend.**  The `.m3x` /
  `.M3EXPORTS` notes are made from CG-side procedures: `note_type`
  (`Type.Compile`, via `Type.CompileAll`), `note_version_stamp`
  (`Value.Declare`), `note_revelation` (`Revelation.DeclareRevelation`),
  `note_opaque` (OpaqueType's `Compiler`), `note_opaque_magic`
  (`ObjectType.NoteOffsets`), `note_interface_use`
  (`External.GenInitLinks`), `note_unit` / `note_webinfo`
  (`Module.Compile`).
- **(C) Pure CG work, discarded.**  `DeclareGlobalData` segments, type
  `compile` methods (typecell declarations and their `Module.Allocate`
  offsets), revelation tables, coverage tables, `ProcBody` proc info,
  `Variable.GenGlobalMap`, `GenLinkerInfo`.  MSIR has its own
  equivalents (`DeclareGlobalsMSIR`, `GenCellsMSIR`, `SetModuleGcMap`,
  module hooks, the byte-producing `TipeMap`/`TipeDesc` entry points).
- **(D) Not dependencies.**  Global offsets (type check, above) and field
  offsets (type check).  No `*MSIR` procedure reads an offset the CG walk
  allocates (strings, constants, exception descriptors, typecells).

**Scoping (2026-11-22).**  A second reading confirms (A) to (D) and adds
one hidden dependency inside (B):

- **`used` marks.**  An imported value gets a version stamp, and a CG
  import declaration, only if it is marked `used`: `Value.Declare` returns
  early for an imported value that is not.  The marks come from two
  places.  `Scope.LookUp` sets `used` for any lookup made while
  `Scanner.in_main`.  That holds at type check (`Module.TypeCheck` sets
  it); whether it still holds during code generation is to check, as it
  decides whether runtime hooks are marked when looked up then.  MSIR
  reaches the hooks the same way as CG (`RunTyme.LookUpProc`, via
  `MSIRBuilder.HookProc`), so either way the two walks agree on them.
  But the CG load
  paths for variables also set it (`Variable.Load`, `LoadLValue`,
  `SetLValue`, `LocalCGName`), and their MSIR counterparts do not.  If the
  CG walk ever marks a variable that no lookup did, an MSIR-only walk
  would drop that import's version stamp, and the linker's consistency
  check would no longer cover it.  Probably rare (a variable reached
  without a name lookup), but not yet measured.  **Closed (2026-12-13,
  #70):** `Variable.Load` and `LoadLValue` are master's again and set
  `used`, as `Value.Load` does for every value, and the package builds
  record the same version stamps for every unit as before.
- Consequence for B: `Value.Declare` does two jobs, the link note
  (`note_version_stamp`) and the CG import declaration.  Decoupling needs
  them split, with the link note driven by `used` marks that both walks
  set the same way.

**Proposed first step (an experiment, not a change):**
1. Instrument the CG variable load paths to log each imported variable
   whose `used` mark they set for the first time (and log `in_main` at
   code generation); build the base packages and count.  Zero means the MSIR walk loses nothing; otherwise the
   cases show what the MSIR load paths must mark.
2. Behind a debug switch, skip the module-level CG walk in MSIRObj mode,
   keeping the link notes of (B), and compare the `.m3x`/`.M3EXPORTS`
   files and the `.msir` output byte for byte with the current build over
   the base packages.  This confirms or corrects the survey's static
   reading of (D).
   *Result (2026-11-22):* not zero.  Over the 13 base packages (plain C
   build at msir `27687db226`) the CG load paths are the first to mark 357
   distinct imported variables (`LoadLValue` 320, `Load` 38), all with
   `in_main` set, so `Scope.LookUp` does mark during code generation too.
   Every one is a variable of an interface that the compiling module
   exports (`TargetMap.CG_Size` in TargetMap.m3, `RTHeapRep.align` in
   RTCollector.m3, `Date.UTC` in DatePosix.m3), never a true import: the
   same variables as D28.  Not from `External.InitGlobals`: interface
   initializers must be constant, so CG puts an interface variable's
   initial value in the interface unit's data and the exporter's init
   procedure emits nothing for it (checked: a `[5..10]` variable exported
   by two modules).  The likely source is ordinary uses in the exporter's
   code (`CG_Size[t] := ...` in TargetMap.m3): an unqualified name
   resolves through the import scope to the `External` wrapper, so the
   lookup marks the wrapper, and only the CG load marks the variable.  So
   an MSIR-only walk would drop the exporter's version stamps for its own
   interface variables, weakening the linker's check that exporter and
   importers agree on them.  Fix, as part of B: the MSIR load paths mark
   the variable used, as the CG ones do; it has no effect until version
   stamps come from a link-notes pass rather than from `Value.Declare`,
   which records them only when the CG declaration (`t.declare ()`)
   succeeds.
   *Step 2, revised (2026-11-22):* skipping the module-level CG walk would
   also break MSIR output (`Variable.Declare` calls `DeclareGlobalMSIR`;
   `ProcBody.EmitAll` and `EmitBody` drive MSIR bodies), so instead every
   link note was logged with the compile phase that produced it, over the
   13 base packages with MSIR emission on (C mode).  Results:
   - `InitGlobal` emitted code 0 times: exporters never initialize
     interface variables at run time.  The 359 CG-only used marks come
     from procedure bodies (304) and module bodies (55).
   - `interface_use` (`GenLinkInfo`, `Interface.export`), `revelation`
     (`Revelation.Declare` only), `opaque_magic` (`GenLinkerInfo`,
     `Revelation.Declare`) and `generic_use` come from a few fixed places
     that do no code generation: easy to move.
   - Version stamps and type notes are a by-product of declaring values
     and types, recorded once per unit by whichever walk declares first,
     spread over about 12 phases (`Scope.Enter` 22k stamps,
     `ProcBody.EmitAll` 20k, `GenImports` 6k, `EndUnitMSIR` 3.5k, ...).
     The MSIR phases produce some of them already (`DeclareGlobalsMSIR`,
     `EndUnitMSIR`), because MSIR code calls `Value.Declare` and
     `Type.Compile`: the coupling runs both ways.
   - Limitation: first-declaration-wins means the log shows what B must
     cover, not what an MSIR-only walk would lose.
   Suggested direction for B: keep the declaration walk (`Scope.Enter`,
   `Type.CompileAll`, `Revelation.Declare`, the link-info calls) running
   against `M3CG_DoNothing`, as MSIRObj already does, rather than split
   `Value.Declare`; decouple only the code walk (A), so C is about
   procedure and module bodies.
   **Decided (Tony, 2026-11-22):** do not split `Value.Declare`.  Its link
   note and CG declaration are integrated by an explicit, long-standing
   decision; B keeps the declaration walk against `M3CG_DoNothing`, and
   the CG pieces are excised later (with step 6 of D25).
3. Only then estimate A to C.  If both checks are clean, A and C are
   mainly driver work in `Module.Compile`/`Procedure.GenBody`, and B is
   the `Value.Declare` split plus moving the other `note_*` calls out of
   the CG-side procedures.  Not yet measured: how much compile time the
   module-level walk costs.  (Superseded for B by the decision above.)

**Link info today (2026-11-22).**  The `.m3x` of m3middle built in
MSIRObj mode (CG bodies already skipped) against the same tree in C mode:
same 49 units; no variable stamp is missing, exported or imported
(TargetMap's own interface variables included), so the CG-only used marks
of experiment 1 do not in fact lose stamps.  The only differences are
runtime-hook imports: 2 missing (`RTHooks.ReportFault` in M3CG,
`RTHooks.CheckIsType` in M3CG_Tee, hooks only the CG code calls there)
and 122 extra (MSIR registers `CheckLoadTracedRef`, `CheckStoreTraced`
and `ScanTypecase` in every unit).  Import stamps that follow the code
actually emitted are harmless to the linker's checks.  Repeated over all
13 base packages (same tree, same compiler): no variable stamp is missing
anywhere.  Every missing stamp is an import of something only the CG code
refers to: runtime hooks (mostly `RTHooks.ReportFault`, `CheckIsType`,
also `AllocateOpenArray`), `Long.*` in Convert and DragonInt,
`Integer.Compare` in M3C, `CallExpr.BuiltinAlignDefault` (a procedure
used as a field default) in m3front's builtins, the constant
`M3x86Rep.NoStore`, and two anonymous types.  (Some MSIRObj builds then
fail to link against the C-built libraries of that install, by design of
the ABI guard; the `.m3x` is written before the link.)

**A: the plan (proposed 2026-11-22).**  With B decided, A is smaller than
the survey suggested, because in MSIRObj mode the per-body CG walk is
already off: `CG.Declare_procedure` returns NIL from `M3CG_DoNothing`, so
`Procedure.GenBody` and `Module.EmitBody` run only their MSIR halves, and
the CG-only bodies in the `ProcBody` queue (`Exceptionz` raisers,
`TryFinStmt` handler procedures) are scheduled only from CG statement code
that no longer runs.  What A still has to do:

1. *The `ProcBody` queue stays the driver.*  It is filled by the
   declaration walk, which B keeps, and it already reaches the MSIR bodies
   (`gen_body`).  No new walk is needed; A is the removal of CG work
   around it.
2. *Module init body.*  `EmitBody` still runs `Scope.InitValues` (CG
   compiles of module-global initializers, into `DoNothing`) and
   `External.InitGlobals` (which emits nothing: 0 times over the base
   packages).  Neither is needed for MSIR: its half of `EmitBody` already
   runs its own `Variable.InitValuesMSIR` (`LangInitMSIR`,
   `UserInitMSIR`, nested procedures) on the same scopes, and
   `InitGlobals` has no counterpart because there is nothing to do:
   interface initializers are constant, so interface variables are
   initialized in the interface unit's data, by CG and MSIR alike
   (`InitGlobal` finds `initDone` set).  `InitGlobals`/`InitGlobal` may be
   dead on master too; to confirm beyond the base packages before removing
   them with step 6.  Guard both on `x.cg_proc # NIL`, as the body already is,
   after checking that `Scope.InitValues` makes no link note the MSIR walk
   lacks (the inventory shows 27 stamps and 16 type notes there).
3. *Module-level CG tables.*  `ProcBody.EmitAll`'s procedure-name and
   proc-info tables, `Variable.GenGlobalMap`, `Coverage.GenerateTables`,
   `DeclareGlobalData` and the CG part of `GenLinkerInfo` produce only
   `DoNothing` output in MSIRObj mode.  Skip them there, keeping
   `GenLinkerInfo`'s link notes (`opaque_magic`, version stamps), which
   B needs.
4. *Nested procedures.*  With `inline_nested_procs` (the default), MSIR
   compiles nested bodies inline from `LangInit` (`GenBodyMSIR`), and the
   `msirSkip`/`ProcMapContains` guard in `GenBody` keeps the queue from
   emitting them again.  In MSIRObj mode that guard becomes the rule
   rather than a patch; the non-default `-inline_nested_procs` off path
   can stay as is.  (Superseded, 2026-12-19: the flag is retired and
   nested bodies always follow their parents; D29.)
5. *Validation.*  Both ladders; the `.m3x` comparison over all base
   packages (no lost stamps); and the compile-time measurement that C
   needs, before and after (MSIRObj, the base packages).

Size: a handful of guarded call sites in `Module`, `ProcBody` and
`Procedure`, none in the per-node `CompileMSIR` code.  The delicate part
is 4, and 2 needs the link-note check first.  C (skipping the discarded
work) is mostly delivered by 2 and 3.

Plan: see D25.

**Progress (2026-11-23): (B) parity.**  The link information (`.m3x`) of an
MSIRObj build is compared with the C build's by content
(`m3xcanon.py`: names and version stamps resolved, per unit).  Parity is
exact, except that MSIR must import at least the types C does (Tony,
2026-11-23): imported-type (`t`) records are used only by the linker's
"missing imported type" check, and C's set is a by-product of where its
prepare phase calls `PrepLValue`.  libm3 went from 1,279 differing records to
parity.  On the way: hooks looked up only when used (MSIREmit), and the MSIR
walk calls `Type.Compile` where the C walk does (lvalues, literals, locals,
formals, NEW, TYPECASE, `T.m`'s holder and object type).  The comparison
also found real bugs: B21 (RETURN range check), B22/B23 (NIL checks), B24
(VALUE argument range check), plus needless checks and barriers (B25, B26).
Remaining for (B): the same comparison across all packages.

**B3 folds into (A) under D29.**  The plan was to move the note calls out of
the CG-side procedures into a backend-neutral pass.  D29 says otherwise: the
procedures that make the notes (`Type.Compile`, `Value.Declare`,
`Revelation.DeclareRevelation`, `OpaqueType`'s compiler,
`ObjectType.NoteOffsets`, `External.GenInitLinks`, `Module.Compile`) are
master's entry points, which stay; at D25 step 6 their CG content becomes
MSIR's.  So the notes stay where they are, and what (B) needs is that the
MSIR walk reaches each of those entry points itself, as it now does for
`Type.Compile`.  That is (A): once the MSIR walk drives the unit, the
module-level CG walk is no longer needed in MSIRObj mode, and the parity
check confirms nothing was lost.

**A under D29: one driver, two payloads (decided, Tony, 2026-11-23).**
D29 rules out a separate MSIR walk with its own shape, so (A) is not "an
MSIR-only driver" in the sense of new code alongside master's.  It is
master's driver (`Module.Compile` → `CompileModule`/`CompileInterface` →
`ProcBody.EmitAll` → `Procedure.GenBody`/`Module.EmitBody`), each step doing
its C work, its MSIR work, or both, the way D29a made `Marker` serve both
walks.  At D25 step 6 the C halves go and the driver is unchanged.

- **Where things stand.**  In MSIRObj/MSIRAsm the per-body C walk is already
  off (`M3CG_DoNothing`), so `GenBody` and `EmitBody` run only their MSIR
  halves.  Since 2026-11-23 the module's MSIR declarations run where the C
  scope walk is, after `Revelation.Declare`, and `Variable.Declare` no
  longer calls into MSIR; EXIT and RETURN route through `Marker` in both
  walks; the `.m3x` matches C's in every base package except where a
  difference is decided (m3core's backend-selected units and `WINAPI`
  fingerprints; B31's empty constructor).
- **Decided: no mode predicate.**  The driver's C-only work
  (`DeclareGlobalData`, `Scope.InitValues` in `EmitBody`, `ProcBody`'s
  tables, `Variable.GenGlobalMap`, `Coverage.GenerateTables`, the CG part of
  `GenLinkerInfo`) keeps running into `DoNothing` in MSIR modes until D25
  step 6.  Guards would scatter transitional mode tests through master's
  code, and that work's side effects on front-end state (used marks, type
  compilation, link notes) are part of why the `.m3x` matches.  A step is
  dropped at step 6, so it is not guarded meanwhile.
- **Steps** (each checked by byte-identical `.msir` for libm3, m3quake and
  m3front, the `.m3x` comparison, then both ladders):
  1. *Nested procedures, a rule of the MSIR half.*  MSIR always compiles a
     nested body inline, from the MSIR walk of its parent's scope
     (`LangInitMSIR` → `GenBodyMSIR`; D29).  So the MSIR half of `GenBody`
     never compiles a nested procedure.  **Done**: this replaces the
     `ProcMapContains` guard and `GenBody`'s second, nested-only path (its
     own capture analysis for a nested body), whichever way
     `inline_nested_procs` is set.  MSIRObj output of libm3 and m3front is
     byte-identical (MSIRObj already went only through `GenBodyMSIR`); in
     the dual mode nested bodies are now emitted when MSIRObj emits them.
     `msirInitDone` stays: it is the MSIR walk's counterpart of
     `initDone`, not an ordering patch.  (Superseded, 2026-12-19: nested
     bodies are compiled after their parents, through master's `EmitBody`
     and `GenBody`, and `inline_nested_procs` is retired; see D29's table.)
  2. *D29a step 3* (TRY EXCEPT, TRY FINALLY and LOCK frames on `Marker` in
     the MSIR walk), so `Marker` describes the MSIR walk fully.  **Done**:
     `PushTry`, `PushTryElse` and `PushFinally` take the protected body's EH
     scope (`msirScope`); TryStmt pushes TRY or TRY ELSE, and
     `EmitFinallyMSIR` pushes FINALLY for TRY FINALLY and LOCK alike, as C
     does under ex_stack.  The MSIR emitters pass over these frames (the EH
     scopes run the FINALLY and LOCK code).  MSIRObj output unchanged.
  3. *Rehearse D25 step 6.*  Build the base packages in MSIRObj mode with
     the C-only steps skipped (a throwaway switch, not committed) and
     compare the `.msir` and `.m3x` with a normal build.  Each difference is
     a side effect of a C-only step (a used mark, a `Type.Compile`, a link
     note) that the MSIR half must make itself before step 6 can drop the
     C half.  (Timing those steps was dropped: step 6 removes them, so
     guarding them meanwhile would be wasted work.  A compile-time baseline,
     MSIRObj against C, is deferred.)
     *Result (2026-11-23):* the MSIR walk still depends on them.  Skipping
     `DeclareGlobalData`, the module body's C declaration, `EmitBody`'s
     `Scope.InitValues`/`External.InitGlobals`, `Coverage.GenerateTables`,
     `Variable.GenGlobalMap` and `GenLinkerInfo` over the 13 base packages:
     - `.m3x`: only m3linker unchanged.  Every package loses object-layout
       records (`O`/`o`, 313 in libm3: `ObjectType.NoteOffsets`, reached from
       `GenLinkerInfo`'s `Type.GenCells`), a few `C` and gains `w` records;
       m3front also loses 588 imported types and 837 imported version
       stamps.
     - `.msir`: 56 of 775 files change.  Object types the unit only sees
       through a revelation translate to `gc_ref void` instead of their
       struct (e.g. `AtomSetDef.T`): MSIR's type translation relies on the
       C walk having compiled the revealed types.
     So before step 6 drops the C halves, the MSIR half has to compile
     revealed object types and make the object-layout and import notes
     itself.
     *Attribution:* each step skipped alone (set and m3front): only
     `GenLinkerInfo` matters, and within it only `Type.GenCells`, a
     two-payload step already (`InitTypecell` and `InitTypecellMSIR` per
     cell).  Skipping only its C payload, `RefType`/`ObjectType.InitTypecell`
     (with `GenCellPtrs`), reproduces every `.m3x` difference and most of the
     `.msir` ones (7 files in set, 4 in m3front).  `ObjectType.InitTypecell`
     calls `NoteOffsets` (`note_opaque_magic`: the `O` records), and its
     `GenMethodList`/`GenInitProc`/`GenLinkProc` compile method defaults and
     field initializers (m3front's imported types and stamps); MSIR's named
     object types depend on that compilation too.  So step 6 is, here, the
     C content of `InitTypecell` becoming `InitTypecellMSIR`'s: the notes and
     the compilation stay in `InitTypecell`'s MSIR half.  The other C-only
     steps (`DeclareGlobalData`, `EmitBody`'s initialization,
     `Coverage.GenerateTables`, `Variable.GenGlobalMap`) change nothing.
     *Resolved (2026-11-25):* two of `InitTypecell`'s effects were not
     CG work and are now made outside its C payload.  `NoteOffsets` (the
     `O`/`o` records, and through `GetOffsets` the offsets MSIR's object
     types need, hence the `gc_ref void` translations) is a step of
     `Type.GenCells`, between the two payloads, so it is made once in every
     mode; it is not idempotent (each call adds an exported object), so it
     could not simply be repeated in the MSIR payload.  And MSIR's method
     suite (`FillMethodNames`, `GenLinkProcMSIR`) calls
     `Procedure.NoteUsedMSIR` for each default procedure where C's
     (`FillMethods`' `CGName`, `GenLinkProc`'s compile) loads it, as
     `ProcExpr.CompileMSIR` already does: that is what declares and imports
     the procedure, so m3front's imported types and stamps follow.  With
     the C payloads of `RefType`/`ObjectType.InitTypecell` and
     `GenCellPtrs` skipped (a throwaway `@M3skipc_cell`), all 13 base
     packages now build to byte-identical `.msir` and identical `.m3x`
     (`m3xcanon.py`: no record differs); a normal build's output is
     unchanged (set and libm3 byte-identical).  So at step 6 those C
     payloads can go as they are.
- **Dropped: moving MSIR registrations out of the declaration walk.**  A
  few procedures of the declaration walk register things with MSIR as they
  go (`Module.BuildImportLink` → `MSIREmit.RegisterImport`,
  `Revelation.GenList` → `MSIRBuilder.AddRevelation`).  With no mode
  predicate that walk runs in every mode, so these are a step doing both
  walks' work, as `Marker` does, and stay.
- **Not in (A).**  The dual mode (the C backend with `@M3m3front-msir`,
  which the MSIR -> M3CG ladder and the msircg fallback use) runs both
  halves until D25 step 6.

### O18. Closure-call lowering reads the procedure's first word.

**Implemented on msir-o18 (2026-12-27); not yet on msir.**  See *Done*
below.  Planned 2026-12-26, revised 2026-12-27.  Until then
`MSIRBuilder.EmitClosureCall` told a closure from a plain
procedure by loading the first word of the procedure value and comparing
it with `CL_marker` (-1), as the CG path does.

- It does **not** have the #1243/#1244 defect: each arm makes its own
  call (closures go through the shim with the env, plain procedures are
  called directly), so no undefined static link reaches a join.
- It still reads the code bytes of a plain procedure.  The C-output
  analysis in #1243 flagged the same pattern as undefined behaviour in C.
  In LLVM it works in practice, but it would fault on targets where code
  memory is execute-only.
- It skips the CG path's pre-checks (pointer 8-aligned, non-NIL), so
  calling a NIL procedure value is a bare SIGSEGV rather than a Modula-3
  runtime error.

Options: (a) reproduce the CG pre-checks, which keeps the code-byte load
but restores the NIL diagnostic and skips the load for unaligned code
addresses; (b) represent closures with a tag bit in the pointer, so the
test needs no memory access.  (b) changes the closure ABI shared with
C-backend code and the runtime, so it is a whole-system change.  (An
earlier version of this entry said code is at least 4-byte aligned on all
three primary targets; that is not so for AMD64_DARWIN and AMD64_LINUX,
see below.)

**Plan (Tony, 2026-12-26): (b) where the architecture allows it, (a)
elsewhere.**  Revised 2026-12-27 after Jay's comments on #1837: AMD64
tags the top bit instead (below).

- *Why not (b) everywhere.*  The tag is a bit of the procedure value, so
  every plain procedure's address must have it clear.  That holds only
  where the instruction set fixes code alignment:

  | Architecture | Low bit of a code address | Tag bit |
  |---|---|---|
  | AArch64 | 0 (4-byte instructions) | yes |
  | RISC-V, S390X | 0 (instructions 2-byte aligned) | yes |
  | PowerPC, SPARC, MIPS (not microMIPS) | 0 (4-byte aligned) | yes |
  | x86 (I386, AMD64) | not fixed: compilers usually align functions to 16, but gcc `-Os` uses 1, and a C function used as a procedure value (an `EXTERNAL` procedure) can be anywhere | no; AMD64 tags the top bit instead |
  | ARM32 (Thumb) | 1 for every Thumb function (the mode bit) | no |
  | Wasm | a function value is a table index, half of them odd | no |
  | C compilers whose function pointers are indices (e.g. ftlc) | as Wasm | no |

  Aligning every Modula-3 procedure on x86 (`-falign-functions`, LLVM's
  function alignment) would not cover C functions passed through a
  procedure-typed formal, which would then be taken for closures and
  crash.  `Target.Aligned_procedures` is FALSE for every target for the
  same reason.
- *Tagged targets* (AArch64, RISC-V, S390X, PowerPC, SPARC, MIPS): a
  closure value is the closure record's address plus 1.  The record keeps
  its M3RT layout (`CL_marker`, `CL_proc`, `CL_frame`), so only the value
  changes; dropping the marker word can follow.  The test is
  `(v AND 1) # 0`: no memory access, no NIL or alignment pre-check, and
  nothing that is undefined in C (MSIRToC does the AND on the value as an
  integer).  The closure arm reads `CL_proc` and `CL_frame` at offsets
  less 1.
- *AMD64: the top bit.*  Every user-mode address on AMD64 is below 2^47
  (2^56 with five-level paging), on NT, Linux, Darwin and FreeBSD alike;
  addresses with bit 63 set belong to the kernel.  So bit 63 of a plain
  procedure's address is always 0, whatever the function's alignment,
  C functions included.  A closure value is the closure record's address
  with bit 63 set; the test is `v < 0` taken as a signed integer (no
  memory access, nothing undefined in C), and the closure arm clears the
  bit before reading `CL_proc` and `CL_frame`.  A call is only made after
  the test, to a real function (a closure's shim on msir), so NT's
  Control Flow Guard sees a valid target.  (Suggested by Jay on #1837.)
- *Untagged targets* (I386, ARM32): keep the marker, and restore master's
  guards in `EmitClosureCall` and the other MSIR tests (option (a), as
  `CG.If_closure` does): an unaligned or NIL value is a plain procedure;
  otherwise read the first word and compare it with `CL_marker`.  The
  top bit does not serve I386: user space can extend past 2 GB (to 3 GB
  on Linux, and on NT for a `/LARGEADDRESSAWARE` program, to 3 GB or,
  under 64-bit Windows, 4 GB).
- *Wasm*: open, for the WebAssembly port (#1513).  Neither scheme fits:
  the marker read loads linear memory at an address equal to a table
  index.  C compilers whose function pointers are indices (ftlc, which
  Jay cited on #1837) are the same case.  What could work there is
  telling the two apart by size, since an index is small and a closure
  record's address is not.
- *Fallback, not planned*: 2.3.1 keeps every closure record on the stack
  (RTExFrame's hand-built one too), so "v lies within the current
  thread's stack" tells a closure from a procedure on every target.  The
  collector already keeps each thread's stack bounds (Jay's point on
  #1837), so it needs no new machinery: a load of the current thread's
  bounds and two comparisons per call through a formal, plus the
  alternate signal stack where one is in use.  That is more than the
  tests above.
- *Mechanics.*  A per-target `Target` constant (the encoding: low-bit
  tag, top-bit tag or marker), set with the other per-architecture facts, not by
  configuration, since it is part of the target's ABI and units of
  different targets never link.  Every place that makes or tests a
  closure follows it:
  - in MSIR, `MSIRBuilder.BuildClosureValue`, `EmitClosureCall` and the
    other marker tests (`EmitClosureFault`, procedure `=`);
  - on the CG path, `CG.If_closure` and wherever a closure is built for a
    nested procedure passed as an argument;
  - in the runtime, RTExFrame's `InvokeFinallyHandler` (builds one by
    hand), `RT0.ClosureMarker` and `ProcedureClosure`, and `M3RTCheck`'s
    layout check.

  All units of a build must agree, so a tagged target switches in one
  release: a new compiler, then m3core, as in a two-phase bootstrap.
  Test: m3tests' nested-procedure tests (with p465 and r018 to r022 once
  #1837 is on msir) on ARM64_DARWIN, ARM64_LINUX and S390X_LINUX (qemu)
  through C and MSIRObj; AMD64_LINUX and AMD64_DARWIN for the top-bit
  tag; and I386_LINUX for the restored guards.

**Done (msir-o18, 2026-12-27).**

- *Target.*  `Target.ClosureEncoding = {Marker, LowBit, TopBit}` and
  `Target.Closure_encoding`, set in `Target.Init` from the target name
  (`ClosureEncodingOf`): `AMD64*` TopBit; `ARM64*`, `AARCH64*`, `RISCV*`,
  `S390X*`, `PPC*`, `SPARC*`, `SOLsun`/`SOLgnu`, `MIPS*` LowBit;
  everything else Marker (I386 and the old x86 names, ARM32 and ARMEL,
  Wasm32, Alpha, IA64, PA-RISC, and any name not listed).  Not a
  configuration variable.
- *Front end.*  `MSIRBuilder` is the one place a closure is made or taken
  apart: `ClosureValue` encodes the record's address (`PtrAdd 1`, which
  keeps the record's provenance in LLVM; the top bit set by
  `ptrtoint`/`or`/`inttoptr`, the bit made by a shift so that no constant
  wider than the host's INTEGER is needed), `ClosureRecord` undoes it
  (`PtrAdd -1`; `xor` with the top bit), and `BranchIfClosure` is the one
  test, used by `EmitClosureCall`, `EmitClosureFault` (assignment and
  LOOPHOLE checks) and `ProcIdentity` (procedure `=`).  Tagged: `(v AND 1)
  # 0` or `v < 0` signed, on the value converted to INTEGER, no load.
  Marker: master's guards restored (unaligned or NIL is a plain procedure,
  then the first word is read).  The closure record is now allocated as
  words (`[3 x iN]`); as `[24 x i8]` it was aligned to 1, so neither the
  tag nor the alignment guard could rely on it (MSIRToC declared it
  `UINT8[24]` with no alignment).  Offsets come from `M3RT.CL_*`.
  `EmitClosureCall` still runs `CheckCallee` (NIL check, with
  `-check_procs`) before the test.
- *Lowerings.*  None changed: the test and the encoding are `Convert`,
  `IAnd`/`IOr`/`IXor`/`IShl`, `ICmp` and `PtrAdd`, which MSIRToC,
  MSIRToLLVM and MSIRToM3CG (with M3C, m3cc, M3x86 and M3CG_LLVM under
  it) already lower.  MSIRToC's test on ARM64_LINUX (p473's `Call`, plain
  C, ex_frame), with no read through the code pointer:

  ```c
  if (_t1 == 0) m3_fault(1476);           /* CheckCallee */
  _t4 = ((INT64)(size_t)_t1);
  _t5 = ((INT64)(((UINT64)_t4) & ((UINT64)((INT64)1))));
  _t6 = ((UINT8)(((UINT64)((UINT64)_t5)) != ((UINT64)((UINT64)((INT64)0)))));
  if (!_t6) goto L_cl_direct_2;
  _t7 = ((ADDRESS)((size_t)_t1 - 1));     /* the record */
  _t9 = m3_ld_ADDRESS((ADDRESS)((size_t)_t7 + 8));   /* CL_proc  */
  _t11 = m3_ld_ADDRESS((ADDRESS)((size_t)_t7 + 16)); /* CL_frame */
  ```

  and the record `M3_ALIGNED(8) UINT8 _t18[24]`, its value
  `(ADDRESS)((size_t)_t18 + 1)`.  LLVM (ARM64_DARWIN, MSIRObj): `ptrtoint`,
  `and i64 %t4, 1`, `icmp ne`, and `getelementptr i8, ptr %t1, i64 -1` in
  the closure arm.
- *Runtime.*  The record keeps its layout everywhere (`RT0.ProcedureClosure`,
  marker word included), so `M3RTCheck`'s layout check is unchanged; RT0
  says how a value encodes it.  RTExFrame's `InvokeFinallyHandler`, the
  one closure made by hand, keeps building it in the marker encoding
  (Tony, 2026-12-28).  It serves only `FinallyProc` frames (a FINALLY
  clause compiled as a nested procedure), which only master's front end
  makes, and every compiler that makes them uses the marker; msir makes
  `Cleanup` frames, which hold a plain procedure and no closure (O24,
  *FINALLY and LOCK without setjmp*).  So it runs only for code an older
  compiler built, as in a bootstrap's first stage on an ex_frame target,
  where that compiler also compiled RTExFrame.  (An earlier version of
  this branch learned the encoding at run time instead, from a closure
  the compiling compiler made; it found the marker in every such case.)
  No hand-written C in m3core knows the layout
  (ContextC's `Closure` is another thing); m3gdb is not built.
- *Bootstrap.*  The encoding is chosen by the compiler that compiles a
  unit, so a build is consistent exactly when one compiler compiled every
  unit, as `concierge upgrade` already arranges: its first stage builds
  the front packages (m3core first) with the installed compiler, whose
  encoding they all get (the release compilers', and msir's before O18,
  is the marker), and installs the new cm3 (standalone, so no shared
  m3core is loaded into it later); its second stage rebuilds them, m3core
  first, with the new cm3, which tags; `full-upgrade` then rebuilds
  everything else with it.  Checked from release bootstraps (d5.12.2 for
  AMD64_LINUX, d5.12.3 for I386_LINUX and S390X_LINUX, d5.12.4 for
  ARM64_LINUX) and from msir's pre-O18 compiler on ARM64_DARWIN.  A
  bootstrap tarball made by the new compiler should be consistent too
  (every unit is compiled by it, and `make-bootstrap --target` takes the
  target's encoding from `Target`), but none was made here.
- *Mixing.*  An m3core or library compiled before the switch, linked with
  code compiled after it, breaks where a closure crosses between them
  through a procedure-typed formal: new code takes an old (marker)
  closure for a plain procedure and calls its record; old code takes a
  tagged value for a plain procedure (master's alignment guard, on LowBit)
  or reads through it (msir's pre-O18 test; on TopBit a non-canonical
  address) and crashes.  Neither `M3RTCheck` (it compares RT0's source
  with the compiler compiling it, and the layout is unchanged) nor the
  linker (no interface changes) notices.  RTExFrame's FINALLY closures are
  made and called inside m3core, so they are consistent either way.
- *Tests.*  p473: plain procedures (a Modula-3 one; C functions, one
  placed at an odd address on x86 with gcc or clang) through value and
  VAR formals and `=` are never closures; closures at 301 depths on the
  main stack and 201 on a forked thread's are, all with one encoding, and
  no plain procedure has the closures' tag.  r023: a NIL procedure called
  through a formal is the checked runtime error ("Attempt to reference an
  illegal memory location", its line) on every encoding; a known failure
  with the gcc backend, whose configuration (as on master) does not pass
  `-check_procs`, so the call itself faults and the SIGSEGV handler
  reports it.  Boundaries: on TopBit no user address, so no closure
  record, lies at or above 2^47 (2^56 with five-level paging), so no
  closure's record can have bit 63 set; on LowBit the record is
  word-aligned, so `+1` neither carries nor crosses a page.
- *Results* (msir-o18):

  | Target | Encoding | Run | Result |
  |---|---|---|---|
  | ARM64_DARWIN | low bit | full-upgrade from msir's pre-O18 cm3; m3tests C, MSIRObj; LLVM link test | C 629/633, MSIRObj 632/633 (known only); link test passes |
  | ARM64_DARWIN | low bit | ex_frame (`M3_EX_FRAME`) full-upgrade, m3tests (M3C) | 633/633 |
  | ARM64_DARWIN | low bit | plain C (`-DM3_MSIRC`, ex_frame) full-upgrade, m3tests | 633/633 (995 test units through MSIRToC, none fell back) |
  | ARM64_LINUX | low bit | ermine: d5.12.4, full-upgrade C, m3tests | 629/633 (known only) |
  | ARM64_LINUX | low bit | ermine: d5.12.4, `ci-msirc-exframe.sh` (plain C) | EH test passes; 633/633 strict |
  | S390X_LINUX | low bit | magpie: `ci-s390x-qemu.sh` (MSIRObj, qemu-user) | 623/633 (the 10 known qemu failures) |
  | AMD64_LINUX | top bit | magpie: d5.12.2, `ci-msirc-exframe.sh` (plain C) | EH test passes; 633/633 strict |
  | AMD64_LINUX | top bit | magpie: d5.12.2, full-upgrade C, m3tests | 629/633 (known only) |
  | AMD64_LINUX | top bit | magpie: d5.12.2, `ci-ladder.sh` (MSIRObj) | passes (stages, fixpoint); MSIRObj 632/633 (p495, known) |
  | I386_LINUX | marker + guards | magpie: d5.12.3, full-upgrade C, m3tests | 629/633 (known only) |
  | I386_LINUX | marker + guards | magpie: d5.12.3, `ci-msirc-exframe.sh` (plain C) | EH test passes; 633/633 strict |

  CI (msir.yml, default jobs): run 52106305775 at 7bc3b23eda passed
  every job but three, fixed in 353fe1e626: r023 with the gcc backend on
  AMD64_LINUX and I386_LINUX (above), and p473's 1001 frames overflowing
  AMD64_NT's main thread stack under ex_seh (now 301 and 201); its
  ARM64_DARWIN ladder was cancelled by the runner.  AMD64_DARWIN, C and
  the MSIRObj ladder, passed there (the top bit on Darwin).  Run
  52113480749 at 0e5c8f6a9a: every job that has finished passes,
  those three included; the AMD64_DARWIN pair and ARM64_DARWIN's C job
  were still running when this was written.
- *Choices for Tony.*
  1. RTExFrame: decided (Tony, 2026-12-28), the marker there, with a
     comment, not the run-time probe (see *Runtime* above).
  2. Catching a mixed build: the link information already records the EH
     model (`MxIn.ReadEHModel`: "Compiling for ex_frame, but linking to
     ex_stack"); a line for the closure encoding, absent meaning the
     marker, would refuse an old library on a tagged target in the same
     way.
  3. The marker word on tagged targets: nothing reads it there now.  Dropping it saves a store and a word per
     closure but makes the record's layout depend on the target (M3RT,
     RT0, M3RTCheck and RTExFrame's record); I would keep it until the
     marker targets or the `FinallyProc` frames go.
- *What remains.*  Wasm (#1513) is Marker by default, where the marker
  read loads linear memory at a table index; a size test (an index is
  small, a record's address is not) would be a fourth encoding.  I386
  and ARM32 keep the marker read of code (now behind the alignment and
  NIL guards).  r023 with the gcc backend (above).

### O19. Target triple and data layout are hard-coded.

**Resolved (2026-12-23): from the configuration.**  `MSIREmit.BeginUnit`
chose the triple and data layout from a table of three targets
(`arm64-apple-macosx11.0`, `x86_64-apple-macosx10.15`,
`x86_64-unknown-linux-gnu`); any other target's IR had neither.  Now:
- *Two configuration variables*, `LLVM_TRIPLE` and `LLVM_DATALAYOUT`,
  documented in `cm3cfg.common`.  The Builder reads them, where defined,
  into `Target.LLVM_Triple` and `Target.LLVM_DataLayout`
  (`Target.SetLLVMTarget`), as #1815 reads `EXTENDED_ALIGN`, and
  `MSIREmit` takes them from `Target`: m3front keeps no target table.
  MSIRObj or MSIRAsm without `LLVM_TRIPLE` is a fatal error naming it.
- *Set* in ARM64_DARWIN, AMD64_DARWIN and AMD64_LINUX with the table's
  strings (their IR is byte-identical: 1,231 units of m3core, libm3,
  m3middle and m3front on ARM64_DARWIN), and in ARM64_LINUX
  (`aarch64-unknown-linux-gnu`), AMD64_FREEBSD (`x86_64-unknown-freebsd`)
  and S390X_LINUX (`s390x-unknown-linux-gnu`) with the layouts LLVM 22
  gives those triples.  Only 64-bit targets (O21).  No target's default
  back end changed.
- *Why the layout stays explicit, and optional.*  Measured with LLVM 22
  and 23: `llc` replaces a module's data layout with its own target's
  (even a wrong one; `-stop-after` shows the replacement), while `opt`
  keeps the module's (a little-endian layout on s390x stayed) and infers
  the triple's only where the module has none.  So the layout in the IR
  matters only to `opt`, under `-O`, and a stale one there would make
  `opt` and `llc` disagree.  The strings change between LLVM versions
  (s390x's gained `-S64` in LLVM 23; x86_64's gained `i128:128` in 18).
  The configuration's string is kept as the stated contract, so the IR is
  self-describing and a change in LLVM is seen, and
  `m3-sys/msir/test/check-llvm-target.sh` checks it against the installed
  LLVM (`llc` must know the triple; the layout must be what `opt` infers
  for it); each ladder job runs it for its target.  A configuration may
  leave `LLVM_DATALAYOUT` out: the IR then has no layout line, and both
  tools use LLVM's own.  MSIRToLLVM reads neither string itself.
- *Checked:* ARM64_LINUX natively (ermine, LLVM 22.1.8): the ladder from
  the d5.12.2 bootstrap, m3tests in MSIRObj 615/616 (p495, as on the
  other targets: `known-failures/ARM64_LINUX-msir`), C mode 612/616
  (master's four, `ARM64_LINUX-msircg`); an advisory ARM64_LINUX ladder
  job in `msir.yml` (`ubuntu-24.04-arm`, LLVM's own 22.1.8 release).
  AMD64_FREEBSD cross-compiled on ARM64_DARWIN: m3core's 288 units through
  MSIRObj to x86-64 FreeBSD ELF objects, and through `opt -O2` and `llc
  -O2`.  S390X_LINUX the same, with MSIRToLLVM's big-endian guard
  bypassed in a scratch compiler (s390x ELF objects; CheckRTLayouts
  passes); the guard stays, for two endian faults found in the IR (see
  O23's table; fixed 2026-12-24, the guard staying for the C convention
  and the exception model).
- *Left:* master's LLVM back end (`m3-sys/llvm/llvm22/src/Main.m3`) keeps
  its own table (`targetArr`; for AMD64_LINUX a layout without
  `i128:128`, which its LLVM-API code uses for struct layout); one source
  for both would pass `LLVM_TRIPLE` and `LLVM_DATALAYOUT` to `m3llvm`
  from the configuration's `m3llvm` procedure.  MSIRToLLVM's C++ type
  info for `_M3Exc` still chooses its form by `Target.System_name`
  (ARM64_DARWIN, AMD64_DARWIN, else ELF), and `MSIRCAbi` its convention;
  both are ABI facts, not the triple, but could key on it.

---

### O20. The role of m3middle once MSIR is the middle IR.

**Open (Tony, 2026-11-27); recorded, not acted on.**  Should msir become
the new m3middle?  Probably not: m3middle holds two different things, and
only one overlaps with msir.

- **Facts and arithmetic every stage shares** (keep in m3middle):
  `Target`/`TargetMap`/`TargetT` (sizes, alignments, calling conventions,
  the per-platform facts), `TInt`/`TWord`/`TFloat`/`TCardinal` (target-width
  arithmetic for constant folding), `M3RT` (the runtime's layouts), and
  `M3ID`, `M3FP`, `M3Buf`, `M3File`, `M3Process`, `M3Timers`.  The front
  end, both MSIR lowerings and every backend use them; msir itself imports
  `Target` and `M3RT` (the D32-D36 expansions read `M3RT`).  This is the
  foundation msir sits on.
- **The M3CG IR and its tooling** (about 10,000 lines: `M3CG`/`M3CG_Ops`,
  `M3CG_Check`, the text and binary readers and writers, the `Tee`,
  `MultiPass`, `DoNothing` and `AssertFalse` adapters).  This was the
  middle IR, and msir replaces it in that role.  Once the front end emits
  only MSIR (D25, O17), M3CG survives as the interface between
  `MSIRToM3CG` and the existing backends (M3C, the x86 integrated backend,
  m3cc), for as long as they exist.

Likely shape after D25: m3middle = target facts, runtime layouts, target
arithmetic, and M3CG as a backend interface; msir = the IR, its verifier,
printer, shared lowering passes (MSIRRuntime, MSIREH) and lowerings;
m3front produces MSIR.  Two decisions along the way:

1. **Where `MSIRToM3CG` lives.**  It is the bridge to the M3CG backends.
   A small package of its own would keep msir free of M3CG, so the
   dependency goes cleanly if M3CG is ever retired (if every backend
   consumes MSIR directly: LLVM does, C and x86 would need MSIR-native
   backends; a separate, much later decision).
2. **Whether `Target` sheds its M3CG vocabulary** (`CGType`, the
   `cg_type` fields), leaving the target facts backend-neutral.  Worth
   doing when M3CG becomes backend-only, not before.

### O21. MSIRToLLVM on 32-bit targets.

**Open (Tony, 2026-11-27).**  At D25, 32-bit targets reach code through
`MSIRToM3CG` and the C backend; LLVM stays on the 64-bit `ex_stack` targets
(ARM64_DARWIN, AMD64_DARWIN, AMD64_LINUX).  Nobody needs LLVM code on a
32-bit target yet (master's own llvm CI job is AMD64_LINUX only).  But the
path to it should stay open, so the 32-bit review (Status table) makes the
shared pieces target-parametric now.  Getting a first 32-bit target,
I386_LINUX, through MSIRToLLVM takes these steps, in order:

1. **MSIR emission free of 64-bit assumptions** (shared with the
   MSIRToM3CG work, so done by the 32-bit review).  `m3front/src/msir`
   (MSIRType, MSIRBuilder, the CompileMSIR methods) and `m3-sys/msir` take
   every width from `Target` and every layout from `M3RT`: no `TI (64)`
   for INTEGER or ADDRESS, no 8-byte constants for word or pointer sizes.
   LONGINT stays i64 while INTEGER becomes i32, so the two must be
   distinct throughout (arithmetic, conversions, constant folding, sets
   and subranges based on LONGINT).
2. **A target description per target** (O19).  The LLVM triple and data
   layout come from the target (its config or a table keyed by
   `Target.System_name`), not from hard-coded strings (done, O19:
   `LLVM_TRIPLE` and `LLVM_DATALAYOUT` in the configuration; I386_LINUX's
   would be `i686-pc-linux-gnu` with its layout).  The data layout
   must agree with `Target`'s sizes and alignments, notably LONGREAL's
   4-byte alignment on i386 Linux; CheckRTLayouts (D24) checks the RT0
   tables against M3RT and must pass on the new target.
3. **MSIRToLLVM itself target-parametric** (the 2026-11-27 review, its
   F15 and others).  The open-array dope is `{ ptr, iN x rank }` with
   N = `Target.Integer.size`.  Method offsets and other RT0 fields take
   their LLVM type from RTFieldLLType, not `i64`.  Atomic alignment comes
   from `Target.Address.align`, set indices from `Target.Integer.size`,
   and debug-info basic-type sizes (BBits) from `Target`.  Steps 1-3
   are mechanical and can be checked on a 64-bit host by
   cross-compiling to I386_LINUX and reading the `.ll`.
4. **Exception handling on the target: the real work.**  MSIRToLLVM
   lowers EH only to C++ zero-cost unwinding (MSIREH: `invoke`,
   `landingpad` and `resume` with `__gxx_personality_v0` and `_M3Exc`).
   LLVM supports that on i386 and ARM32 Linux, but cm3's runtime support
   for `ex_stack` exists only on the three 64-bit targets.  Two routes:
   (a) port `ex_stack` to I386_LINUX: an `RTStackC` for it over
   libunwind, `RTExStack`, `HAS_STACK_WALKER` in m3core's runtime
   m3makefile, `M3_USE_STACK_WALKER` in the I386_LINUX config, and the
   C++ typeinfo for `_M3Exc` on i386 (Itanium ABI, as on AMD64); or
   (b) a setjmp-based (`ex_frame`) lowering in MSIREH for LLVM, like
   MSIRToM3CG's.  (a) is the natural route on Linux: it also gives the C
   backend zero-cost EH there.  I386_NT is a separate project: LLVM emits
   no EH tables for `i686-pc-windows-msvc` from MSIREH's landing pads
   (2026-12-24).  AMD64_NT needs no new lowering (O22, "MSIRToLLVM on the
   MSVC triple").
5. **Calling convention and ABI.**  Struct arguments and results
   (`sret`, byval) as the C backend passes them on i386 Linux, so
   LLVM-built and C-built units link together; LONGINT and LONGREAL
   arguments in pairs of words; any target-specific `cc`.
6. **Configuration.**  An I386_LINUX config with `M3_BACKEND_MODE =
   "MSIRObj"` (and MSIRAsm), `llc` for the i386 triple, and the link
   flags for libunwind.
7. **Validation.**  The MSIR ladder (three-stage bootstrap, m3tests, IR
   fixpoint) on I386_LINUX in MSIRObj mode, in an i386 container or
   cross-built from AMD64_LINUX, non-gating until it is green.

Steps 1-3 come out of the 32-bit review for free.  Steps 4-7 start only
when a 32-bit LLVM target becomes a goal.

### O22. The unwinder, once the LLVM path no longer needs C++.

**Recorded (Tony, 2026-11-27).**  MSIRToLLVM's exceptions use the C++
personality (`__gxx_personality_v0`) and libstdc++/libc++ (`__cxa_throw`).
The aim is for the LLVM path not to depend on C or C++ at all.  Two
separate pieces of the platform are involved:

- *Raising and catching* needs only the Itanium unwind ABI
  (`_Unwind_RaiseException`, `_Unwind_GetLanguageSpecificData`, ...) and a
  personality routine.  A Modula-3 personality (`__m3_personality_v0`,
  reading the LSDA tables LLVM already emits) can be written in Modula-3
  against that ABI, which every target already provides: libgcc_s on Linux
  and the BSDs, libSystem on Darwin.
- *Walking frames* (`unw_*`: step a frame, read its SP, IP and saved
  registers) is libunwind's API, in libSystem on Darwin and in libunwind on
  Linux (#1418 made it a dependency of AMD64_LINUX's C backend, deliberately).
  Today it serves only stack dumps, but precise GC roots need it: walking
  the stack, finding each return address's stack map, and reading the
  traced slots relative to that frame's SP.  `_Unwind_Backtrace` gives the
  IP and CFA but not the registers, so it would constrain the stack maps.

So keep libunwind and build the precise-roots work on `unw_*`.  One
caution: AMD64_LINUX links nongnu libunwind (`-lunwind`), which also
exports the `_Unwind_*` symbols libstdc++ takes from libgcc_s.  Two
unwinders in one process work today but are a known source of subtle bugs;
when the C++-free personality lands, choose a single unwinder deliberately
(LLVM's libunwind provides both APIs from one library, as Darwin's does).

**Revised (2026-12-23): precise roots don't need `unw_*`.**  The reason
above ("`_Unwind_Backtrace` gives the IP and CFA but not the registers")
was wrong.  Inside `_Unwind_Backtrace`'s callback, `_Unwind_GetGR (ctx, r)`
is the value `r` has in that frame at its call site, `_Unwind_GetCFA (ctx)`
is that frame's SP at the call, and `_Unwind_SetGR` writes through to the
frame's save slot.  Tested against ground truth recorded at every call
site (scratch `getgr.c`, 2026-12-23), with every callee-saved register live
across 50 frames, in direct walks, inside signal handlers, and at about
66,000 asynchronous stopping points: libgcc's unwinder on AMD64 Linux
(gcc 13, libgcc_s 14) and AArch64 Linux (gcc 11, libgcc_s 12) returned
every value, x19-x29 and d8-d15 included, with no mismatch in about 49M
register checks, two to three times faster than nongnu libunwind's
`unw_*`.  Findings:
- `_Unwind_Backtrace` walks only the calling thread, so **each thread scans
  its own stack**; the collector can't walk another thread with it.
- **Cooperative suspension is the intended model:** threads stop only at
  safepoints (calls, allocation, polls the compiler inserts at procedure
  entry and loop back-edges) and scan themselves there, with stack-marking
  so a scan stops at frames already scanned and unchanged.  Then unwind
  tables need only be exact at call sites, which every compiler's
  ordinary tables are (exceptions need them), and the scan runs in normal
  code, not a signal handler.  Threads blocked in C or system calls count
  as at a safepoint, having saved their state on leaving Modula-3 code.
  Only preemptive, signal-based suspension would need tables exact at
  every instruction (gcc's default; LLVM only with `uwtable(async)`) and a
  lock-free table lookup in the handler (libgcc >= 12 with glibc >= 2.35,
  via `_dl_find_object`).
- Read SP with `_Unwind_GetCFA`: libgcc's `_Unwind_GetGR` on the SP
  register crashes (the column has no saved location).
- LLVM's libunwind is the weaker single unwinder, not the better: versions
  14 and 18 mis-unwind a frame interrupted by a signal (they look up the
  CFI for pc-1 even there), and their `_Unwind_SetGR`/`unw_set_reg` change
  only the cursor's copy.  nongnu libunwind 1.3.2 on AArch64 was
  unreliable too.

So the single unwinder on Linux is the base ABI's (libgcc's), for
exceptions, dumps and roots alike; AMD64_LINUX can drop libunwind and
libunwind-dev once the `_Unwind_Backtrace` walker is fixed (#1820: dump
loop, `CurrentFrame`, names) and steps linearly (#1800), as Jay's #1818
proposes.  On the LLVM path the same holds: the Modula-3 personality and
the root scan both run on whatever supplies `_Unwind_*`, libgcc_s on
Linux and libSystem on Darwin, with no reason to link LLVM's libunwind.
This supersedes "keep libunwind and build the precise-roots work on
`unw_*`" above.

**Decided (Tony, 2026-12-04; Peter shares the aim).**  Independence from
other languages' runtimes is a goal, not just an option.  m3core and the
LLVM path may depend on the operating system's interface and on the
language-neutral unwinder, and nothing beyond that from C's or C++'s
libraries:
- *Allowed:* the Itanium base unwind ABI (`_Unwind_*`, from libgcc_s,
  LLVM's libunwind or libSystem), libunwind's `unw_*`, and on Windows the
  OS's own unwinder (SEH), which plays the same role there.
- *Not wanted:* the C++ runtime (`__cxa_throw`, `__gxx_personality_v0`,
  `std::terminate`), and C-library extensions that wrap the unwinder,
  such as glibc's `backtrace()`.
- *Exceptions:* the end state is `__m3_personality_v0` over
  `_Unwind_RaiseException`, with the LSDA tables LLVM already emits, so
  that an LLVM-built program links no C++ library.  On MSVC targets, an
  M3 handler on SEH, not C++'s funclet personality (shown feasible
  without funclets, 2026-12-24: "MSIRToLLVM on the MSVC triple" below).
- *Stack walking:* on Linux, the base ABI's unwinder: `_Unwind_Backtrace`
  with `_Unwind_GetIP`, `_Unwind_GetCFA` (the CFA in place of the SP,
  #1572) and `_Unwind_GetGR`, for stack dumps and for precise roots alike
  (the 2026-12-23 revision above: libunwind's `unw_*` is not needed for
  roots, and AMD64_LINUX can drop it, as #1818 proposes).  `unw_*` where
  libunwind is the system unwinder (libSystem on Darwin), and
  `RtlVirtualUnwind` on NT; targets with neither use `no_walker`.
  (Corrected 2026-12-25: this bullet still named `unw_*` as the walker of
  record for precise roots, the reason the revision withdrew.)
- *The C backend* is exempt by its nature: its `ex_stack` is C++
  `try`/`catch` in the generated code, so it keeps `_M3Exc` and the C++
  personality.  It remains the fallback and the bootstrap (D27), not the
  model for the LLVM path.

*Prior art: Peter McKinna's `ex_stack_llvm` (recorded 2026-12-06).*  Peter
wrote zero-cost exceptions without the C++ runtime for the earlier LLVM
back ends (`m3core/src/runtime/ex_stack_llvm`, restored in `7753dd157f`).
The back end emits DWARF unwind tables and, per procedure, a
`gcc_except_table` whose type table holds Modula-3 exception uids.
`RTExStack.Raise` walks the stack with libunwind
(`RTStack.CurrentFrame`/`PreviousFrame`); `RTEHScan.ScanEHTable` (about
460 lines of Modula-3) reads each frame's LSDA for a handler of the uid;
`ResumeRaise` walks to that frame again, sets the exception and the landing
pad, and jumps there with `RTStack.Unwind`.  `__m3_personality_v0` is a stub
(`walker/RTStackC.c`), since `RTEHScan` does the dispatch.  It does not
build today: #1380 removed `RTStack.Unwind` (it would come back as
`unw_set_reg` and `unw_resume`), and no configuration selects it.  Peter
(2026-11-28) offered whatever parts MSIR can use; he wrote it to be "all M3
and fast".
- *Two designs.*  Peter's searches from Modula-3 over `unw_*` and resumes
  with libunwind, so it needs `unw_*`'s register access on every target.
  The end state above lets `_Unwind_RaiseException` run its two phases
  (search, then cleanup) through `__m3_personality_v0`, which needs only the
  base ABI, every target's, and keeps FINALLY's cleanups on the platform's
  own path.  Either way the LSDA reader is the same work, and `RTEHScan` is
  the starting point for the personality's.
- *What MSIRToLLVM changes.*  Its landing pads catch `_ZTI6_M3Exc` (C++
  type info) and RAISE throws through `__cxa_throw` (`RTStack__ThrowM3Exc`).
  With the personality, the type table holds Modula-3 uids, as Peter's
  back end wrote it, the raise allocates its own exception header and calls
  `_Unwind_RaiseException`, and the personality matches the uid against
  the exceptions the landing pad's EXCEPT clauses name.  `_M3Exc` and the
  C++ type info go.

*The C back end, if C++ goes everywhere.*  The C back end's zero-cost
exceptions are C++ `try`/`catch` in the generated code; plain C has no
zero-cost form.  So a cm3 with no C++ anywhere means LLVM where exceptions
must be zero-cost and setjmp C (`ex_frame`, a cost on each TRY) as the
portable fallback: O24's plain-C option.  The exemption above stands until
that is chosen.

*An alternative within C++: one C++ type per Modula-3 exception*
(2026-12-20; for discussion, not adopted).  Today every Modula-3 exception
is thrown as the one C++ type `_M3Exc`, and a TRY-EXCEPT is `catch
(_M3Exc&)`, a test of the exception's uid, and a rethrow if it does not
match.  So in C++'s search phase every TRY-EXCEPT is a handler for every
exception (p495), and an exception that passes through n such scopes is
caught and rethrown n times (the per-frame cost behind #1755).  Giving each
exception its own type lets the standard personality match by identity:
- *Types.*  `struct M3Exc_<uid> : _M3Exc {}` per `EXCEPTION`, named by the
  exception's uid.
- *Raise.*  The runtime raises without knowing the static type, so each
  exception's descriptor (`RT0.Exception`) gains a compiler-generated
  thrower, `M3Throw_<uid> (act) { throw M3Exc_<uid>{act}; }`, which
  `RTStack__ThrowM3Exc` calls.  This is a runtime record change: compiler and
  runtime change together, link-incompatibly, like #1747.
- *Handlers.*  `EXCEPT E1 => ... | E2 => ...` is `catch (M3Exc_E1&)` and
  `catch (M3Exc_E2&)`, with no test and no rethrow; `ELSE` is `catch
  (_M3Exc&)`.  A RAISES clause is `catch (M3Exc_Ei&) { throw; }` for each
  listed exception and then `catch (_M3Exc&)` raising BlockedException: a
  handler at the procedure boundary, as #1635 has it.  `RuntimeError.E` is
  one more exception.
- *FINALLY and LOCK.*  A destructor is a cleanup, which the search phase
  skips; with no handler, the Itanium ABI calls `std::terminate` without
  unwinding (MSVC likewise), so nothing has run and the stack is the
  raise's, as the language wants.  So LOCK, and a FINALLY whose body
  neither leaves the procedure (RETURN, EXIT) nor can raise, become a
  guard object's destructor.  The rest stay `catch (...) { S2; throw; }`:
  a destructor cannot return from its procedure, and one that raises while
  an exception unwinds is `std::terminate`, where the language makes S2's
  outcome supersede S1's.  Which FINALLY bodies qualify is known at compile
  time.
- *Type identity across images.*  Itanium matches by type info; it must be
  emitted `linkonce_odr` with default visibility to match across
  `libm3core` and the program (the AMD64_DARWIN x86_64 form above; arm64's
  hidden, name-compared form also works).  MSVC compares type descriptor
  names, which works across DLLs.  Cost: about 100 bytes of type info per
  exception, emitted weakly where used.
- *What it fixes.*  Handler matching (p495), and LOCK and simple FINALLY no
  longer handlers (p452's case), with zero-cost TRY kept and the
  catch-and-rethrow chains gone.  It does not fix a FINALLY whose body
  RETURNs or EXITs (r014, r015): in C++ source only `catch` runs code that
  may then leave the procedure.  Only lowering below C++ (LLVM's cleanup
  landing pads, which may branch anywhere) or `ex_frame` conforms there.
- *For MSIRToLLVM.*  The same per-exception type info in its landing pads'
  catch clauses would fix p495 under `__gxx_personality_v0`, with no
  personality of our own, at the price of the C++ runtime dependency this
  section means to drop.  So at most an interim step on the way to
  `__m3_personality_v0`.
- *For M3C.*  The strongest form of a conforming C++ back end: everything
  but FINALLY-with-RETURN/EXIT, which could get a warning on `ex_stack`.
  Relevant if C stays on `ex_stack` anywhere (#1757).

*Which targets can have the personality* (Tony, 2026-12-20).  It needs an
LLVM back end for the CPU, a language-neutral unwinder (`_Unwind_*` or
SEH), and, until O21, a 64-bit target.  For the targets CI builds:

| Target | Through MSIRToLLVM | What it takes |
|---|---|---|
| AMD64_LINUX, ARM64_LINUX, AMD64_FREEBSD, S390X_LINUX | yes | the base ABI (`_Unwind_RaiseException`, DWARF tables), as above |
| ARM64_DARWIN, AMD64_DARWIN | yes | the same, through compact unwind with DWARF fallback |
| AMD64_NT, ARM64_NT | yes | an SEH language-specific handler of our own over the Itanium-style tables LLVM already emits for the MSVC triple, with no funclets and no second EH lowering (measured 2026-12-24, below; ARM64_NT emission checked, not run) |
| AMD64_MINGW | yes, with some work | Itanium-style tables over SEH: the personality behind an SEH wrapper, as LLVM's `__gxx_personality_seh0` |
| I386_LINUX | after O21 | DWARF unwinding, once MSIRToLLVM does 32-bit |
| I386_NT | not realistically | 32-bit Windows SEH is frame-based (registration records through `fs:[0]`), not table-based: O21 and x86 SEH state tables |

S390X_LINUX's MSIRObj has been `ex_stack` since 2026-12-24, with its C
back end left `ex_frame` (O23), so its zero-cost exceptions are
MSIRToLLVM's alone, under the C++ personality until this one.

Beyond CI: ARM32 Linux needs O21 and an EHABI personality; WebAssembly
(#1513) has its own exception model, whose matching lives in the catch
code.  Targets with no usable LLVM support (HPPA, Alpha, IA64, VAX,
PowerPC Darwin, IRIX and old Solaris toolchains; to be verified before it
is relied on) cannot have it.

*Where setjmp C stays the only model* (Tony, 2026-12-20).  I386_NT (its
integrated back end and the gcc back end are `ex_frame` too), the legacy
targets without LLVM (with m3cc, also `ex_frame`), and any new platform
without LLVM.  I386_LINUX and ARM32 only until O21; WebAssembly perhaps
not for good.  And every target at bootstrap: C is the bootstrap pathway,
so each target first builds an `ex_frame` compiler from MSIRToC's C and,
where LLVM serves it, then rebuilds itself on the zero-cost model, in
two phases as CLAUDE.md describes for a move to `ex_stack`.  So `ex_frame`
C is the universal baseline and the personality an upgrade per target;
`ex_frame` cannot be dropped (#1757), and must stay conformant and tested
(msir CI's `msirc-exframe` job).

*Zero-cost exceptions in MSIRToC on Windows: SEH in C* (2026-12-24; for
discussion, not adopted; measured the same day, below, and put to Jay on
#1757).  Plain C has no zero-cost form (above), and the Unix compilers'
extensions give only half of one: with `-fexceptions`,
`__attribute__((cleanup))` runs a cleanup as the unwinder passes the frame,
which is a zero-cost FINALLY, but a C function's personality
(`__gcc_personality_v0`) only runs cleanups and cannot stop the unwind, so
EXCEPT would still need a resume point saved at TRY entry
(`__builtin_setjmp`, three words): a cheaper `ex_frame`, not zero-cost.
Windows differs.  MSVC (and clang targeting MSVC) accepts structured
exception handling in plain C (`__try`/`__except`/`__finally`), and on
AMD64 and ARM64 it is table-based (`.pdata`/`.xdata`), so a TRY costs
nothing until something raises.  It needs no C++ runtime: the
language-specific handler is `__C_specific_handler` (x86:
`_except_handler4_common`) from `VCRUNTIME140.dll`, which `ex_frame`
imports anyway; `VCRUNTIME140_1.dll` (C++'s `__CxxFrameHandler4`) appears
only when C++ EH is linked in.  So it is within the 2026-12-04 decision
(the OS's unwinder, SEH) and would give AMD64_NT and ARM64_NT zero-cost
exceptions with the C compiler doing the table work.  (MSIRToLLVM can get
there too, without funclets: the next entry.)
- *Raise.*  `RaiseException (M3_EXCEPTION_CODE, EXCEPTION_NONCONTINUABLE,
  1, &act)`, the activation as its one argument.  The activation on the
  raiser's stack is valid only while filters run (and in MSVC's C++ catch
  funclets), so the filter copies it into the handler's frame, or the
  runtime allocates it as `ex_stack`'s does.
- *EXCEPT.*  `__except (M3Filter (GetExceptionInformation (), clauses))`:
  the filter returns `EXCEPTION_EXECUTE_HANDLER` if the code is Modula-3's
  and the activation's uid is one the clauses name (any Modula-3 exception
  for ELSE), and `EXCEPTION_CONTINUE_SEARCH` otherwise.  Filters run in the
  search phase, before anything unwinds, so matching is exact per TRY
  (p495's case cannot arise, and there are no catch-and-rethrow chains), and
  an exception nothing handles reaches the unhandled-exception filter with
  the raise's stack intact, as the language wants.  A RAISES clause is a
  filter at the procedure boundary that claims an exception not listed.
  Unlike `setjmp`'s rule (C11 7.13.2.1), locals changed in the `__try` need
  no `volatile` to be read in the handler.
- *FINALLY and LOCK.*  `__finally`, a termination handler: it runs on
  normal exit and in the unwind phase, and is never a handler, so p452's
  and #1637's cases conform.
- *The corner.*  A FINALLY whose body RETURNs or EXITs.  Leaving a
  `__finally` during an unwind is documented as undefined (MSVC warns,
  C4532, for `goto` and `break`, though not for `return`); in practice MSVC
  gave the language's result for all three, in every configuration and in
  10^6 unwinds under stress.  Being undefined, those FINALLYs (known at
  compile time) are lowered as a handler instead, `__except` on any
  Modula-3 exception that runs S2 and re-raises unless it left, which also
  gives the language's result; it is #1637's deviation confined to them, the
  same corner as the per-exception C++ types above.  (Step 7o, built: such
  FINALLYs stay `__finally`s after all, the handler lowering failing r014;
  only FINALLY code that reads the activation is a handler.  O24 step 7o's
  choices.)
- *Collided unwinds.*  A raise from a `__finally` during an unwind: on x64
  S2's exception supersedes S1's, each `__finally` running once, wherever
  its handler is (10^5 iterations under stress).  On x86 it fails when the
  new exception's handler is a TRY in the same procedure as that FINALLY,
  inside the region being unwound: `STATUS_INVALID_UNWIND_TARGET`
  (0xC0000029), and the process dies.  32-bit SEH has one registration per
  function, which the first unwind is already working on.
- *I386_NT.*  32-bit SEH is frame-based: a function with a `__try`
  registers a record through `fs:[0]`, and each TRY updates a state index,
  cheaper than `setjmp` at entry.  But a raise costs about 150 times
  `ex_frame`'s, and the collided unwind above fails, so I386_NT stays
  `ex_frame`.
- *Hardware faults.*  An access violation or integer divide by zero is
  already an SEH exception, so a filter can hand it to Modula-3 handlers as
  `RuntimeError.E` (tested), without the conversion `RuntimeFilter` once
  did.  Optional.
- *C++ in between.*  A C++ frame compiled `/EHs` or `/EHsc` (cm3 passes
  `-EHs`) runs no destructors and has no `catch (...)` for an exception from
  `RaiseException`, whereas `ex_frame`'s `longjmp` does run destructors
  under `/EHs`.  `/EHa` restores both, but a `catch (...)` that does not
  rethrow then swallows a Modula-3 exception.  So C++ that Modula-3 calls
  back into would want `/EHa`.  Compiled as C++ (cm3 names generated files
  `.cpp` today) the C behaves the same, but a function with `__try` cannot
  also have a local with a destructor (C2712) or a C++ `try` (C2713).
- *Debugging.*  A raise is a first-chance exception with Modula-3's code,
  as a throw is with C++'s: `sxe` on the code breaks at the raise with its
  stack, `sxi` silences it.  Under a debugger the unhandled-exception
  filter is not called; the debugger's second-chance break replaces the
  backstop's report.
- *What it costs.*  A third EH model for C (`ex_seh`, say): an m3core
  runtime beside `ex_frame/` and `ex_stack/`, link-incompatible with both;
  MSIRToC's output is no longer portable C on those targets (a Microsoft
  extension, still not C++), which O24's decision 1 now allows for
  AMD64_NT and ARM64_NT (amended 2026-12-24); and those targets with two
  C lowerings to keep tested.  MinGW's gcc rejects `__try`, so AMD64_MINGW
  stays `ex_frame` (clang for `*-windows-gnu` untried).

*Measured* (2026-12-24, the Windows VM, MSVC 19.44, x64 and x86, /Od and
/O2, as C and as C++; hand-written C in the shape MSIRToC would write;
sources and logs kept with the session's scratch).  Everything above holds
in all eight configurations unless it says otherwise.  Cost in ns per call
at /O2 (medians; `ex_frame` emulated faithfully: RTExFrame's raise and
resume, ThreadWin32's frame push through `TlsGetValue`, MSIRToC's
`LinkFrame`, re-raising from each FINALLY):

| | x64 | x86 |
|---|---|---|
| Empty call | 2.7 | 2.6 |
| TRY, SEH | 3.3 | 6.3 |
| TRY, `ex_frame` | 13.0 | 16.6 |
| Raise, caught one frame up: SEH / `ex_frame` | 1,292 / 1,241 | 7,933 / 51 |
| Raise through ten FINALLYs: SEH / `ex_frame` | 2,619 / 13,678 | 9,485 / 432 |

On x64 a raise costs about what `ex_frame`'s does, because MSVC's x64
`longjmp` is itself an `RtlUnwindEx` (it runs a `__finally` it jumps over),
and SEH is about five times cheaper through FINALLYs, where `ex_frame`
longjmps once per FINALLY.  Not yet tried: ARM64_NT (the VM is x64) and
clang-cl (not installed, by decision).  Open, and asked of Jay on #1757: a
way around x86's collided unwind; how much the `/EHs` interop matters; a
better shape for the corner; and whether anything C SEH does not expose
(more dispositions, the dispatcher context) would be needed, which would
mean a language-specific handler of our own over the same tables.

*Measured on the implementation* (O24 step 7o, 2026-12-24, x64 /O2, the
real runtimes rather than emulations): a TRY EXCEPT's entry 2.7 ns against
`ex_frame`'s 18.1 (the 2 ns is MSVC not inlining into a `__try`), a raise
caught one frame up 1,718 against 1,406, through ten FINALLYs 3,437 against
2,812, and `ex_stack` 4,375 and 46,560.  M3C's real `ex_frame` through
FINALLYs is far cheaper than the emulation above (2,812 against 13,678), so
SEH's five-fold advantage there did not hold; why is unexamined.  The rest held: hardware faults, interop with C
`__except` and `__finally`, `/EHsc` C++ frames, cdb.

*MSIRToLLVM on the MSVC triple: Itanium-style EH under our own SEH
handler* (measured 2026-12-24).  The table above assumed MSVC targets
need LLVM's funclet form, a second EH lowering.  They do not.  For
`x86_64-pc-windows-msvc` (LLVM 22.1.8 and 23.1.7, no options),
`invoke`/`landingpad`/`resume` with a personality LLVM does not know
(`@__m3_personality_seh0`) give SEH unwind info naming it as the
language-specific handler (`.seh_handler __m3_personality_seh0, @unwind,
@except`) with a GCC-style LSDA straight after it in `.xdata`, so
`DispatcherContext->HandlerData` is the LSDA: byte-identical to what
`x86_64-w64-windows-gnu` emits, the form MinGW's C++ uses behind
`_GCC_specific_handler`.  It is a supported path, not an accident: both
COFF flavours' MCAsmInfo use WinEH with Itanium encoding; for WinEH,
`TargetPassConfig` runs `WinEHPrepare` (only for the scoped personalities
`__C_specific_handler`, `__CxxFrameHandler3`, `_except_handler3/4`,
`ProcessCLRException`) and `DwarfEHPrepare` (which turns `resume` into
`_Unwind_Resume`); and `WinException::endFunction` emits an Itanium LSDA for
any personality it does not recognise.  So the personality must avoid the
recognised names, and, since `isNoOpWithoutInvoke` is false for an unknown
one, be attached only to functions with invokes.
`aarch64-pc-windows-msvc` emits the same (pointer and selector in x0 and
x1); `i686-pc-windows-msvc` accepts the IR but emits no tables at all, so
I386_NT stays out.
- *The handler* (a C prototype, ~150 lines, modelled on libgcc's
  `unwind-seh.c` and LLVM libunwind's `Unwind-seh.cpp`; it could be
  Modula-3).  Search phase: find the call site for `ControlPc - 1` in the
  LSDA, walk its actions, and if a catch clause's descriptor matches (by
  address, or by uid across images) `RtlUnwindEx` to the landing pad, the
  exception pointer as the return value (RAX) and the selector set in the
  `EXCEPTION_TARGET_UNWIND` call (RDX; X1 on ARM64).  Unwind phase: a cleanup
  pad is reached by a collided `RtlUnwindEx` to it (selector 0);
  `_Unwind_Resume` continues our own unwind to its recorded target, or, for
  an unwind someone else started (a C `__except`), raises the exception
  again, which runs the C filter a second time, harmless for Modula-3's
  pure filters.  The raise is the same as SEH in C's (above):
  `RaiseException (0xE04D3300, ...)`, with the activation heap-allocated,
  since landing pads outlive the raiser's frame.
- *Verified* on the Windows VM (x64, objects from `llc` on the Mac, linked
  with MSVC's `link.exe`; the program imports only `KERNEL32.dll`):
  catches with the right pointer and selector; a frame's FINALLY before its
  EXCEPT; cleanups passing the exception on, ten deep; a raise from a
  cleanup pad (no collision handling needed: the pad runs as ordinary code
  after the first unwind is abandoned); an unhandled exception reaching the
  backstop with no cleanup run; and LLVM frames mixed with SEH in C both
  ways (an LLVM cleanup under a C `__except`, a C `__finally` between the
  raise and an LLVM catch).  23 of 23 checks with `llc` 22 at -O2 and -O0
  and `llc` 23 at -O2, each pattern also 10^5 times.  So on AMD64_NT and
  ARM64_NT, MSIRToLLVM units and MSIRToC's SEH in C can share one model,
  one raise and one exception code, and link together.
- *Cost* (ns, x64, same VM): TRY entry free; a raise caught one frame up
  about 1,700-2,200 (SEH in C 1,292, `ex_frame` 1,241); through ten
  cleanups about 14,500-16,700 (2,619 and 13,678): each cleanup costs two
  `RtlUnwindEx` calls, about 1.2 µs, so FINALLY costs about what it does
  under `ex_frame`.  Only outlined cleanups (funclets) would make it
  cheaper.
- *Foreign exceptions and unwinds* (decided, Tony, 2026-12-24, after a
  second round on the VM, 41 tests, each pattern 10^5 times, `llc` 22 and
  23).  Modula-3's FINALLY should run for them, and runs for all but C++.
  A pad is inline code, so reaching it means a collided `RtlUnwindEx`,
  which abandons the foreign unwind; `_Unwind_Resume` then restarts it:
  - *Hardware faults* (access violation, divide by zero, overflow,
    misalignment, in-page error, illegal instruction, floating point; never
    stack overflow) are claimed lazily in the search phase: only a call site
    whose clauses name `RuntimeError.E`, or have ELSE, allocates
    `RuntimeError.E (code)` and starts our own unwind.  Every other frame,
    a C `__except` on the fault's code included, still sees the fault, and
    an unhandled fault reaches the backstop with its own code and context
    and no cleanup run.  (Rewriting the record in place at the first
    Modula-3 frame also works but hides the fault from C handlers.)  No
    foreign exception matches ELSE.
  - *Other SEH exceptions*: restarted by raising a saved copy of the record.
    The foreign handler runs once and sees the record intact; its filter
    runs once more per pad crossed, each restart is a new first-chance
    exception, and parameters that point into the raiser's stack would
    dangle.
  - *x64 `longjmp`* (`STATUS_LONGJUMP`, the `jmp_buf` in the record):
    restarted by calling `longjmp` again with that buffer and the value
    `RtlUnwindEx` returns (in the dispatcher context's `Rax`, observed, not
    documented); control arrives once and each `__finally` on the way runs
    once.
  - *C++ throws are skipped:* Modula-3 cleanups do not run for them, as in
    libgcc and libunwind.  They reach us as `STATUS_UNWIND_CONSOLIDATE`, the
    thrown object on the stack the pad overwrites; copying it to the heap
    first works, but catch by value then leaks a copy per cleanup crossed,
    and it depends on vcruntime's consolidation record and `ThrowInfo`
    layouts.  Outlined cleanups would be the real fix, which is why SEH in
    C's `__finally` runs for every unwind.
  - *Restarting directly* is not possible in general: `DISPATCHER_CONTEXT`
    has the unwind's `TargetIp`, but handlers are not given its target
    frame.
  - *The call-site lookup* uses `ControlPc` itself in the frame that
    faulted (`ControlPc = ExceptionAddress`; on ARM64, not
    `ControlPcIsUnwound`), and `ControlPc - 1` elsewhere: with `- 1`, a
    fault on the instruction at an invoke's return address was caught by
    the TRY that had already finished.  LLVM sees faults only at invokes,
    so a fault in a TRY's own frame, not in a callee, is not seen by that
    frame's TRY or FINALLY, as on POSIX, unless MSIR makes the checks calls.
- *Collided unwind or libgcc's re-raise into a pad:* the collided form.
  libgcc's (`STATUS_GCC_UNWIND`) ends in the same collision after an extra
  raise, about 1.2 µs more per cleanup; both passed every test, nested
  collisions included (a `__finally` raising while an unwind is in progress,
  its own unwind crossing LLVM cleanups).  Microsoft's x64 documentation
  lets a language handler start an unwind itself, its own handlers handle
  the collided state, and llvm-mingw ships LLVM libunwind's collided form.
- *`/guard:ehcont`:* nothing to do while cm3's configurations pass neither
  it nor `/CETCOMPAT`, but enforcement needs no CET hardware.  On the VM
  (no shadow stacks): `llc`'s objects do not link with `/guard:ehcont`
  (LNK2047); with LLVM's `ehcontguard` module flag they link and the image
  fails fast in `RtlUnwindEx` (0xC0000409) at its first raise, because
  LLVM marks only catchpad targets, not landing pads; with the landing pads
  listed by hand in `.gehcont$y` every test passes.  So opting in needs
  LLVM to mark landing pads as EH continuation targets (a small change);
  MSIRToLLVM cannot list them from IR.
- *Open:* RAISES (a boundary handler or negative filters); exceptions with
  an `ExceptionRecord` chain; a C++ rethrow through Modula-3 frames.
  ARM64_NT has not run.

### O23. MSIRToLLVM as the preferred backend.
**Recorded (Tony, 2026-11-29).**  What making MSIRToLLVM the default on a
target needs.  C stays available everywhere, as the fallback and for the
bootstrap.
- *Every target first:*
  1. D25 done and msir merged into master (steps 1-9).
  2. LLVM as a dependency.  A pinned version (O7; CI uses llvm@22), with
     `llc` (and `opt` for `-O`) located through the config, documented in
     `docs/INSTALL.md`, and the C backend used when LLVM is absent.  The C
     backend needs only the C compiler users already link with.
  3. Triple and data layout from `Target` or the config (O19), not
     hard-coded in `MSIREmit`.  **Done 2026-12-23** (O19).
  4. Bootstraps stay C (D27): pre-translated through MSIRToM3CG and M3C,
     so cold starts need no LLVM; the default switches on the upgrade, by
     the two-phase protocol (O8).
  5. Measured parity with the C backend: m3tests and the three-stage
     fixpoint (both hold on the `ex_stack` targets), the std packages
     (195 of 196 in July; rechecked 2026-12-25 on ARM64_LINUX, below),
     usable debug info (the DWARF type dedup is deferred review item 3),
     debugger support, and compile and run times (`llc` runs per unit).

     *The std packages through MSIRObj on ARM64_LINUX (2026-12-25,
     ermine, msir `c30684a569`, LLVM 22.1.8's `llc`):* **230 of 231
     build and ship, as through C; no failure is MSIRObj's.**  The
     install: the d5.12.2 bootstrap, the ladder's stage 1 (`concierge
     full-upgrade --backend c base`) and stage 2 (the compiler packages
     rebuilt through MSIRObj and the stage-2 cm3 installed); then, with
     that cm3 in MSIRObj, everything cleaned and rebuilt: master CI's
     list (`all -caltech-other -caltech-parser -m3-scheme`, less `m3cc`
     and `llvm` as `full-upgrade` builds it), 171 packages, the base
     libraries and the compiler included, and the three sets CI leaves
     out (caltech-parser, caltech-other, m3-scheme), 60 more.  Package by
     package and past failures (concierge's `buildship` ignores `-k`);
     the objects are `llc`'s (no GCC `.comment`).  For comparison, the
     same packages through C from `concierge upgrade --backend c`.  The
     one failure, in both: `m3-sys/llvm/llvm22` (m3llvm links with the
     machine's LLVM 14, not 22; an environment gap).  ermine has no
     `xorg-dev`, which CI installs: at first X11R4's link wanted `-lXft
     -lXaw -lXmu -lXpm` and the 52 packages that need it (Trestle and
     up) failed in both; with those libraries unpacked from Ubuntu's
     packages into a home directory (on gcc's `LIBRARY_PATH`) all 53
     build in both.  July's one failure, `voronoi`, builds (clang's C89
     complaint; ermine's C compiler is gcc).  Not offered on this target
     by concierge: tcl, tapi, serial, m3gdb.  *Build times* (packages
     one at a time, unoptimised): CI's list 424 s through MSIRObj,
     1,416 s through C; the three other sets 102 s and 276 s.

     *Programs* from those packages, run from both installs: the
     self-tests of arithmetic, binIO, bitvector, m3crypto, slisp,
     libm3's arith, fmt, scan, os, sequence, random and four pickle
     tests, sortedtableextras' rbtest, netobj's pkl and pklWide; mscheme
     on a script; obliq; the parserlib test, whose `ktok`, `klex`, `kyacc`
     and `kext` output is compared too, as are `stubgen`'s and
     `sharedobjgen`'s; `m3tohtml` over libm3, `m3totex`, `dirfp`,
     `cmpdir`.  Their output is the same but for random seeds,
     timings, a timestamp and DNS, with two exceptions.  (1)
     patternmatching's test: `RegEx.Compile ("")` matched nothing through
     MSIRObj.  `Compile` reads its lookahead `next_c` before assigning it
     when the pattern is empty; msir's C path lambda-lifts `next_c` into
     an ordinary local, which M3C zero-initialises (`={0};
     //always-init`), and MSIRToLLVM's alloca held 16_94.  A library bug,
     legal behaviour for both back ends; fixed on branch
     `msir-stdarm-fix` (`ae08301e41`, `next_c := NUL`), with which the
     test's output through MSIRObj is C's.  It leaves a parity question:
     M3C and MSIRToC zero-initialise locals and MSIRToLLVM does not, so a
     program that reads an unassigned variable can differ between them.
     **Answered 2026-12-25** (Status, *Uninitialised locals*, branch
     `msir-zeroinit`): MSIR gives every local a value, zero, so all three
     back ends agree, and LLVM no longer reads `undef` from such a local.
     (2) Recursion depth: an obliq procedure recursing on itself
     overflows the stack at depth 563 through MSIRObj and 1,233 through
     C (a segmentation fault in both): on that path the unoptimised
     MSIRObj build uses about 2.2 times the stack of gcc -O0's (not
     examined further).
- *Per target:*
  | Target | Distance | Beyond the above |
  |--------|----------|------------------|
  | ARM64_DARWIN, AMD64_DARWIN, AMD64_LINUX, ARM64_LINUX | Small | Already `ex_stack`, green in the ladder and at the fixpoint.  Make the LLVM job gate master for a period, with C still tested, then change the config's default.  ARM64_LINUX joined this group 2026-12-25 (Tony): the triple from the configuration (O19, 2026-12-23), the ladder and m3tests natively on ermine (LLVM 22; MSIRObj fails only p495, as elsewhere), and its msir ladder job gating from 2026-12-25 after every run since O19 green. |
  | I386_LINUX | Medium | O21's steps: 32-bit MSIRToLLVM lowering and `ex_stack` on I386 (it uses `ex_frame`). |
  | AMD64_MINGW | Medium | Itanium-style EH through libgcc, close to Linux; a COFF triple; it runs no m3tests in CI yet. |
  | AMD64_NT, ARM64_NT (MSVC) | Medium | No funclets: MSIREH's landing pads under a personality of our own give SEH tables for the MSVC triple, and run under a ~150-line handler (O22, "MSIRToLLVM on the MSVC triple", 2026-12-24).  Left: that handler in m3core, `_Unwind_Resume` or a resume of our own, the raise through `RaiseException`, CodeView debug info, the Win64 ABI in MSIRCAbi, the triple (O19), linking with `link.exe` (llc's objects link), RAISES, and foreign exceptions.  ARM64_NT has not run. |
  | I386_NT (MSVC) | Not realistically | 32-bit (O21), and LLVM emits no EH tables for `i686-pc-windows-msvc` from landing pads. |
  | AMD64_FREEBSD, the other BSDs | Small once tested | The triple set for AMD64_FREEBSD (O19): m3core cross-compiles through MSIRObj and `opt`/`llc` take it.  No native run yet (master's FreeBSD job runs in a VM, by hand on msir); the other BSDs need `LLVM_TRIPLE` and `M3_USE_STACK_WALKER` in their configurations. |
  | S390X_LINUX | Small once tested natively | The triple is set (O19); MSIRToLLVM's byte-order faults are fixed (2026-12-24, *MSIRToLLVM byte order*: fingerprints, wide sets, odd-width constants).  The three things that kept the big-endian refusal are done (2026-12-24, *S390X through MSIRToLLVM*): (a) `MSIRCAbi` has the s390x convention (a record of 1, 2, 4 or 8 bytes in a general register, a lone float or double in a floating-point register, any other by reference to a copy, every record result through a hidden pointer), and every target's narrow integers are extended as C's convention says; (b) **decided (Tony, 2026-12-24): S390X_LINUX's `ex_stack` is for MSIRObj and MSIRAsm only**, set in its configuration before the includes, and its C back end stays `ex_frame`, as A4 and O24 want C everywhere; (c) m3tests and the IR fixpoint through MSIRObj under qemu-user pass but for qemu's thread-signal failures and p495, as elsewhere.  Left: an advisory CI job under qemu (msir.yml, new) to turn gating after a period; a native run on IBM's s390x runner, which can have LLVM 22 from apt.llvm.org (`llvm-toolchain-noble-22` builds for s390x; LLVM's own releases have no s390x binaries, and Ubuntu 24.04 ships no llvm-22); and `LLVM_DATALAYOUT` to follow if the pinned LLVM moves to 23 (`-S64`). |
- *When:*  LLVM becomes a target's default once it has gated CI there for
  a period, holds the fixpoint, builds the std packages, has usable debug
  info, and shows no performance regression.  Order: the four 64-bit
  `ex_stack` targets (ARM64_DARWIN, AMD64_DARWIN, AMD64_LINUX,
  ARM64_LINUX) soon after D25; I386_LINUX and MinGW on demand;
  AMD64_NT and ARM64_NT after them (no longer a design of their own, O22),
  or not at all if C remains the better fit there.  O22 (a Modula-3 personality instead of C++'s) is not
  required for the switch, but it is a goal (decided 2026-12-04): it
  makes the LLVM path independent of C++ on Unix-like targets.
- *Version:* 6.0.0 is tied to this point, with the one-ABI contract
  complete (D25 step 9, *Version plan*; Tony, 2026-12-09).

### O24. MSIRToC instead of MSIRToM3CG and M3C.

**Decided (Tony, 2026-12-11): yes, MSIRToC.**  C stays strategic, as the
bootstrap pathway, so C gets its own lowering from MSIR.  What decided it is
types (O25, #1670): M3CG carries offsets and machine types, so M3C must write
`*(ADDRESS*)(base+8)` for a field it declared as `T*`.  That breaks C's
type-based aliasing rules, and gcc -O2 miscompiles p322; master turns
those C assumptions off instead (#1669).  MSIRToM3CG can't carry access
types, because M3CG has nowhere to put them, so only MSIRToC can emit C that
is correct under C's own rules.  Extending M3CG instead was rejected: about
300 operations, a dozen implementations and about 670 front-end call sites,
months of work that would rebuild MSIR inside the old interface.
MSIRToM3CG stays for the gcc and integrated back ends.  The original
question follows.

*Recorded (Tony, 2026-12-04).*  Once msir is
integrated, the plan is for C to go MSIR -> MSIRToM3CG -> M3C and LLVM to
go MSIR -> MSIRToLLVM.  Should C instead get its own lowering, MSIRToC,
from MSIR straight to C?  It would be the first MSIR-native back end O20
mentions.

- *For:*
  - **Temporaries.**  Most of 6b.2's first gate exists because SSA values
    must be folded back into M3CG's stack machine (deferral, call trees,
    temporaries).  In C each SSA value is simply a C local, and the C
    compiler allocates registers.
  - **Plain C, no C++.**  MSIR's EH is structured, so MSIRToC could emit
    plain C with setjmp on `ex_frame` targets (Jay's proposal on #1379),
    and C++ `try`/`catch` only where `ex_stack` is chosen.  `ex_frame`
    targets would then need no C++ compiler or runtime, which serves O22.
  - **One translation fewer.**  Line tables and stepping order (6b.2's
    second and third gates) stay under MSIR's control.
- *Against, or the cost:*
  - **M3C's target knowledge.**  The preamble, `EXTENDED` per target,
    packed fields, EXTERNAL records passed as C passes them (#1551), and
    MSVC's quirks.  MSIRToC should share these with M3C (factor the
    preamble and type declarations into a common module), not copy them.
  - **Bootstraps** are generated by M3C today (D27); they would move to
    MSIRToC or stay with M3C.
  - **MSIRToM3CG stays** as long as the integrated back end and m3cc do.
- *Consequence for 6b.2 now:*  if C eventually goes straight from MSIR,
  temporaries in MSIRToM3CG matter mainly for the integrated back end, which
  has no register allocator.  So gate 1 is met with a modest, principled
  fix: a value whose uses all lie in its defining block becomes a
  `declare_temp` with a `free_temp` after its last use, as the CG walk
  does, and only values live across blocks keep a procedure-wide local.
  MSIRToM3CG is not polished further for the C path's sake.  Measured
  2026-12-04 over m3core, libm3 and m3front: the CG walk asks for 18,805
  locals and 19,198 temporaries (18,628 freed); MSIR, after the call trees,
  for 94,244 locals and 143 temporaries.  (M3C, it turned out, shares
  nothing: its `free_temp` is a comment.  So on the C path these temporaries
  stayed one local each, until MSIRToM3CG shared their slots itself,
  2026-12-21; see the status table.)

**Design (decided, Tony, 2026-12-12).**  MSIRToC follows O25 steps 1 and 2.

**Goal.**  MSIR → C, correct under C's own rules, so that the C back end
needs none of #1669's `-fno-strict-aliasing -fno-strict-overflow -fwrapv`,
and the bootstraps come from it.  MSIRToC replaces MSIRToM3CG + M3C on the
C path; MSIRToM3CG stays for the gcc and integrated back ends.  Pipeline:
m3front → MSIR → `MSIRRuntime.Expand` → MSIRToC → `.c` → the C compiler.
During development a unit MSIRToC can't take falls back as MSIRToM3CG's
do today (`Lowerable`): the front end's recorded M3CG stream replays
through M3C.  Sizes for scale: M3C 9,199 lines, MSIRToM3CG 6,221,
MSIRToLLVM 6,482.

**What it reuses, factored rather than copied** (the abstraction
discipline; nothing below is duplicated between back ends):
- *From M3C:* the preamble and target knowledge (`EXTENDED` per target,
  `M3_ALIGNED`, `__stdcall` and MSVC's quirks, C's reserved words), into
  one module both import.  Where it lives is settled in step 0; msir
  imports only libm3 and m3middle today.
- *From MSIRToM3CG:* the unit layout (`Setup`: the data and constant
  segments, ModuleInfo, typecells, type links, exception descriptors), and
  EH planning (scope dispatch by uid, the FINALLY selector, `PlanExits`,
  the `ex_frame` frame protocol).  These are back-end-neutral already; they
  move to their own modules in msir.
- *Runtime layouts* from `M3RT` (the existing direction), emitted as C
  struct declarations, so typecells, method suites and open-array dope are
  reached by member too.

**Emission.**
- *Types.*  One C struct per record and object type, named by GlobalUID,
  members by their Modula-3 names, with explicit padding to the front
  end's offsets and a `_Static_assert` on each `offsetof` (p431's check,
  made permanent).  An object type gets a struct for each level's fields;
  `ObjectData` (fields below an opaque supertype) is a struct addressed
  from the dynamic base, as `field.addr` already has it.  Arrays are C
  arrays of the element type.
- *Values.*  Each SSA value is a C local of its MSIR type; blocks are
  labels and `goto`; a φ becomes copies at the ends of its predecessors
  (parallel copies where they interfere).  The C compiler allocates
  registers, which removes 6b.2's temporaries problem on this path.
- *Typed memory.*  `field.addr` of a byte-addressable field becomes
  `&((T_uid*)base)->name`; element addresses index typed arrays.  These
  are the accesses O25 tags in LLVM, and C's own rules then give the same
  facts.
- *Untyped memory.*  Everything O25 leaves untagged (`ptr.add`, ADDRESS
  arithmetic, whole-record byte operations, runtime layouts not yet
  typed, anything the module puns) goes through inline `memcpy` load and
  store helpers, which every compiler folds to a single access and which C
  allows on any memory.  Sub-byte fields: the containing word by
  `memcpy`, then shift and mask.
- *Arithmetic.*  INTEGER `+ - *` in the unsigned type of the same width,
  converted back; `FIRST (INTEGER) DIV -1` and `MOD -1` explicit, as MSIR
  defines them; shifts and rotates guarded for counts ≥ the width;
  address arithmetic in `uintptr_t`.  No signed overflow, no
  out-of-range shift: no undefined behaviour from arithmetic.
- *Calls.*  Modula-3 procedures as C functions with full prototypes.
  EXTERNAL procedures get their C types, records included, so the C
  compiler applies the platform's C ABI itself (#1551, #1655): what
  MSIRCAbi computes by hand for LLVM, C gets for free.  Lambda-lifted
  nested procedures (D15) need nothing special.
- *Exceptions, `ex_frame`.*  Plain C: the EF1 frame, `PushEFrame`,
  `setjmp` at scope entry, as MSIRToM3CG does.  Because the code is in
  SSA form, only the values live across a `setjmp` and changed after it
  need `volatile` (or a stack slot), not every automatic as #1638 had to
  make them in M3C.
- *Exceptions, `ex_stack`.*  None: an `ex_stack` target stays on M3C
  until it moves to `ex_frame` (decision 1).
- *Exceptions, SEH* (AMD64_NT and ARM64_NT; decision 1 as amended
  2026-12-24).  A TRY EXCEPT is a `__try`/`__except` whose filter calls
  the runtime's match on the raised activation; TRY FINALLY and LOCK are
  `__try`/`__finally`; RAISE raises Modula-3's exception code.  Measured
  in O22's "SEH in C" entry.
- *Exceptions, scope tables with C unwinding: considered and rejected
  (Tony, 2026-12-25).*  The question was whether plain C could be
  zero-cost without C++ or SEH: the front end describes each scope in a
  table, frames are walked with `_Unwind_*` or libunwind, and the runtime
  resumes into the handler.  DEC SRC 3.6 did this on its `Has_stack_walker`
  targets: `Marker.EmitScopeTable` gave each TRY, LOCK and FINALLY scope a
  record (class, `start` and `stop` code labels, the frame offset of its
  info slot, its exception list); `RTStack` walked the frames and resumed
  by restoring the callee-saved registers into a `jmp_buf` and calling
  `longjmp` (`DS3100/RTStackC.c`).  It worked because its back ends
  (m3cc, DEC's) were native and cooperated.  In C:
  - *Code ranges.*  Standard C has no label addresses.  GNU C's `&&label`
    has them, MSVC doesn't, but an optimizing compiler moves, duplicates
    and interleaves code, so a scope is not one range of instructions and
    a table built from `&&label` is wrong after optimization.
  - *The handler entry, which is what decides it.*  Nothing in plain C
    tells the compiler that control can arrive at the handler from every
    call in the scope.  It may keep live values in caller-saved registers,
    which no unwinder restores, assume register contents from another
    path, or delete the handler as unreachable.  The constructs that do
    model that edge are `setjmp` (`ex_frame`), C++ `try` (`ex_stack`) and
    `__try` (SEH, Windows only).
  - *The info slot.*  C exposes no frame offsets; a thread-local could
    stand in.
  - *Walking frames and restoring registers* works today
    (`_Unwind_*` or libunwind over code built with `-funwind-tables`, as
    m3core's stack walker does).
  The one way to model the edge in GNU C is the Linux kernel's
  exception-table technique: each call in a scope as an `asm goto` that
  makes the call, clobbers the caller-saved registers, lists the handler
  label and emits its own table entry.  That is LLVM's `invoke` written as
  assembly per target and per calling convention (records by value,
  floating point, varargs), not portable C, and a worse version of what
  MSIRToLLVM emits.  So the scopes stay the front end's (D26), the landing
  pads need a code generator that understands them (LLVM through MSIRObj,
  MSVC through `__try`, or a C++ compiler through M3C's `ex_stack`), and
  plain C on POSIX enters a scope with `setjmp`: `ex_frame`.
- *Lines.*  `#line` directives from MSIR's source positions, so gdb and
  lldb step through Modula-3 source on the C path; M3C emits none today.

**Steps**, each verified before the next:
0. *Factor:* the C preamble and target knowledge out of M3C; layout and
   EH planning out of MSIRToM3CG.  Output unchanged (byte-identical C and
   M3CG).
   *Done (2026-12-12, branch `msirc-step0`):*
   - `m3middle/CTarget`: M3C's knowledge of C compilers and targets
     (C reserved words and their `m3_` names, the preamble and suffix,
     the `EXTENDED` typedef per target, the ABI guard, the `cvt_int`
     and atomics helpers, float literals, scalar alignment).  In
     m3middle because m3back and msir both import it and neither
     imports the other.
   - `msir/MSIRLayout`: an MSIR unit's data as CG's conventions lay it
     out (segments, ModuleInfo, imports, procedure info, typecells,
     type links, revelations, exception descriptors, TEXT literals,
     constant arrays, TYPECASE tables, handler lists), and MSIR types'
     sizes; a back end emits the items through `MSIRLayout.Visitor`.
   - `msir/MSIREHPlan`: back-end-neutral planning of D26 scopes:
     protected scopes, handler owners, the Finally selector codes and
     the outcomes each `end_finally` continues, an `ex_frame` frame's
     class.

   Verified: generated C, M3CG, `.msir` and LLVM IR byte-identical for
   m3core, libm3 and m3front (4,843 files); m3tests 589/589 in C mode
   and in MSIRObj mode, as before; the LLVM link test 181/181.
1. *A type table in MSIR:* every record and object type a `field.addr`
   names, and every element type, described by fields (name, offset,
   size, type), printed in the `.msir`, checked by the verifier.  See
   decision 3.
   *Done (2026-12-13, branch `msirc-step1`; reworked after Tony's
   review, which asked for MSIR's own types, not a parallel record):*
   - The table is an index, GlobalUID to `MSIR.T`: `ModuleAddType`,
     `ModuleType`, `ModuleTypeCount`, `ModuleTypeAt`.  It holds the
     `TStruct`, `TObject`, `TFixedArray` and `TOpenArray` the front end
     built, with their `TypeUID`; names, offsets and field types are
     theirs.  A field.addr's field is found by its index: an object
     type's own field of that index, or a struct's among its named
     fields (padding is named "").
   - `MSIR.T` gains only what it lacked: `Field.bitSize` (a field is
     packed when its offset or size is off a byte, derived);
     `ObjectDataOffset`, -1 below an opaque supertype, where an object
     type's field offsets are from its data rather than the object (an
     object type with no supertype and an unknown data offset is opaque,
     known by name and GlobalUID); `ArrayStride` where the element type
     does not say it (elements packed off a byte).  Derived, not stored:
     a field's inline GlobalUID (its type's `TypeUID`), sizes
     (`MSIRLayout.Size`, or a struct's last field's end).
   - Where the code's MSIR type is bytes (a packed record or array) or
     absent (an object type below an opaque supertype without the
     builder's "magic"), the type's method builds one for the table,
     which no code uses.  An object type whose opaque supertype's size
     the builder knows now has an opaque `TObject` as its supertype
     (`MSIRType.OpaqueObject`), where it had none.
   - Filled by m3front through `TypeRep.describeMSIR` (`Type.DescribeMSIR`
     dispatches), overridden by RecordType, ObjectType, OpaqueType,
     ArrayType and OpenArrayType.  MSIRType notes each type it
     translates, and MSIRBuilder each field.addr's container;
     `MSIREmit.EndUnit` describes them after the unit's code is built,
     since describing translates types and MSIRType's object
     translations break cycles by their order.  Only where the unit's
     MSIR is dumped (the MSIR modes, `@M3m3front-msir`, `@M3msirdump`):
     by default MSIR only feeds M3CG and nothing reads the table, so it
     is neither built nor checked (`VerifyModule (typeTable := FALSE)`).
   - Printed as the `.msir`'s `types` section; checked by MSIRVerifier
     on every unit: fields at non-negative offsets, of stated sizes, not
     overlapping; inline types and object supertypes indexed; every
     field.addr resolves (kind, index, name, unpacked, offset from the
     object, or from its data for `objdata`); every composite type an
     MSIR type in the unit carries the GlobalUID of is indexed, and a
     record's or array's size as `MSIRLayout.Size` lays it out is the
     table's.  `msir/test/typetable` builds a subtype of an opaque type
     with and without its revelation (`object` and `objdata`
     field.addrs) and runs the verifier on a hand-built `objdata`
     field.addr with its table right and wrong in six ways.
   - *Not reused: GC maps and type maps* (TipeMap, the typecell's
     reference maps).  They describe heap layouts only, flattened into
     the runtime's encodings (D6), with no field names, no records or
     arrays held on the stack or in globals, and no field identity.
     Deriving them from `MSIR.T` later is a possible future decision,
     not part of this step.

   Verified: generated C, M3CG and LLVM IR byte-identical for m3core
   and libm3, and for m3front compiled from the same source and
   interfaces by the old and new compilers (3,531 files); every `.msir`
   identical but for its `types` section, except in the six m3front
   units that build `MSIR.Field` values, whose record gained `bitSize`;
   no verifier errors.  Per-unit tables summed over units (MSIRObj):
   m3core 628 types (202 records, 160 objects, 110 arrays, 156 open
   arrays), 1,039 named fields (64 packed); libm3 1,417 types, 2,162
   fields (6 packed); m3front 3,767 types, 9,568 fields (2 packed).
   All 26,628 `field.addr`s resolve (3,259, 9,926, 13,443); none is
   `objdata` in these packages, where the builder knows every opaque
   size.  m3tests 589/589 in C and in MSIRObj mode, as before; the LLVM
   link test 181/181; the type-table test passes.  In C mode without a
   dump (no table), C, M3CG and `.cpp` output byte-identical to the old
   compiler's, no `.msir` written.  Front-end time (`cm3 -times`,
   "compiling Modula-3 -> IL" plus garbage collection, median of three):
   building and checking the table costs m3core, libm3 and m3front +4%,
   +2% and +5% in C mode with `@M3m3front-msir`, +5%, +4% and +5% in
   MSIRObj mode, and whole builds within 2.5%; built in every unit it
   cost +2%, +3% and +4% in plain C mode, which is now within the noise
   (-3%, -1%, +1%).
2. *Skeleton:* procedures, SSA locals, blocks, calls, typed and untyped
   loads and stores; everything else falls back.  `Main.m3` with no data
   end to end, then m3core unit by unit, counting units lowered.
   *Done (2026-12-19, branch `msirc-step2`; on msir):*
   - *Selection and fallback.*  `msir/MSIRToC` (`Lowerable`, `Lower`);
     in the C backend mode `@M3msirc` writes a unit MSIRToC takes as C
     in place of M3C's, and any other falls back, whole, to MSIRToM3CG
     and M3C.  `Lowerable` expands the runtime ops as MSIRToM3CG does
     (`MSIRToM3CG.Expand`, keeping the NIL, subscript and range checks,
     which MSIRToC writes as C tests), so a declined unit is the one
     MSIRToM3CG would have had.  `@M3msircverbose[=FILE]` gives each
     unit's outcome and every reason for a fallback.  The type table is
     built under `@M3msirc` too (`MSIREmit`).
   - *Shared, not copied:* the plain-C part of the preamble
     (`CTarget.CPrefix`: M3C's preamble split into target knowledge in C
     and M3C's own C++ part, M3C's output unchanged) and the linker names
     (`MSIRLayout.ProcSymbol`, which MSIRToLLVM and MSIRToM3CG now call
     too).
   - *Procedures:* SSA values as C locals of their MSIR types (INT8 ..
     UINT64 by width and MSIR's signedness, REAL, LONGREAL, EXTENDED,
     ADDRESS for every pointer), all declared at the top so that no goto
     crosses an initialization; allocas as locals named after their
     variables (a VALUE formal stored once into its slot is that slot;
     scalar slots zero-initialized); blocks as labels, branch arguments
     copied to block parameters, in parallel where they interfere; values
     no effect depends on, and slots nothing reads, not made, so the C is
     free of unused-variable warnings; `#line` from MSIR's lines.
   - *Calls:* full prototypes, named as M3C names them (so lowered and
     fallen-back units link); MSIR's `Internal` procedures `static`;
     indirect calls through the function type; memcpy, memmove, memset and
     memcmp as the compilers' built-ins.
   - *Memory:* a slot of the access's type is the local itself; a
     `field.addr` of a scalar field of the access's type in a type the
     module does not pun (O25's TBAA criterion, without elements yet) is a
     member access of `T_<GlobalUID>`, a C struct declared from the type
     table with explicit padding and a static assertion on each offset;
     record locals are declared as their structs, and accesses through
     them or their inline records are member paths (`r.in.x`).  Every
     other access goes through `m3_ld_T`/`m3_st_T` (memcpy, decision 2);
     aggregates are byte copies; the GC barriers as MSIRToM3CG's.  No
     typed access is made into a local or global declared as bytes.
   - *Arithmetic:* + - * in the unsigned type of the width; DIV and MOD
     by helpers rounding down, FIRST DIV -1 wrapping; shifts guarded for
     counts of the width or more; addresses in `size_t`.  CASE as a C
     `switch`, label ranges over 64 values tested before it.
   - *Unit data* as MSIRLayout lays it out: each segment one static C
     struct of its items, with padding and offset assertions;
     RT0.ModuleInfo, ProcInfo, ImportInfo, type links, revelations and
     exception descriptors as C structs declared from M3RT's offsets
     (checked at compile time); names, GC maps, and user globals without
     initial values (as bytes, until step 3).
   - *Falls back:* EH scopes and RAISES checks (step 4); typecells,
     brands, method lists, TEXT literals, constant arrays, TYPECASE tables,
     initialized, large or `<*EXTERNAL*>` globals (step 3); atomics, wide
     sets, odd-width integers, conversions between a float and an integer
     of another size, EXTERNAL record parameters (step 5).

   The C is plain C (C11) that also compiles as C++, because the C
   configurations compile every unit with `-x c++`; under C++ it is in an
   `extern "C"` block.

   Verified (ARM64_DARWIN; AMD64_LINUX on magpie): a `Main.m3` with no
   data, and one with records, compile under clang and gcc 16 as C11 and
   as C++ with `-Wall -Wextra` and no warnings, and run.  Lowered: m3core
   125 of 288 units, libm3 70 of 294; the most common reasons for a
   fallback are typecells (m3core 122 units, 70 for no other reason),
   TEXT literals (48), constant arrays (29), brands (24) and EH (19).
   Every lowered unit of m3core compiles as C11 under clang and gcc 16
   with `-Wall -Wextra`, at -O0 and -O2, with no warnings.  The C of every
   fallen-back unit is byte-identical with and without `@M3msirc` (m3core
   163, libm3 224).  m3tests in C mode, with m3core and libm3 built and
   shipped with `@M3msirc` and every test compiled with it (348 test
   units lowered, 360 fallen back), give exactly the results of the
   build without it: 604/608, the four known failures, with the same
   output.  Without `@M3msirc`, the 13 packages' generated C and LLVM
   are byte-identical to fc47e0ea5d's in C and MSIRObj mode.  On
   AMD64_LINUX (magpie), with g++ and with clang++ as the configuration's
   compiler: m3core lowers 124 units (ExtendedFloat, with a 128-bit
   EXTENDED, falls back), libm3 70; every lowered unit compiles as C11
   under gcc and clang with `-Wall -Wextra -O2` and no diagnostics; m3tests
   with `@M3msirc` (337 test units lowered) give the same results as
   without it under both compilers, 604/608 with the four known failures;
   and without `@M3msirc` m3core, libm3 and m3front are byte-identical to
   fc47e0ea5d's in C and MSIRObj mode (msirv), the LLVM link test
   181/181.

   *Choices step 2 made* (each binds later steps); *confirmed by Tony
   (2026-12-19)*, all but the convert rule, which he decided otherwise:
   - *C dialect:* C11, kept valid C++ (casts on every conversion, no
     designated initializers or compound literals, declarations before
     any label, `extern "C"` under C++) while the C configurations compile
     with `-x c++`.  Plain-C compilation (`.c`, no `-x c++`) comes when a
     target moves to `ex_frame` (decision 1).
   - *Names:* procedures as M3C names them (`ProcSymbol`, then
     `CTarget.ReplaceName`); `Internal` procedures `static` (M3C makes
     every procedure external); segments `static`, `<Mod>_C` and
     `M_<Mod>`/`I_<Mod>`; record and object structs `T_<GlobalUID hex>`;
     runtime records `m3_ModuleInfo` etc.; locals by their variables'
     names, temporaries `_tN`.
   - *Pointers are ADDRESS (`char*`) everywhere*, cast to `T_uid*` at a
     member access: MSIR's `ptr` element types are often `void`, and the
     access, not the pointer, carries the type C's rules look at.
   - *Typed access* only through `field.addr` (scalar fields, unpunned,
     typed memory), not yet array elements; never into the unit's
     globals, which are bytes until step 3 types them.
   - *Fallback decided after MSIRToM3CG's expansion* (`MSIRToM3CG.Expand`)
     so that fallback units are unchanged; MSIRToC writes the kept
     checks itself.  At step 5 it can choose its own.
   - *Dead values and slots removed in MSIRToC* (the Darwin config's
     `-Wall -Werror` rejects C's unused and set-but-unused locals); an
     MSIR-level pass shared with MSIRToLLVM would be the alternative.
   - *Convert's widening* -- *decided (Tony, 2026-12-19):* an integer
     convert to a wider integer follows the SOURCE type's signedness: i1
     and the unsigned kinds (W8 .. W64, Enum) zero-extend, the signed
     kinds (I8 .. I64) sign-extend.  Before, MSIRToLLVM sign-extended every
     source, MSIRToM3CG left a value as its stack held it (i1 as 0 or 1,
     the rest sign-extended), and step 2's MSIRToC zero-extended i1 only.
     All three now follow the rule.  m3front never emits such a convert
     today (it widens with `zext` and `sext`; none in the 13 packages'
     MSIR), so no output changes and no m3test could tell.
   - *Unreachable* calls `m3_fault (UnhandledException)`, as M3CG's
     abort does, not `__builtin_unreachable`.
3. *Data:* the module's segments, typecells, constants, TEXT literals.
   *Done (2026-12-19, branch `msirc-step2`; on msir):* every item
   MSIRLayout lays out but `ex_frame`'s handler lists (step 4).
   - *Typecells* as `m3_Typecell`, `m3_ObjectTypecell`,
     `m3_ArrayTypecell`, C structs declared from M3RT's offsets and
     checked at compile time, like the other runtime records; an object
     typecell's link procedure as a static C function (MSIRToM3CG's);
     brands; method lists.  Init procedures and methods are named by
     their linker names; one the unit neither defines nor calls is
     declared `void (void)`, as M3C imports it (only its address is
     taken).
   - *TEXT literals*: the TextLiteral.T in the constant segment (header,
     the unit's five TextLit hooks, length, characters); a TEXT literal
     in code is the address of its object, past the header.
   - *Initialized globals and constant arrays*: a constant's image is its
     scalar leaves, each a member of its C type at its offset, zero bytes
     between, as `MSIRToM3CG.InitConst` lays them out.
     `MSIRLayout.Canon`, `WideWord` and `OddIntShift` are shared with
     MSIRToM3CG for it.
   - *Typed user globals* (closes step 2's choice on globals): a global C
     can declare as its own type (a scalar, a traced reference, a
     record's struct) and that no initializer writes only a part of is a
     member of that type in the global struct, so a typed access to it is
     to an object of its type: `M_Main.Main__g`, `M_Main.Main__gr.in.x`.
     The rest stay leaves and bytes.
   - *Large globals* as zero-filled static storage of their own;
     `<*EXTERNAL*>` variables as `extern` C symbols (as bytes).
   - *TYPECASE*: its table, and the op as a `switch` on
     RTHooks.ScanTypecase.

   Coverage: m3core 260 of 288 units (from 125), libm3 248 of 294 (from
   70); no unit falls back for its data.  What remains: EH (m3core 17
   units, libm3 44) and step 5's ops (atomics, multi-word sets, odd-width
   integers).  Fixes the wider coverage found: a VALUE formal merges with
   its slot only if the slot is its own and its store the slot's first
   access (p269); an unread aggregate load still reads (c128); a byte
   slot is sized and zeroed as MSIRToM3CG declares it (p167, where
   m3front copies a word from an empty array's slot it never sets).

   Verified (ARM64_DARWIN): every lowered unit of m3core and libm3
   compiles as C11 under clang and gcc 16, `-Wall -Wextra -O2`, with no
   diagnostics; fallen-back units' C byte-identical with and without
   `@M3msirc`; m3tests in C mode with m3core and libm3 shipped lowered
   and `@M3msirc` on every test (766 test units lowered, 148 fallen back):
   604/608, every outcome and output as without it; without `@M3msirc`
   the 13 packages' C and LLVM byte-identical to fc47e0ea5d's.  On
   AMD64_LINUX (magpie), with g++ and clang++ as the configuration's
   compiler: m3core lowers 259 units, libm3 248, every one compiling as
   C11 under gcc and clang, `-Wall -Wextra -O2`, with no diagnostics;
   m3tests with `@M3msirc` (about 750 test units lowered) 604/608 under
   both, every outcome and output as without it; m3core, libm3 and
   m3front byte-identical to fc47e0ea5d's without it (msirv), and the
   LLVM link test 181/181.

   *Choices step 3 made; confirmed by Tony (2026-12-19):*
   - *Initialized data is flattened to scalar leaves*, not written as
     typed initializers of the constant's MSIR type (a constant array of
     records as `T_uid[n]`).  Typed aggregate initializers would follow
     the typed globals, if wanted.
   - *A global part of which an initializer writes stays bytes*, so a
     typed access to it elsewhere (through a pointer) is to a byte array
     declared object; compilers let char arrays alias everything, but it
     is outside C's effective-type rules.
   - *`<*EXTERNAL*>` variables are declared `extern UINT8 name[]`* and
     accessed untyped, so the declaration cannot clash with a system
     header's own declaration of the symbol (their C types are known from
     MSIR, but are not declared).
   - *Procedures known only by name* (methods, init procedures) are
     declared `void (void)` where nothing else declares them, as M3C
     does.
4. *EH:* `ex_frame` (plain C; decision 1).
   *Done (2026-12-19, branch `msirc-step2`; on msir):* on an `ex_frame`
   target MSIRToC lowers D26's scopes and RAISES checks as MSIRToM3CG
   lowers them to `ex_frame`, against RTExFrame's contract, so its units
   and MSIRToM3CG's (M3C's) interoperate in one program; on an `ex_stack`
   target a unit with EH still falls back ("EH on an ex_stack target").
   - *Frames:* a protected scope (TRY EXCEPT, TRY FINALLY, LOCK; since
     2027-01-02 most FINALLYs and every LOCK link a smaller frame and call
     no setjmp: *FINALLY and LOCK without setjmp*) links an
     EF1 frame (`m3_EF1`, a C struct from M3RT's offsets with the
     activation inline, like the other runtime records) by
     `RTHooks.PushEFrame` at its entry block and calls `m3_setjmp` on a
     `jmp_buf` of its own (`sigjmp_buf` where `m3_setjmp` is sigsetjmp;
     `CTarget.SetjmpLines`, M3C's declaration, now shared); the longjmp
     comes back to the scope's pad, which dispatches on the exception's
     uid to a handler or re-raises (`ResumeRaiseEx`), or, for FINALLY,
     records `Sel_Exc` and runs the FINALLY code.  unwind_to and
     ret_through_envelope unlink the frames they leave at once
     (`PopEFrame`) and enter the first FINALLY code on the way with its
     selector set (MSIREHPlan); end_finally continues the outcome the
     selector holds.  A RAISES clause links an EF3 frame (an EF one for
     RAISES {}) at entry, unlinked before each return.  Handler lists
     are `cseg` items (`HandlesItem`).  An exception's argument comes
     from the activation's argument word: scalars by value (a REAL's
     bits in its low 32), records and arrays copied by the pad, before
     anything can reuse the raiser's frame.
   - *setjmp and C's rules* (C11 7.13.2.1, #1638): in a procedure that
     calls setjmp, the frames, selectors and saved result are
     `volatile`, and so is every slot that code in a protected scope
     changes or lets out, every slot whose address the procedure lets
     out anywhere, and every SSA value made in a protected scope and read
     outside it.  Nothing else need be: an SSA value made before a
     setjmp is not changed after it.  M3C, which has no scopes to go by,
     makes every automatic of such a function volatile.  gcc's
     `-Wclobbered` (in `-Wextra`) warns of every other local of such a
     function, so MSIRToC's units turn it off for gcc.
     `msir/test/ex_frame` checks it: variables changed in a TRY and read
     in its handler or FINALLY code at -O2, also with
   `@M3msircallvolatile`.  With the `volatile`s
     removed from its C, both gcc 16 and clang fail it at -O1, -O2 and
     -O3; with them, both pass.
   - *Found on the way* (not EH): a variable, formal or field named like
     a macro or helper of the unit's preamble (NaN, Infinity, `m3_`,
     `M3_`, `T_`) is renamed `m3_<name>` (p116b's `NaN`); M3C suffixes
     every local and never met it.  A REAL converts to and from an
     address word (an exception's argument).

   Coverage (ARM64_DARWIN, an `ex_frame` C configuration): m3core
   275 of 288 units (from 260), libm3 283 of 294 (from 248); EH
   no longer makes any unit fall back.  What remains is step 5's:
   atomics, multi-word sets, odd-width integers, i64 to f32.

   Verified (ARM64_DARWIN, `ex_frame` C configuration): m3tests 608/608
   in each of three runs: through M3C; with m3core, libm3 and tcp
   shipped through MSIRToC and the tests through M3C; and the same with
   `@M3msirc` on every test (876 test units lowered, about 60 fallen
   back, none for EH).  #1637's failures of the `ex_stack` C mode (p495,
   r014, r015 here) pass under `ex_frame`.  `msir/test/ex_frame` passes
   under clang and gcc 16, at -O0 and -O2, through M3C, with `@M3msirc`
   and with `@M3msircallvolatile`.  M3C's C for m3core and libm3 built
   `ex_frame` is byte-identical before and after `SetjmpLines` (582
   files).  On AMD64_LINUX (magpie), `ex_frame` by `M3_EX_FRAME`, with
   gcc and with clang as the configuration's compiler: m3core lowers 274
   units (ExtendedFloat, with a 128-bit EXTENDED, falls back), libm3 283,
   tcp 29, every one plain C11 under gcc and clang, `-Wall -Wextra -O2`,
   with no diagnostics; the EH test passes in all three builds; m3tests
   608/608 with and without `@M3msirc` under both compilers, and none of
   the four #1637 failures that AMD64_LINUX-c lists.  Without
   `M3_EX_FRAME` nothing changes: m3core, libm3 and m3front
   byte-identical to f817e1e1af's in C and MSIRObj mode (msirv), the
   LLVM link test 181/181, m3tests as before (C 604/608, MSIRObj
   607/608, the known failures).

   *How it is developed and tested, given `ex_stack`:* the C
   configurations of ARM64_DARWIN, AMD64_DARWIN and AMD64_LINUX are
   `ex_stack`, and m3linker refuses to link an `ex_frame` unit with
   `ex_stack` libraries (#1681).  `-DM3_EX_FRAME`, or `M3_EX_FRAME` set
   in the environment (which reaches every cm3 a build or m3tests runs),
   makes those configurations `ex_frame` in the C backend mode, and is an
   error in the LLVM modes; m3core and every library must be built with
   it.  The msir CI job `msirc-exframe` (AMD64_LINUX,
   `msir/test/ci-msirc-exframe.sh`) builds such an install, m3core and
   libm3 shipped through MSIRToC, and runs the EH test and m3tests with
   `@M3msirc`.  The Darwin configuration still compiles with `-x c++`,
   which C that is also C++ does not mind.

   *Decisions step 4 asked for; confirmed by Tony (2026-12-19):*
   - *Testing:* a switch on the existing C configurations (M3_EX_FRAME,
     tested before their includes), not a separate configuration, and
     one msir CI job on it; master is untouched.
   - *volatile by analysis* (`SetupEH`), not M3C's every automatic, kept
     right by `msir/test/ex_frame`; `@M3msircallvolatile`
     (`MSIRToC.allVolatile`) makes every local of a procedure that calls
     setjmp volatile, as M3C does, to bisect a miss.
   - *`-Wclobbered` off* in MSIRToC's units under gcc.
   - *jmp_buf as a C local* (`m3_jmp_buf`, `sigjmp_buf` where
     `m3_setjmp` is sigsetjmp), where MSIRToM3CG and M3C `alloca`
     `m3_jmpbuf_size` bytes: plain C can name the type, and the runtime
     only needs its address.
   - *Frames as C structs from M3RT's offsets* (`m3_EF`, `m3_EF1` with
     the activation inline, `m3_EF3`), checked at compile time like the
     other runtime records.
5. *Coverage:* every op; m3tests (608 tests, 2026-12-20) with no unit falling back; the
   three-stage fixpoint.
   *In progress (2026-12-19, branch `msirc-step2`):*
   - *Odd-width integers* (the i24 of `BITS 24 FOR`, IWide up to a
     word): held in the next width up (INT32 below 32 bits, else
     INT64), as MSIRToM3CG's MType, sign-extended from their width
     after every operation that can leave it (`m3_sext32/64`); their n
     bits zero-extended where they are read unsigned (`m3_zext32/64`:
     udiv, urem, lshr, unsigned compares and range checks, zext, a
     convert to a float or address); in memory their OddIntBytes bytes,
     one at a time in the target's byte order (MSIRToM3CG's
     LoadOddInt), never a typed access, and a slot of such a type is
     bytes.
   - *Multi-word sets* (D19): a value is its bytes (an aggregate);
     union, intersection, difference and symmetric difference word by
     word, singleton and range bit by bit, membership a word's bit,
     `=` and `#` a memcmp, all through `m3_ld/st_UINT64`; a constant is
     a static const array of its words (`MSIRLayout.WideWord`).
   - *Atomics* as M3C does M3CG's: CTarget's `m3_atomic_*` macros on the
     integer type of the memory's size (an address as a word), the
     write barrier first for a traced store, the read barrier after a
     traced read where the front end decided so (D30).
   - *The overflow flags* (`iadd/isub/imul.overflows`, from
     `-OverflowChk`) computed wrapping and tested, as MSIRToM3CG's
     OverflowFlag.
   - *Conversions:* a float and an integer of another size (a bitcast,
     the integer zero-extended or truncated to the float's width, as
     MSIRToM3CG), and an integer of any width to an address, extended
     by its signedness (decision 1 below).
   - *Records by value to and from a C function* (`<*EXTERNAL*>`,
     #1539): the record's C struct, copied from and to its bytes, when
     every member is of a C scalar type, such a struct, an array of
     either (declared as a C array; access to its elements stays
     untyped, O25's), or bytes with no float in them (the ABIs class
     members by float or not).  No record falls back for this any more
     (decision 2).
   - A NIL check of a local's or the unit's address is dropped (gcc's
     `-Waddress`).

   Coverage now (ARM64_DARWIN): m3core 288 of 288 units and libm3 294
   of 294 under `ex_frame`; under `ex_stack` every unit but those with EH
   (m3core 17, libm3 44), which fall back by decision 1.  Every lowered
   unit compiles as plain C11 under gcc 16 and clang, `-Wall -Wextra
   -O2`, with no diagnostics.  m3tests with m3core and libm3 shipped
   through MSIRToC and `@M3msirc` on every test: under `ex_frame`
   608/608, 945 test units lowered and none falling back; under
   `ex_stack` 604/608 (the four #1637 known failures), 824 lowered and
   121 falling back for EH alone.  Found on the way: a `gc.load` whose
   value nothing reads must keep its read barrier (the front end emits
   one for an atomic compare-exchange's expected value; p439).

   *The fixpoint (ARM64_DARWIN, `ex_frame`, `@M3msirc`):* the 13
   packages (m3core through cm3) built and shipped through MSIRToC with
   no unit falling back (1450 C units), their cm3 the stage-2 compiler;
   stage 2 builds the 13 again: every one of the 1450 C files
   byte-identical to stage 1's.  m3tests with stage 2's install (its
   runtime, libraries and compiler all MSIRToC's) and `@M3msirc` on every
   test: 608/608, 942 test units lowered, none falling back.

   On AMD64_LINUX (magpie), gcc and clang as the configuration's
   compiler: under `ex_frame` (`M3_EX_FRAME`) m3core 288 of 288 units
   lowered (ExtendedFloat, with its 128-bit EXTENDED, now among them),
   libm3 294, tcp 29, every one plain C11 under gcc and clang with no
   diagnostics, the EH test passing, m3tests 608/608 with and without
   `@M3msirc`; under `ex_stack` m3core 270 and libm3 250 (the rest EH),
   m3tests 604/608 with and without it (the four #1637 known failures).
   Without `@M3msirc` nothing changes (msirv: m3core, libm3 and m3front
   byte-identical in C and MSIRObj, m3tests as before, LLVM link test
   181/181).  Found there: a padding member beside a float made the
   System V ABI pass a record in a general register where C passes it
   in an SSE one (p426, p428), so a record's C struct now has padding
   only where C's own alignment would not put it.

   *Decisions step 5 asked for; confirmed by Tony (2026-12-20):*
   1. *An integer narrower than an address converts to one extended by
      its signedness*, as an integer widens (A6's rule): i1 and the
      unsigned kinds by zero, the signed kinds by sign.  Before, the
      lowerings disagreed: MSIRToLLVM's `inttoptr` zero-extended every
      source, and MSIRToM3CG sign-extended every one (an integer on its
      stack is sign-extended, and IntToAddr kept it).  Both now follow
      the rule (MSIRToLLVM extends explicitly before `inttoptr`,
      MSIRToM3CG zero-extends an unsigned source first), as MSIRToC did;
      `msir/test/convert` checks each lowering on i1, W8, W32, an
      enumeration, I8 and I32.
   2. *A record passed by value to or returned from a C function is its
      C struct*, and the C compiler applies the ABI, not MSIRCAbi as
      MSIRToLLVM must.  The two cases that fell back are closed (Tony,
      2026-12-20): a record with floats in an array member now declares
      it as a C array of its elements (`REAL v[2]`, `T_<uid> p[2]`), so
      the C compiler classes it as C's own struct (m3test p454: such
      records to and from C both ways, under M3C, MSIRObj and
      `@M3msirc` in both EH models, on ARM64_DARWIN and on AMD64_LINUX,
      where the System V classification bites); and an EXTERNAL
      procedure defined in Modula-3 cannot arise: CM3 allows EXTERNAL
      only in an interface ("External declarations only allowed in
      interfaces"), and a module implementing one is a duplicate
      implementation, so C never calls Modula-3 with a record by value.
   3. *MSIRToC keeps MSIRToM3CG.Expand* until `@M3msirc` becomes a
      backend mode that never falls back; then it can choose the checks
      it keeps (`MSIRRuntime.Expand (m, keep)`), which is all the
      expansion it would do differently.  *Done in step 7a* (2026-12-24),
      in every MSIRToC mode: `Lowerable` judges the unexpanded unit.

   Verified after these (2026-12-20; m3tests now 609 with p454): ARM64_DARWIN
   C mode 605/609 and MSIRObj 608/609 (the known failures); `@M3msirc`
   with the runtime shipped through MSIRToC: `ex_frame` 609/609, 946
   test units lowered, none falling back; `ex_stack` 605/609, 121
   falling back for EH alone.  AMD64_LINUX (magpie), gcc and clang:
   `ex_frame` 609/609 with and without `@M3msirc`, `ex_stack` 605/609
   with and without it, MSIRObj 608/609; m3core, libm3 and m3front
   byte-identical to cff3397ca6's in C and MSIRObj; LLVM link test
   181/181.  The 13 packages' C and LLVM output on ARM64_DARWIN is
   byte-identical before and after decision 1's fix.
6. *C's rules:* drop #1669's flags for MSIRToC output; m3tests at -O2
   under gcc and clang (#1675's job), and once with
   `-fsanitize=undefined` as a checker.
   *Done (2026-12-20, branch `msirc-step2`; on msir):*
   - *The flags per unit.*  #1669's flags are Unix.common's
     `m3back_c_semantics`: `-fno-strict-aliasing`, `-fwrapv`,
     `-fno-strict-overflow`.  `M3Backend.typedC` says whether MSIRToC
     wrote the unit just compiled, the Builder defines `M3_C_TYPED`
     ("TRUE" or "") before calling `compile_c` for the unit's C, and
     `compile_c` leaves the flags out for a typed unit.  M3C's units,
     fallen-back ones included, keep them; without `@M3msirc` nothing
     changes; a config that does not read `M3_C_TYPED` keeps them
     everywhere.
   - *-O2:* m3tests with m3core and libm3 built `-O @M3msirc` and every
     test `-O @M3msirc`, MSIRToC's units without the flags: ARM64_DARWIN
     (clang) `ex_frame` 609/609, `ex_stack` 605/609 (the four #1637
     known failures).  AMD64_LINUX (magpie), gcc and clang, the same
     at -O2: with `@M3msirc` `ex_frame` 609/609 and `ex_stack` 605/609
     under both compilers.  No place was found where strict aliasing or
     undefined overflow changes MSIRToC's behaviour.  Without
     `@M3msirc` (M3C, with the flags) gcc gives the same, but clang -O2
     fails p329 and p371 in both EH models, M3C's findings, not
     MSIRToC's: p329's `Long.Insert (16_FF, 16_5A, 64, 0)` gives
     garbage (a shift by the full width), and p371 faults a subscript
     out of range in an open-array constructor's equality; MSIRToC
     passes both.  Without `@M3msirc` the default build is unchanged
     (msirv: m3core, libm3 and m3front byte-identical in C and MSIRObj,
     m3tests C 605/609 and MSIRObj 608/609, LLVM link test 181/181).
   - *-fsanitize=undefined* (ARM64_DARWIN, `ex_frame`, everything
     through MSIRToC, `-O`): 608/609.  Two reports, neither MSIRToC's:
     m3core's dtoa.c:3315 shifts a negative value left (gdtoa's own C,
     a runtime-library finding, harmless in practice), and r002, whose
     intended stack overflow the sanitizer's own SEGV handler takes
     (a false positive).  `-fsanitize=address` was not run.
     *Corrected (2026-12-20):* Apple clang accepts `-fsanitize=function`
     on arm64 but checks nothing, so that run could not see function-type
     mismatches.  On AMD64_LINUX with clang 22 (`ex_frame`, m3core,
     libm3, tcp and every test through MSIRToC) it found MSIRToC
     declaring an integer formal by its MSIR type (a CARDINAL as UINT64)
     while a call through a procedure value or method states the
     argument's (INT64): TextCat's get_chars, Atom's AtomAtomTbl.Init,
     Pickle's WriteInt, 860 reports in all.  MSIRToC's function types
     now state every integer as the signed type of its width (`SigInt`),
     in definitions, prototypes and indirect calls alike.
     *Narrowed (2026-12-25, branch `msirc-unsigned`):* only an integer as
     wide as INTEGER or wider is stated signed.  One narrower is stated at
     its own type, unsigned if it is (CHAR, enumerations, BOOLEAN, Word8
     .. Word32 on a 64-bit target), as M3C declares it and MSIRToLLVM
     marks it `zeroext`: C's conventions extend a narrow argument or
     result by its C type's sign (x86-64 and Apple arm64 below 32 bits,
     s390x below 64, RISC-V every `int`), and optimised C trusts it, so
     an `unsigned char` 255 reached C as 0xFFFFFFFF (p470 through MSIRToC
     at -O3, ARM64_DARWIN `ex_frame`: six checks failed with `@M3msirc` and
     `@M3msircstrict`, none after; MSIRToM3CG's `SigType` had the same
     bug, e5c3cf3cbd).  Signedness-only mismatches of procedure values
     arise at INTEGER's width (a CARDINAL formal), not below it: a narrow
     argument is converted to its formal's type.  Under
     `-fsanitize=undefined` (AMD64_LINUX, clang 22, `ex_frame`, m3core,
     libm3, tcp and m3tests through `@M3msircstrict`) the function-type
     reports went from six to one, the five gone being p470's C calling
     its Modula-3 procedures as `unsigned char (*)(void)` etc.; the one
     left is p470's `long` for `INT64` (`long long`), a test program's C
     type.  m3core's and libm3's C on AMD64_LINUX changes in 208 of 582
     files and only by UINT8/16/32 for INT8/16/32 (prototypes,
     definitions, return and argument casts, 192 function-pointer casts),
     and 492 formals now share their slot (Survey's coalescing wants
     equal C types), dropping a copy each.  On I386_LINUX UINT32 stays
     INT32 (INTEGER's width).  Also found:
     m3core's ThreadPThreadC.c called the collector's stack callback, a
     `PROCEDURE (start, limit: ADDRESS)`, as `void (*)(void *, void *)`;
     it now states the Modula-3 type.  What remains is outside
     MSIRToC: test programs' C calling Modula-3 procedures with C's own
     types (`long` for INTEGER, `P4 *` for a record's address: p427,
     p430), Modula-3 calling those C functions through procedure values
     with its own (`char *` for an array, `long long` for `long`), which
     Modula-3 cannot know; dtoa.c's shift of a negative value; and r002,
     whose intended stack overflow the sanitizer's SEGV handler takes.
     With both fixes, under `-fno-sanitize-recover=all`: m3tests 605/609,
     failing r002, p427 and p430 (the test programs' C types) and p040
     (dtoa.c); in recover mode 608/609 (r002), four reports in all.
     `@M3msirc` m3tests otherwise as before (ARM64_DARWIN and AMD64_LINUX,
     gcc and clang, both EH models), the default build unchanged.

   *Choice step 6 made (for Tony):* the per-unit flags go through a
   quake variable the Builder sets and `compile_c` reads, not a new
   `compile_c` parameter (which every config's `compile_c` would have to
   take) nor pragmas in the C (clang ignores `#pragma GCC optimize`).
6a. *32-bit targets* (step 7's first prerequisite).
   *Done (2026-12-21, branch `msirc-32`; on msir):* `Lowerable` no
   longer declines every unit of a 32-bit target; MSIRToC takes targets
   whose addresses and INTEGER are 32 or 64 bits and of one size.
   - *INTEGER and words by the target* (`Setup`): `IntC`, INTEGER's C type
     (INT32 or INT64), in the runtime records (`FK.Int`), binders,
     `m3_fault`, brands, TEXT literals, TYPECASE and handler tables,
     selectors and the RefHeader word the barriers read; `WordC`, a word's
     (UINT32 or UINT64), for multi-word sets (D19's words are
     `Target.Word.size`, so a 32-bit set of 96 bits is three words, which
     the 64-bit stride missed) and their constants.  LONGINT is INT64 and
     LONGREAL `double` everywhere, as MSIR types them; 64-bit arithmetic,
     division included, is C's own on a 32-bit target (the compiler's
     helpers: libgcc's `__divdi3`, MSVC's `_alldiv`), as in M3C.
   - *Alignment: C's, not a bound* (`CAlign`).  An 8-byte scalar member
     or global is aligned as the target's C ABI aligns it in a struct
     (`Target.Longint.align`, #1662's `Align64On32`: 4 under the i386
     System V ABI, 8 under Visual C++ and ARM's EABI), not 4 on every
     32-bit target as `CTarget.ScalarAlign` has it for M3C, which only needs
     a bound.  MSIRToC leaves out the padding C's own alignment would put
     in (p428), so it must know that alignment exactly; with
     ScalarAlign's 4 a LONGINT at 4 mod 8 on I386_NT would be declared
     without padding and C would move it, and a constant's leaves (which
     have no offset assertion each) would shift.
   - *Sizes:* an `ADDRESS` leaf is `Target.Address.bytes`; an address or
     set-word constant is an integer of `Target.Integer.size`.
   - *Counts and bounds:* a subscript check compares unsigned at
     INTEGER's width (or an operand's, if wider); a CASE switches on
     INTEGER's type unless the selector is wider; a shift's or rotate's
     count is tested or masked in a word's unsigned type or its own if
     wider (a LONGINT count on a 32-bit target), not always UINT64, which
     g++ -m32 warned of as an overflow when the count was a negative
     constant (p136).
   - *A 32-bit cm3:* `Lit64` and `IntLit` read the same whatever the width
     of the compiler's INTEGER (FIRST (INTEGER) is -2^31 there, which
     `Lit64` printed as INT64's minimum), and a CASE label range is
     walked without `FOR v := lo TO hi`, which never ends for hi =
     LAST (INTEGER) (p186: the compiler ran out of memory).
   - *An exception argument wider than a word* by value falls back (the
     activation's argument is a word; m3front passes it by reference).
   - *I386_NT's conventions* need nothing new: a WINAPI procedure, called
     or called through a procedure value, is declared `__stdcall` as M3C
     declares it (`CallConv`), so the C compiler decorates and pops as for
     M3C's units; `__cdecl` elsewhere.
   - *Found on the way, in m3front:* `Word.Extract` and `Insert` (and
     `Long`'s) bounded `i + n` below by the compiler's FIRST (INTEGER), not
     the target's, so a 64-bit cm3 generating a 32-bit target's code
     checked `i + n < (INT32)-2^63`, that is `< 0`, where a 32-bit cm3
     checks nothing; now `Target.Integer.min`.  On 64-bit targets the
     MSIR is the same.
   - `M3_EX_FRAME` (step 4) now also switches I386_LINUX's and I386_NT's C
     configurations to `ex_frame`, and msir CI's `msirc-exframe` job runs
     on I386_LINUX (`known-failures/I386_LINUX-msirc-exframe`, empty) as
     well as AMD64_LINUX.

   Verified (2026-12-22):
   - *64-bit unchanged.*  AMD64_LINUX (magpie): m3core, libm3, set,
     sysutils, tcp, m3middle, msir and m3front compiled with `@M3msirc`
     under `ex_stack` and under `ex_frame`: of 1,341 C files in each, all
     but the five whose sources changed (MSIRToC.m3 and m3front's
     Word/Long Extract and Insert) byte-identical to 172c933893's, the
     same units lowered (1,303 and 1,404).  The default build (msirv):
     C and MSIRObj output of m3core, libm3 and m3front byte-identical, no
     abandons, LLVM link test 181/181, m3tests C 607/611 and MSIRObj
     610/611, known only.  ARM64_DARWIN: m3tests C 607/611 and MSIRObj
     610/611, known only; LLVM link test 181/181.
   - *I386_LINUX* (magpie, the d5.12.3 bootstrap, `M3_EX_FRAME=1
     concierge upgrade`, g++ -m32 as the configuration's compiler, as
     `ci-msirc-exframe.sh` does): m3core and libm3 shipped through MSIRToC,
     the EH test passing through M3C, `@M3msirc` and
     `@M3msircallvolatile` at -O2, and m3tests with `@M3msirc` on every
     test 611/611, 1,546 units lowered and none fallen back; through M3C
     (the same install, before MSIRToC) also 611/611.  The stress probes
     (aj, exs, exs2, p447) through MSIRToC at -O0 and -O and through M3C
     at -O: 2,940 runs, none failing.  A 64-bit cm3 generating
     I386_LINUX's C for m3core (`-DTARGET=I386_LINUX`) writes the same 290
     files as the 32-bit cm3 does (eight differed before the m3front fix).
   - *I386_NT* (the Windows VM, MSVC 2022 x86, compiling MSIRToC's C as
     C++ as the configuration names it `.cpp`; the d5.12.3 install,
     `M3_EX_FRAME=1 concierge upgrade`): m3core and libm3 shipped through
     MSIRToC, m3tests with `@M3msirc` on every test 611/611 (954 units
     lowered, none fallen back); through M3C 611/611.  #1637's p452, p495,
     r014 and r015 pass on both 32-bit targets under `ex_frame`.
   - *msir CI* (run 50909870180 on `msirc-32`): every job green, the new
     I386_LINUX `msirc-exframe` leg included (the EH test; m3tests
     611/611 with `@M3msirc`, 937 units lowered, none fallen back).

   *Choices made (for Tony):*
   - *C's exact alignment for 8-byte scalars* (`CAlign` from
     `Target.Longint.align`), in MSIRToC only; `CTarget.ScalarAlign`
     keeps M3C's bound.
   - *INTEGER's width for the C a check, CASE or count is written in*
     (INT32/UINT32 on 32-bit), not INT64 everywhere: the C compiler then
     works in the machine word, and 64-bit output is unchanged.
   - *64-bit arithmetic on 32-bit targets is plain C on INT64/UINT64*,
     the compiler's runtime helpers included, not helpers of MSIRToC's
     own: the C compilers have done it for decades, and M3C does the same.
7. *Bootstrap:* `make-bootstrap` from MSIRToC; then M3C retires once no
   target and no unit needs it (the MSVC targets checked on the Windows
   VM).
7a. *A strict mode, MSIRToC's own expansion, and an escape to M3C* (the
   step 7 plan's first step, 2026-12-21, section 8; no default changes).
   *Done (2026-12-24, branch `msirc-strict`; on msir, 529ac420e6..53a2babb6a):*
   - *Strict: `@M3msircstrict`.*  It selects MSIRToC as `@M3msirc` does
     (it needs no `@M3msirc` beside it), but a unit `Lowerable` declines
     is a fatal error, "MSIR -> C: unit not lowered (@M3msircstrict):
     Foo.m3", after the reasons on stderr, not a fallback to MSIRToM3CG
     and M3C.  `@M3msircverbose` and `@M3msircallvolatile` work with it
     as with `@M3msirc`; the type table is built for it (`MSIREmit`).  In
     an `ex_stack` configuration it is refused up front, at the first unit
     (`M3Backend.Open`), with a message naming `M3_EX_FRAME`.
   - *Its own expansion* (step 5's decision 3).  MSIRToC no longer calls
     `MSIRToM3CG.Expand`, which is gone; `Lower` runs
     `MSIRRuntime.Expand (m, MSIRToC.KeepCheck)`, keeping every
     nil_check, subscript_check and range_check, of any width, signed or
     unsigned, with constant or variable bounds, which it writes as C
     tests (`if (...) m3_fault (line*32+code);`).  MSIRToM3CG's KeepCheck
     keeps only what M3CG has ops for: a range check with constant bounds,
     no wider than a word, and unsigned only at a word's width; a
     subscript check no wider than a word.  Shape checks, NARROW, `fault`
     and the overflow checks are still expanded, for both.  So that a
     unit falling back under `@M3msirc` is still the one MSIRToM3CG would
     have had, `Lowerable` now judges the unit before the expansion and
     leaves it as it was: an op Expand replaces (`MSIRRuntime.Expands`,
     newly exported) is judged by what its expansion needs, its operands
     and result as any op's, the runtime procedures its code calls
     declared (`MSIRRuntime.ExpandHooks`, newly exported and used by
     `Hooks`), and a raise's exception and argument word.  `Lower` then
     expands and asserts that the result passes the same checks.
   - *What it changes in the C* (MSIRToC's units only; nothing else
     reads the new keep): a newly kept check is one C test where the
     expansion wrote a compare into a `UINT8` temporary, a branch to a
     fault block at the end of the procedure (`RTHooks__ReportFault
     (&M_Mod.info_0, line*32+code)` then `m3_fault (UnhandledException)`
     for the unreachable) and a continuation label; and the expansion's
     later `chk_fault_N`/`chk_cont_N` labels and `_tN` temporaries are
     renumbered.  (Every such unit already had the `m3_fault` helper, for
     the unreachable.)  On 64-bit targets the checks newly kept are range
     checks with a variable bound (on AMD64_LINUX 285 of 295 in m3core,
     libm3 and m3tests, all signed 64-bit) and unsigned range checks
     narrower than a word (10, all in tests); on 32-bit targets also
     range checks on LONGINT values, wider than a word (on I386_LINUX 30
     of 325, the other 295 as on AMD64_LINUX).  The fault reported, code
     and line, is the same.
   - *Escape to M3C: `@M3nomsirc[=UNITS]`.*  Wherever MSIRToC is
     selected, also under `@M3msircstrict`, the units named go through
     MSIRToM3CG and M3C as if MSIRToC were not selected, or every unit if
     none is named: `@M3nomsirc=Text.m3,RT0.i3`, a bare name (`Foo`)
     naming both `Foo.i3` and `Foo.m3`.  `@M3msircverbose` reports each
     such unit ("msir-c: Text.m3 M3C: @M3nomsirc").  Its units keep
     #1669's flags, as fallen-back ones do (`typedC`).
   - *CI.*  msir CI's `msirc-exframe` legs (AMD64_LINUX, I386_LINUX) run
     strict (`ci-msirc-exframe.sh`, `MSIRC=@M3msircstrict` unless set;
     the EH test takes `MSIRC` too), so they fail on any fallback, and
     build m3core twice more, plain and with `@M3msircstrict @M3nomsirc`,
     failing unless the C is byte-identical.

   Verified (2026-12-24):
   - *The default build is unchanged* (ARM64_DARWIN; the new cm3 against
     607c5f9f92's, the same install and sources): C and MSIRObj output of
     m3core, libm3 and m3front byte-identical (288, 294 and 597 files in
     each mode); m3tests C 612/616 (p452, p495, r014, r015) and MSIRObj
     615/616 (p495), known only; the LLVM link test 181/181.
   - *`@M3msirc` under `ex_stack`* (ARM64_DARWIN): the same units lowered
     and fallen back, with the same reasons (m3core 17 and libm3 44, EH);
     every fallen-back unit's C byte-identical; the C of 9 of m3core's
     lowered units and 13 of libm3's differs, by kept checks only.
   - *Strict under `ex_frame`* (`M3_EX_FRAME=1`), on AMD64_LINUX and
     I386_LINUX (magpie, the CI images, as `msirc-exframe` builds them:
     the d5.12.2 and d5.12.3 bootstraps, `concierge upgrade`, tcp; m3core
     and libm3 shipped strict; the EH test at -O2 through M3C, strict and
     with `@M3msircallvolatile`: all pass; m3tests with `@M3msircstrict`
     on every cm3): AMD64_LINUX and I386_LINUX 616/616 each, no unit
     fallen back.  On ARM64_DARWIN (m3core, libm3 and tcp shipped
     strict): the EH test passes, m3tests 616/616, no unit fallen back.
   - *A unit MSIRToC declines under `ex_frame`* (ARM64_DARWIN; a Main
     calling two `<*EXTERNAL*>` procedures of one C name and different
     types, "two declarations of s7a_foo"): with `@M3msircstrict` the
     compilation stops at Main.m3 with that reason; with `@M3msirc` Main
     falls back; with `@M3msircstrict @M3nomsirc=Main` it goes to M3C
     and the interfaces through MSIRToC.  Under `ex_stack`,
     `@M3msircstrict` stops at the first unit with the refusal.
   - *The C of every unit*, strict against 607c5f9f92's `@M3msirc`, both
     `ex_frame`: identical but for the kept checks.  AMD64_LINUX: of
     m3core's 288 files 14 differ, of libm3's 294 30, of the tests' 1,381
     26; I386_LINUX: of 290, 294 and 1,378, 16, 33 and 30.  Every
     difference is a newly kept check
     replacing an expanded one (in each differing file the fault blocks
     removed equal the checks newly kept), and the new code with
     MSIRToM3CG's KeepCheck in MSIRToC (a verification build, not
     committed) writes C byte-identical to 607c5f9f92's for every unit of
     m3core, libm3 and the tests on both targets, and on ARM64_DARWIN for
     m3core and libm3 under `ex_stack` and m3core under `ex_frame`.
   - *The escape* (AMD64_LINUX, I386_LINUX and ARM64_DARWIN, `ex_frame`):
     m3core with `@M3msircstrict @M3nomsirc` byte-identical to a plain C
     build (288 files); with `@M3nomsirc=Text.m3,RTHooks.i3,RTAllocator,
     ThreadPThread.m3` the five units named byte-identical to the plain
     build's and the other 283 to the strict build's.
   - *msir CI* (run 51451968835, on `msirc-strict` at 5321da8aa2, whose
     code differs from this entry's only in where `UnitName` lives):
     every Linux and Windows job green, 17 of them, the two
     `msirc-exframe` legs strict and their escape checks passing (m3core's
     288 and 290 C files identical with `@M3nomsirc`); the four macOS jobs
     waited in the runner queue.  Run 51459196194, at d17ad56665: 20 jobs
     green, the `msirc-exframe` legs again with their escape checks
     passing, and AMD64_DARWIN's C and MSIRObj ladder and ARM64_DARWIN's C
     among them; ARM64_DARWIN's MSIRObj ladder never got a runner and was
     cancelled in the queue three times (as on `msir`'s own runs that
     day).  Its path is the one checked on the Mac above: MSIRObj 615/616,
     link test 181/181, output byte-identical.

   *Choices made (for Tony):*
   - *Names* in the `@M3msirc` family: `@M3msircstrict`, a switch of its
     own that implies `@M3msirc`, not a modifier of it; `@M3nomsirc`, after
     the `@M3nomsir*` switches that turn a lowering's feature off
     (`@M3nomsirchecks`, `@M3nomsirtrees`), rather than the plan's
     `@M3m3c`.
   - *Strict is refused under `ex_stack`*, not reported per unit: by
     decision 1 MSIRToC is the C back end only of an `ex_frame` target, so
     a strict run there is a mistake, and per unit it would fail at
     m3core's first unit with a TRY anyway.  It is refused even with
     `@M3nomsirc`.
   - *Lowerable judges the unexpanded unit*, rather than MSIRToC keeping
     `MSIRToM3CG.Expand` under `@M3msirc` and its own expansion only under
     `@M3msircstrict` (decision 3 read literally): one expansion in both
     modes, so a lowered unit's C does not depend on the mode, and a unit
     that falls back is untouched.  The cost is that `Lowerable` judges
     the expandable ops by what their expansion needs, which `Lower`'s
     assertion keeps honest (it re-runs the checks on the expanded unit,
     a second linear walk per lowered unit).
   - *MSIRToC keeps the nil, subscript and range checks*, the ones it
     already wrote; shape checks (a single compare) could join them.
   - *The escape is an `@M3` parameter*, per compilation with an optional
     unit list; a per-package or per-configuration way back (a quake
     variable, the plan's alternative) waits for the default switch (7j).
   - *The generated main program* (`M3Backend.Open (fromFront := FALSE)`)
     still goes straight to M3C, in every mode, strict included: it is not
     built from MSIR.  Retiring M3C (7n) needs it written another way.

7i. *MSIRToC as the C back end of the targets already `ex_frame`*:
   AMD64_FREEBSD, AMD64_MINGW and S390X_LINUX (the step 7 plan's step 7i;
   no EH model changes, so no link breaks).  *Done (2026-12-25, branch
   `msirc-7i`; on msir):*
   - *Selection: `M3_MSIRC`,* a configuration variable inside
     `M3_BACKEND_MODE = "C"` (the plan's decision 6: no new mode name, so
     the previous release's cm3 reads the configuration), after 7o's
     `M3_EX_SEH`.  The Builder reads it into `Target.MSIRC` in the C mode
     only (`CompileUnits`); the other back ends ignore it, so a
     configuration may set it whatever the mode (S390X_LINUX's MSIRObj and
     MSIRAsm are MSIRToLLVM, untouched).  `SetupEHModel` refuses it beside
     the stack walker in the C mode, as 7a refuses `@M3msircstrict` under
     `ex_stack` ("MSIRToC lowers exception handling only under ex_frame and
     ex_seh ...").  It means `@M3msircstrict` for every unit from the front
     end (`M3Backend.MSIRToCFor`, `LowerC`; a unit MSIRToC declines stops
     the compilation, "unit not lowered (M3_MSIRC)"), with
     `@M3nomsirc[=UNITS]` still the way back to M3C per compilation;
     MSIREmit builds the type table for it.  A cm3 from before 7i does not
     read `M3_MSIRC` and writes M3C's C, as before.
   - *The three configurations* set it unless `M3_NOMSIRC` is defined
     (`-DM3_NOMSIRC`) or set non-empty in the environment, which keeps a
     whole build (concierge, m3tests) on MSIRToM3CG and M3C: the
     per-configuration way back 7a left for the default switch, in the
     form of step 4's `M3_EX_FRAME`.  No other configuration sets it.
   - *The C is compiled as the configurations compile it today: as C++*,
     not C.  The units keep M3C's names (`.cpp`); FreeBSD's `SYSTEM_CC` is
     `c++ -x c++`, MinGW's `compile_c` passes `-xc++` to its g++, and
     S390X_LINUX's gcc takes a `.cpp` as C++.  MSIRToC's C is still valid
     C++ (step 2's dialect choice), so nothing needed changing; plain C
     (`.c`, plan decision 7) is 7c/7d's.  The generated main program is
     still M3C's `_m3main.cpp` (7a's last choice).
   - *The bootstrap path* (plan 4.3: no reverse two-phase).  A target
     upgraded from a released bootstrap (AMD64_MINGW from d5.12.3's
     AMD64_NT one, as `amd64_mingw.yml` does): concierge's first pass is
     the release's cm3, which ignores `M3_MSIRC` and writes M3C's
     `ex_frame` C; its second pass is the new cm3, which rebuilds the
     front end, m3core and libm3 included, through MSIRToC, strictly; the
     install is MSIRToC's but for each program's `_m3main`.  No config
     edit between the passes.  AMD64_FREEBSD and S390X_LINUX have no
     released bootstrap: CI makes one on AMD64_LINUX with this tree's cm3
     (`cross-bootstrap.yml`, `make-bootstrap --target`), which reads the
     target's configuration, so their bootstraps are MSIRToC's C already
     (the plan's 4.4 for these targets, ahead of 7k), and every pass after
     is MSIRToC's.

   Verified (2026-12-25):
   - *S390X_LINUX* (magpie, `cm3-s390x-cross`: an AMD64_LINUX cm3 from
     this tree by `concierge upgrade` from d5.12.3, cross-compiling with
     s390x-linux-gnu-gcc, programs under qemu-user): m3core, libm3 and tcp
     strict through MSIRToC by the configuration alone, 611 C files, every
     unit lowered, none fallen back (m3core's 288 files each with
     MSIRToC's preamble); the same with `M3_NOMSIRC` set in `cm3.cfg`,
     none through MSIRToC.
     m3tests: through MSIRToC 612/619, through M3C 612/619, the same seven
     qemu-only thread-signal failures in both (p005, p006, p007, p442,
     p446, p459, p461; `S390X_LINUX-msirc-qemu`), no test unit fallen
     back.  The big-endian probes (betest, behx: packed fields, wide sets,
     odd-width integers, C reading Modula-3's sets and records) and the C
     interoperation tests p411, p426, p434, p454, p470 and p471 as
     programs: MSIRToC's output identical to M3C's, and to the expected
     output where the test has one.  No big-endian MSIRToC bug showed, so
     this branch has no MSIRToC fix.  m3core with `@M3nomsirc` under
     `M3_MSIRC` byte-identical to the `M3_NOMSIRC` build (288 files).  The d5.12.3 release's cm3, given
     this configuration, builds m3core as M3C (none of its 288 files
     MSIRToC's).  `make-bootstrap --target S390X_LINUX` from this tree's
     cm3: 1,347 C files, 1,345 MSIRToC's, the other two the `_m3main.cpp`
     of cm3 and mklib; cross-built with CMake (s390x-linux-gnu-g++, as
     C++), its cm3 runs under qemu.
   - *AMD64_MINGW* (the Windows VM, MSYS2's mingw-w64 gcc, from d5.12.3's
     AMD64_NT bootstrap as `amd64_mingw.yml`): `concierge upgrade`
     (12 minutes, both passes) and tcp; m3core, libm3 and tcp rebuilt
     with the per-unit report, 608 C files, every unit lowered, none
     fallen back, every file with MSIRToC's preamble; m3tests, every test
     through MSIRToC, 977 test units lowered and none fallen back: none
     failing (check-results' 618 tests), as `AMD64_MINGW-msirc` has it.
     m3core with `@M3nomsirc` byte-identical to `M3_NOMSIRC=1`'s (287
     files); the release's cm3 with this configuration writes M3C (none of
     its 287 files MSIRToC's).  gcc compiles the units as C++ (`-xc++`).
   - *AMD64_FREEBSD* (msir CI's FreeBSD 15 VM job, by hand; nothing
     local can run FreeBSD): its bootstrap made by this tree's AMD64_LINUX
     cm3 (MSIRToC's C, compiled by FreeBSD's clang++ with CMake), then
     `concierge full-upgrade` (13 minutes; the headless packages) and
     m3tests, every unit through MSIRToC, strictly: no failure (618 tests,
     `AMD64_FREEBSD-msirc` empty).
   - *Everything else unchanged* (ARM64_DARWIN, the new cm3 against
     f4702df3a8's, the same install and sources): C and MSIRObj output of
     m3core, libm3 and m3front byte-identical (288, 294 and 597 files in
     each mode); m3tests C 615/619 (p452, p495, r014, r015) and MSIRObj
     618/619 (p495), known only; the LLVM link test 181/181.  On
     ARM64_DARWIN's `ex_stack` C configuration `-DM3_MSIRC` is refused
     with the message above; under `M3_EX_FRAME` it gives m3core's 288
     files byte-identical to `@M3msircstrict`'s, every unit lowered, and
     with `@M3nomsirc` beside it byte-identical to a plain build; the old
     cm3 with `-DM3_MSIRC` writes exactly its plain output.
   - *msir CI* (dispatched by hand at 05319360fd, `jobs: all`, run
     51778834252, and `jobs: s390x-native`, run 51778877112): every job
     that got a runner green, 29 of them.  AMD64_MINGW
     (`full-upgrade all -caltech-other -caltech-parser -m3-scheme`, so the
     standard packages too, strictly through MSIRToC; m3tests none failing),
     AMD64_FREEBSD (above), S390X_LINUX under qemu-user (CI's
     cross-made, MSIRToC bootstrap, `full-upgrade` and m3tests emulated:
     the seven qemu-only failures, `S390X_LINUX-msirc-qemu`) and natively
     on IBM's s390x runner (`full-upgrade`, then m3tests 619/619, none
     failing); every other target's jobs as before, the two `msirc-exframe`
     legs and AMD64_NT-seh included.  ARM64_DARWIN's C job and MSIRObj
     ladder and the release dry run's macOS build never got a runner and
     were cancelled, so the dry run's verify jobs (MinGW's among them) were
     skipped; ARM64_DARWIN's path is the one checked on the Mac above.

   *Choices made (for Tony):*
   - *A configuration variable, `M3_MSIRC`*, not the compiler's default
     inside `"C"` on these targets with the configuration saying nothing:
     the choice stays in the configuration, where 7o's `M3_EX_SEH` and the
     EH model already are, and the compiler stays target-neutral.  At 7j
     the variable can become the default (set in `cm3cfg.common` or read
     as TRUE when absent) and `M3_NOMSIRC` the switch back.
   - *Strict, not falling back*: a unit MSIRToC cannot lower is an error
     on these targets, as plan section 5 wants for CI and as ex_seh has it;
     `@M3nomsirc` and `M3_NOMSIRC` are the ways back.
   - *Ignored, not refused, by the other back ends*, unlike `M3_EX_SEH`,
     which changes the model for every back end: `M3_MSIRC` only chooses
     the C back end's lowering.
   - *`M3_NOMSIRC`* (define or environment) as the whole-build escape,
     beside `@M3nomsirc`; without it a user could not go back to M3C for a
     concierge upgrade, which passes no `@M3` parameters.
   - *The lists renamed*: `known-failures/<TARGET>-msircg` became
     `-msirc` for the three targets (contents unchanged), since no job runs
     them through MSIRToM3CG and M3C any more; msir.yml passes
     `known-failures: msirc` to their four jobs (MinGW, FreeBSD, S390X
     under qemu, S390X native).
   - *Still C++*: these targets compile MSIRToC's C as C++ until 7c/7d name
     it `.c`; S390X_LINUX's gcc would then compile it as C at once, while
     FreeBSD's and MinGW's configurations force C++ (`-x c++`) and would
     need their compile lines changed.

   *What remains of 7i*: landing on msir (Tony's word, after this
   entry's CI run); the MinGW check of a release's AMD64_NT dist (the
   release dry run's verify job, which waits on a macOS build that got no
   runner in the run above); and the jobs' status, MinGW advisory as on
   master (#1287), FreeBSD and S390X by hand.  Beyond 7i: plain C for these
   targets (7c/7d), the generated main program (7n), and master's own
   configurations, which change only with D25's merge.

7o. *SEH in C on AMD64_NT* (decision 1 as amended 2026-12-24; the step 7
   plan's step 7o).  *Done (2026-12-24, branch `msirc-seh`; on msir, 8ddf3d99fd..a6d496e879;
   not the default):*
   - *Selection: `M3_EX_SEH`.*  AMD64_NT (and ARM64_NT, not yet run)
     take `-DM3_EX_SEH`, or `M3_EX_SEH` set in the environment, before
     their includes, in place of ex_stack's `M3_USE_STACK_WALKER`; it
     needs `M3_BACKEND_MODE = "C"`.  `Builder.SetupEHModel` makes it the
     third model, `Mx.EHModel` "ex_seh" (`M3_EH_MODEL`, so link files
     record it and m3linker rejects a mix, #1681), an error beside the
     stack walker or another back end.  The front end and MSIR see
     `Target.Has_SEH`; `Has_stack_walker` stays FALSE, so the front end
     compiles as for ex_frame and nothing is C++.  Under ex_seh every
     front-end unit goes through MSIRToC, strictly (a unit it declines
     fails the compilation, "unit not lowered (ex_seh)"), `@M3nomsirc` is
     refused, and the C is named `.c` and compiled as C11 (`-std:c11`)
     without `-EHs` (NT.common, keyed on `M3_EH_MODEL`, so that a cm3
     from before ex_seh, which writes ex_frame C++, keeps `-EHs`).  The
     generated main program is still M3C's `_m3main.cpp` (7a's last
     choice), C++ without exception handling.
   - *Transition* (an existing AMD64_NT install, ex_stack): with
     `M3_EX_SEH=1` in the environment, `concierge upgrade --backend c`.
     Its first pass is the old cm3's, which does not know `M3_EX_SEH`
     and so builds ex_frame (M3C, setjmp; the config no longer asks for
     the stack walker); its second pass is the new cm3's, ex_seh
     throughout.  No config edit between the passes, unlike the
     ex_frame-to-ex_stack transition.  Then everything else rebuilt
     (link files record the model).  On the VM from #1772's install
     (master, ex_stack): the upgrade 2.5 minutes, and the ex_seh cm3
     rebuilds the front end from realclean (a third pass).
   - *MSIRToC* ("ex_seh EH" section, `SetupSEH` to `SehAssemble`).  C's
     `__try` is lexical where D26's scopes are a flat CFG, so the blocks
     are emitted by scope (`SehPlanOrder`): each protected scope's blocks,
     and its children's, inside its `__try`; a handler's in its parent's
     region; a FINALLY's code inside its `__finally`.  A branch into a
     protected scope goes to a label before its `__try`.  TRY EXCEPT is
     `__try {} __except (RTExSeh__Except (info, handles, &act)) {}`, the
     handler chosen by the copied activation's uid; TRY FINALLY and LOCK
     are `__try {} __finally {}`: an exit (unwind_to, ret_through_envelope)
     records its outcome in the selector and goes to the end of the
     `__try` body, so the FINALLY runs on the normal path (no local
     unwind), and after the `__finally` the outcome is continued.  FINALLY
     code that leaves it (RETURN, EXIT) is a `return` or `goto` out of the
     `__finally` (below, choices).  Only FINALLY code that reads the
     activation, which a `__finally` cannot see, is lowered as a handler:
     `__except (RTExSeh__Except (info, NIL, &act))`, the FINALLY code,
     then `ResumeRaiseEx`.  A
     RAISES check is a `__try`/`__except` around the procedure's body,
     filter `RTExSeh__Raises`, handler `RTExSeh__Blocked`.  No setjmp, no
     `volatile`, no frame pushed.  The unit declares `_exception_info`
     (the intrinsic behind `GetExceptionInformation`) rather than
     including `<excpt.h>`, which in C defines `try`, `except`, `finally`
     and `leave` as macros.
   - *m3core: `ex_seh/RTExSeh.m3`* (`EXPORTS RTException, RTExSeh`).  A
     raise is `RaiseException (16_E04D3300, 0, 1, &act)`; the filters
     copy the activation in the search phase.  `Except` takes a Modula-3
     exception its list names (any, for NIL) and a hardware fault only if
     the list names `RuntimeError.E` or is NIL, filling the activation
     with the fault's `RuntimeError.T` and pc (O22's lazy rule; never a
     stack overflow, a breakpoint or a C++ exception).  The fault table
     and the code have one definition, `WIN32/RTWinExc.i3`, which RTSignal
     now uses too.  An exception nothing takes: the raise is continuable,
     so RTSignal's unhandled-exception filter continues it, RaiseException
     returns, and `Raise` invokes the backstop at the RAISE with the stack
     intact and nothing run, as RTExFrame does.  The stack dump
     (`@M3stackdump`) is the `walker/` RtlVirtualUnwind walker AMD64_NT
     already had.  Imports: KERNEL32 and VCRUNTIME140
     (`__C_specific_handler`), no VCRUNTIME140_1 or C++ library.
   - *Fixes MSIRToC needed beyond ex_seh*: a formal named `errno`
     (OSErrorWin32.Raise0's) became a function pointer, Microsoft's
     `<stddef.h>` (included for `offsetof`) defining `errno` as
     `(*_errno())`, so `VarName` renames `errno` and `NULL`, and
     `restrict`, a keyword in C but not C++ (Juno-2's Editor.m3); records
     passed to C by value need the type table, now built for every unit
     under ex_seh (MSIREmit; p411 and eight more were refused without it);
     and a barrier-only GcLoad named a folded field address as a value
     never made (m3browser; strict MSIRToC under any model).
   - *CI*: msir.yml's advisory `AMD64_NT-seh` job (amd64_nt.yml with
     `seh: true`: `M3_EX_SEH=1` from the bootstrap on, the model-mix check
     skipped), against `known-failures/AMD64_NT-seh`.

   Verified (2026-12-24, the Windows VM, MSVC 19.44, x64):
   - *Build*: from #1772's AMD64_NT install, `M3_EX_SEH=1 concierge
     upgrade --backend c` (both passes), the ex_seh cm3 rebuilding the
     front end from realclean, tcp.  m3core, libm3 and cm3 import
     `__C_specific_handler` from VCRUNTIME140 and nothing from
     VCRUNTIME140_1 (ex_stack's m3core imports `__CxxFrameHandler4`).
   - *m3tests: 616/616*, p452, p495, r014 and r015 passing (they are
     AMD64_NT-c's known failures, #1637); every unit through MSIRToC.
   - *The EH test* (msir/test/ex_frame) passes, built plain and at /O2
     (per-file compiles; see the bulk-compile note below), with no
     `volatile` anywhere.
   - *The standard packages* (CI's AMD64_NT set, `concierge buildship
     --backend c all -caltech-other -caltech-parser -m3-scheme`) all
     build under ex_seh, every unit through MSIRToC, except
     llvm22bindings, which needs an LLVM the VM does not have (not
     ex_seh's).
   - *Interoperation and faults* (14 checks, all pass): a C `__except`
     claiming a Modula-3 raise, a Modula-3 FINALLY between them running; a
     C `__except` declining it for a Modula-3 handler beyond; a C
     `__finally` between a raise and its handler running; an access
     violation, a C integer divide by zero and a NIL dereference taken as
     `RuntimeError.E` with the right `RuntimeError.T`, by ELSE, and past an
     `EXCEPT E` and through a FINALLY to `RuntimeError.E`; FINALLY code
     RETURNing or EXITing during an exception (the exception discarded),
     on the normal path, and not leaving (re-raised, faults too).  A C++
     frame compiled `/EHsc` between a raise and its handler: the handler
     gets it, the C++ destructor does not run and `catch (...)` does not
     take it (O22's prediction).
   - *Unhandled*: reported at the RAISE ("Unhandled exception: Main.F",
     its file and line) with the FINALLY it would have passed not run;
     an unhandled access violation reported by RTSignal as before.
     Under cdb, `sxe e04d3300` breaks at the raise with its stack
     (`RaiseException`, `RTException__Raise`, `RTHooks__Raise`, the
     raiser), and an unhandled raise is a second-chance break at the
     same place (the unhandled-exception filter is not called under a
     debugger).
   - *Costs* (ns, /O2, one pinned CPU; ex_frame and ex_stack are master's
     cm3 and M3C on the same VM):

     | | ex_seh | ex_frame | ex_stack |
     |---|---|---|---|
     | Loop of calls, no TRY | 0.8 | 1.1 | 1.6 |
     | TRY EXCEPT entry (the same loop) | 2.7 | 18.1 | 1.6 |
     | TRY FINALLY entry | 2.5 | 13.8 | 1.4 |
     | Call of a procedure with a RAISES check | 0.6 | 1.6 | 1.7 |
     | Raise, caught one frame up | 1,718 | 1,406 | 4,375 |
     | Raise through ten FINALLYs | 3,437 | 2,812 | 46,560 |

     ex_seh's TRY entry costs nothing at run time; the 2 ns is MSVC not
     inlining a call inside a `__try` (the callee was inlined without
     it).  A raise costs a little more than ex_frame's (two filter calls
     and an activation copy per handler frame), ten FINALLYs a little
     more again, and both are far below ex_stack's.  (M3C's real ex_frame
     through ten FINALLYs, 2,812, is far cheaper than O22's emulation of
     it, 13,678; the difference is unexamined.)
   - *ARM64_NT* is configured (`M3_EX_SEH`) but not built or run; nothing in RTExSeh or
     MSIRToC's lowering is x64-specific (no `DISPATCHER_CONTEXT`, no
     `ControlPcIsUnwound`: C SEH and `__C_specific_handler` do that work).
   - *The default build is unchanged* (ARM64_DARWIN, the new cm3 against
     5d780b7dc8's, the same install and sources): C and MSIRObj output of
     m3core, libm3 and m3front byte-identical (305, 417 and 843 generated
     files in C; 489, 588 and 1,145 in MSIRObj; objects' code identical);
     m3tests C 612/616 (p452, p495, r014, r015) and MSIRObj 615/616
     (p495); the LLVM link test 181/181.  Strict MSIRToC under ex_frame
     (magpie, as `msirc-exframe`): AMD64_LINUX and I386_LINUX 616/616
     each, 1,585 and 1,591 units lowered, none fallen back; the EH test
     passes.
   - *msir CI* (run 51510582490, at ef8f4a13a5, dispatched by hand): the
     advisory `AMD64_NT-seh` job green (m3tests 616, none failing, against
     an empty `AMD64_NT-seh`), and the other 20 jobs green (AMD64_NT,
     ARM64_NT, I386_NT, MinGW, Darwin, Linux, MSIRToC's `ex_frame` jobs,
     three MSIRObj ladders) but ARM64_DARWIN's MSIRObj ladder, which had
     no runner and was cancelled.  An earlier run found what the VM's newer cm3
     had hidden: CI's bootstrap cm3 defines no `M3_EH_MODEL`, and Quake's
     `and` does not short-circuit (NT.common now tests in two steps).
   - *A note on NT.common's bulk C compile* (all models, not ex_seh's):
     the one `cl` call takes the optimisation flag of the last file
     compiled, so a program's units built with `-O` were compiled
     without it (the generated main program is compiled last, not
     optimised).  The costs above set `M3_COMPILE_C_BULK = FALSE`.

   *Choices made (for Tony):*
   - *Names*: `M3_EX_SEH` (config or environment, as `M3_EX_FRAME` is on
     the Linux configs), the model "ex_seh", `Target.Has_SEH`, m3core's
     `ex_seh/RTExSeh` and `WIN32/RTWinExc` (the code, 16_E04D3300, once).
   - *A continuable raise*, not O22's `EXCEPTION_NONCONTINUABLE`: an
     exception nothing takes comes back from RaiseException (RTSignal's
     unhandled-exception filter continues Modula-3's code), and the
     backstop runs at the RAISE with the stack intact, as under ex_frame.
     A foreign filter that continued it would do the same.
   - *The RAISES check is a handler at the procedure's boundary*, not a
     negative filter: the error is reported only if the exception leaves
     the procedure, after its FINALLYs, and a FINALLY that returns, exits
     or raises replaces it, RTExFrame's semantics.  Its cost is the
     `__try` around the body (inlining inside it, above).
   - *FINALLY code that leaves it stays a `__finally`*, its RETURN or
     EXIT a `return` or `goto` out (MSVC warns C4532): undefined during
     an unwind by Microsoft's documentation, but MSVC ends the unwind and
     continues at the target, and O22 found that in every configuration
     and under stress.  It conforms (r014), where the handler lowering
     O22 proposed ran the FINALLY for an exception nothing handled and
     hid it (r014 failed with it, the first run).  The handler lowering
     remains for FINALLY code that reads the activation.  If Tony wants
     only documented behaviour, the handler lowering is a one-line change
     in `IsCorner`, at r014's price.
   - *Hardware faults are taken lazily*, by clauses naming
     `RuntimeError.E` and by ELSE (and by a FINALLY lowered as a handler);
     never stack overflow, breakpoints or foreign codes.
   - *Units are `.c`, compiled as C11*; `/std:c11` implies MSVC's
     conforming preprocessor, which the bulk compile applies to a
     package's hand-written C too (m3core's included, without trouble).
   - *The type table is built for every unit under ex_seh* (MSIREmit),
     as `@M3msirc` builds it, for records passed to C by value.
   - *`errno` and `NULL` are renamed in all MSIRToC output*, not only
     on Windows: it changes only units with such a name.
   - *Still C++ in the program*: M3C's `_m3main.cpp` (7a's last choice),
     compiled without exception handling.

   *What remains of 7o*: (ARM64_NT built and tested: done 2026-12-29 on
   branch `msirc-c2702`, msir CI's ARM64_NT-seh passing m3tests, C2702
   fixed by outlining, 7c notes); the RAISES `__try`'s
   effect on inlining, if it matters, by a RAISES check only where the
   front end cannot prove the clause; and the C4532 warnings, which
   MSIRToC could silence with a `#pragma` around the unit.

7d. *Plain C for `ex_frame` MSIRToC* (the step 7 plan's step 7d and
   decisions 7 and 8; no default changes).  *Done (2026-12-26, branch
   `msirc-7d`; on msir):*
   - *Selection: from the model, not a new variable.*  A build is plain
     C when the back end is C, the model `ex_frame` (no stack walker, no
     SEH), and MSIRToC strict: `M3_MSIRC` (7i) or `@M3msircstrict`.  Then
     every unit is MSIRToC's, which is C, and only then: `@M3msirc` may
     fall back to M3C, whose output is C++ only (`m3_loophole`'s
     template, M3CLines2's `extern "C"`).  `SetupEHModel` decides it and
     defines `M3_PLAIN_C` for quake, `"TRUE"` or `""`; cm3cfg.common's
     `PlainC()` reads it.  A cm3 from before 7d does not define it, so
     the configurations compile and link as before with it (concierge's
     first pass), with no new user variable to keep in step with the
     compiler.
   - *Names.*  Under plain C each unit's C is `<unit>.c` (M3C's names,
     `.cpp`, otherwise), as ex_seh's already are; a unit `@M3nomsirc`
     sends to M3C stays `.cpp` (`M3Backend.NoMSIRC`, the list matching
     out of `MSIRToCFor`, asked before the front end; a module whose name
     is not its file's is renamed after it).  The generated main program
     is `_m3main.c`: its C is MxGen's text, not M3C's, and has always
     been valid C as well as C++ (its `extern "C"` under `__cplusplus`),
     so plain C needs no MSIRToC main program.  ex_seh's `_m3main` stays
     `.cpp` (7o; it could be `.c` the same way).
   - *The configurations.*  `SYSTEM_CC_PLAIN` is the C compiler, and
     `SYSTEM_LD_PLAIN` (Unix.common's `PlainLD`, Darwin.common's
     `DarwinLD`) the C driver, used under `PlainC()` by `compile_c`,
     `m3_link` and `make_lib`: Darwin's is `cc` with SYSTEM_CC's flags
     but `-x c++` (derived after the compiler probes, so `-funwind-tables`
     and the warnings are kept); Linux's links with SYSTEM_CC_PLAIN, or
     SYSTEM_CC where that is already gcc (AMD64_LINUX, ARM64_LINUX,
     S390X_LINUX), not `SYSTEM_CXXXC`; I386_LINUX's is `gcc -m32 -msse2
     -mfpmath=sse` (concierge's cross include path added to it too);
     AMD64_FREEBSD's `cc -fPIC` (clang); MinGW's `x86_64-w64-mingw32-gcc`
     without `-xc++`.  ARM64_LINUX gains `M3_EX_FRAME` (config or
     environment), as the other Linux configurations have it.  m3core's
     hand-written C needed no change: all of it compiles as C under
     Darwin's `-Wall -Werror`, and on the Linux targets.
   - *Mixed builds* (`@M3nomsirc[=UNITS]` under plain C): M3C's units are
     `.cpp`, which `cc`/`gcc` compile as C++ by the suffix, and the
     program links with the C driver: M3C's `ex_frame` C++ refers to no
     C++ runtime symbol (no `__cxa_*`, no personality; m3core's objects
     need only `_Unwind_Backtrace` and friends from libgcc/libSystem).
   - *Stale files.*  The naming follows the model, not the source, so a
     build switched between plain C and M3C does not recompile up-to-date
     units, and leaves the other suffix's file (`-keep`); M3C's and
     MSIRToC's `ex_frame` objects link together, so that is harmless, as
     switching the back end always was.
   - *Bootstraps.*  `make-bootstrap` writes `project(cm3 LANGUAGES C)`
     when it copies no `.cpp` (MSIRToC's units, `_m3main.c`, m3core's
     `ex_frame` runtime), else `C CXX` as before; m3core's CMakeLists
     knows an `ex_frame` m3core (no `RTExStackCpp.cpp`: no libunwind on
     AMD64_LINUX, `RTStackC.c` not forced to C++) and links libm when
     CMake has no C++ (gcc, unlike g++, does not bring it in).
   - *MSIRToC*: a load or store of an empty record copied zero bytes from
     a variable never written, which clang rejects in C under -Werror
     (`-Wuninitialized-const-pointer`; arithmetic); now it names its
     operands and copies nothing.
   - *msir CI*: `msirc-exframe` (AMD64_LINUX, I386_LINUX) builds its
     install with `-DM3_MSIRC`, so plain C, and fails if cm3, the
     install's other programs and libraries, or the EH test's program
     link a C++ runtime (plan 4.5's third check; `ldd`/`otool -L`).

   Verified (2026-12-26):
   - *ARM64_DARWIN* (inst-land's install, `concierge full-upgrade
     -DM3_MSIRC` under `M3_EX_FRAME`, the packages arm64_darwin.yml
     builds): every unit `.c`, compiled by `cc` without `-x c++`, linked
     by `cc`; the install's 153 rebuilt Mach-O files (cm3 among them)
     load no libc++ (otool -L: libSystem and their own libraries); m3tests
     with every cm3 run plain C: none failing (619 tests), 984 test
     units lowered, none fallen back.  m3core plain C under `-Wall
     -Werror`: 288 generated files and all the hand-written C, no
     warning.  A program with `@M3nomsirc=Main.m3` (M3C's `Main.m3.cpp`
     beside `_m3main.c`) links with `cc`, runs, and loads no libc++.
     `make-bootstrap -DM3_MSIRC`: `project(cm3 LANGUAGES C)`, 1,401 `.c`
     files (1,345 MSIRToC's, the rest hand-written C and the two
     `_m3main.c`), no `.cpp`; CMake builds it with no C++ compiler, and
     its cm3 runs and loads only libSystem.
   - *AMD64_DARWIN* (cross from ARM64_DARWIN, run under Rosetta): m3core
     and libm3 plain C with `cc -arch x86_64`; the EH test at -O passes;
     its program and the two dylibs load no libc++.
   - *AMD64_LINUX and I386_LINUX* (magpie, CI's images, as the
     `msirc-exframe` job): the install plain C, cm3 and the install's 11
     ELF files with no libstdc++ (ldd), the EH test passes three ways,
     m3tests none failing (619 tests) on each, 1,566 and 1,543 units
     lowered, none fallen back.  AMD64_LINUX's `make-bootstrap
     -DM3_MSIRC`: LANGUAGES C, 1,401 `.c`, built by CMake with no C++
     compiler; its cm3 runs, no libstdc++.
   - *ARM64_LINUX* (ermine, native, gcc 11; d5.12.4's bootstrap; new
     `M3_EX_FRAME`): the same job's script: plain C, the EH test passes,
     m3tests none failing (619 tests), 1,541 units lowered, none fallen
     back; cm3 and the install's 12 ELF files with no libstdc++.
   - *S390X_LINUX* (magpie, `cm3-s390x-cross`, as 7i): plain C by its
     configuration's `M3_MSIRC` alone (m3core, libm3, tcp: 716 `.c`
     compiles by s390x-linux-gnu-gcc, none of `.cpp`, 664 units lowered);
     m3tests under qemu 612/619, the seven qemu-only failures of
     `S390X_LINUX-msirc-qemu`; d5.12.3's cm3 with the configuration still
     writes M3C's 288 `.cpp`.  `make-bootstrap --target S390X_LINUX`:
     LANGUAGES C, no `.cpp`, cross-built with no C++ compiler; its cm3
     needs only libm, libgcc_s and libc, and runs under qemu.
   - *AMD64_FREEBSD and AMD64_MINGW* become plain C by 7i's `M3_MSIRC`
     with no further choice; their configurations' plain C compiler and
     driver are checked only by msir CI's jobs (below).
   - *The default build is unchanged* (ARM64_DARWIN, the new cm3 against
     c8f1fdd9ff's, the same install and sources): C and MSIRObj output
     of m3core, libm3 and m3front byte-identical (288, 294 and 597
     files each); the compile and archive commands identical (369, 329
     and 609 in C; 369, 329 and 606 in MSIRObj), and a program's link
     commands too; m3tests C 616/620 (p452, p495, r014, r015) and
     MSIRObj 619/620 (p495), as before; the LLVM link test passes.

   *Choices made (for Tony):*
   - *No new variable*: plain C follows from C, `ex_frame` and strict
     MSIRToC.  A configuration cannot ask for M3C's C++ compiled as C
     (it is not C), nor for MSIRToC's C compiled as C++ under strict
     `ex_frame` (no reason left to).
   - *`_m3main.c` from MxGen*, not from MSIRToC: the main program's C was
     already plain C, so it needs no C++ compile and no M3CG.
   - *`@M3nomsirc` under plain C* keeps M3C's units `.cpp`, compiled as
     C++ by the suffix and linked by the C driver: fine while M3C's
     `ex_frame` C++ needs no C++ runtime, which nothing checks but the
     link itself.
   - *ARM64_LINUX's `M3_EX_FRAME`*, so that it can be tested as the other
     Linux targets are (its default stays `ex_stack`).
   - *m3core's CMakeLists links libm* only when CMake has no C++, so the
     C++ bootstraps link as before.

   *What remains of 7d*: AMD64_FREEBSD and AMD64_MINGW plain C seen only
   in CI; ex_seh's `_m3main.c`; MSIRToC's output need no longer stay
   valid C++ once nothing compiles it as C++ (plan decision 7).

7b. *MSIRToC on 32-bit targets, strictly* (the step 7 plan's step 7b; no
   default changes).  *Done (2026-12-26, branch `msirc-7b`; on msir):*
   - *Nothing left to remove.*  The plan's 7b ("remove the refusal and
     `IntC`") was written before 6a landed: `Lowerable` has taken 32-bit
     targets since 6a (`IntC`/`WordC` from `Target`, `CAlign`, counts,
     bounds and literals at INTEGER's width), with `@M3msirc`.  7b checks
     that what 7a (strict) and 7d (plain C) added on top holds there:
     `M3_EX_FRAME` with `-DM3_MSIRC` (or `@M3msircstrict`), every unit
     lowered or the build fails, the C compiled as C.
   - *The audit, again, for 32-bit word assumptions* (MSIRToC, its helper
     lines, `CTarget.AtomicsHelper`, MSIRRuntime's expansions): none
     found that 6a had not fixed.  INTEGER, words, sizes and offsets come
     from `Target` (`Setup`, `FKSize`, `LeafSize`, `CAlign`); LONGINT is
     INT64 and LONGREAL `double` everywhere.  64-bit division, shifts,
     multiplication and float conversions on a 32-bit target are C's on
     INT64/UINT64 (`m3_div_INT64` etc.), so the C compiler's helpers
     (libgcc's `__divdi3`, MSVC's `_alldiv`), as 6a chose; MSIRRuntime
     expands the overflow checks into compares MSIRToC writes as for any
     op.  Atomics are M3C's `CTarget.AtomicsHelper`, which already has the
     32-bit branches: gcc's `__atomic` builtins, inline on
     i686 (nothing links libatomic), and under MSVC x86 the 8-byte
     read-modify-writes as `_InterlockedCompareExchange64` loops and the
     8-byte load through SSE2.  `<*WINAPI*>` is `__stdcall` (`CallConv`).
     `gcc -m32 -std=c11 -Wall -Wextra` over MSIRToC's C of m3core, libm3
     and m3front (1,181 files) gives no warning but four `-Wtype-limits`
     in libm3 (FileRd/FileWr `Seek`, `Length`): a range check of a LONGINT
     to [0..LAST (INTEGER)] compared unsigned, whose `< 0` half can never
     hold; correct (the upper half catches a negative value) and only
     redundant.  MSIRToC is unchanged by 7b.
   - *msir CI*: `I386_NT-msirc`, advisory as I386_NT is (#1287):
     i386_nt.yml's new input `msirc` sets `M3_EX_FRAME`, builds
     `full-upgrade -DM3_MSIRC` (C back end only) and runs m3tests with
     `-DM3TESTS_OPT=-DM3_MSIRC`, so every test unit through MSIRToC too,
     against `known-failures/I386_NT-msirc-exframe` (empty).  I386_LINUX
     already had its `msirc-exframe` leg (6a; plain C since 7d).

   Verified (2026-12-26, msir ed0665d4a4's sources):
   - *I386_LINUX* (magpie, `cm3-ci-i386`, the d5.12.3 bootstrap,
     `ci-msirc-exframe.sh` as the CI job runs it): the install plain C
     (`gcc -m32 -msse2 -mfpmath=sse`, no `g++` in the upgrade); m3core's
     290 C files with `@M3nomsirc` identical to M3C's; the EH test passes
     through M3C, strict and strict all-volatile; m3tests strict 621/621,
     1,552 units lowered, none fallen back; cm3, the install's 12 ELF
     files and the EH test's program link no libstdc++ (cm3: libm,
     libgcc_s, libc).  Through M3C (`ex_frame`, the same install) m3tests
     also 621/621: p495, r014 and r015, known for the `ex_stack` C job
     (#1637), pass under `ex_frame` either way.
   - *I386_NT* (the Windows VM, MSVC 2022 x86, the d5.12.3 install,
     `M3_EX_FRAME=1 concierge upgrade --backend c -DM3_MSIRC`, tcp): the
     install plain C, by 7d's naming alone: m3core's 290 and libm3's 293
     units are `.c` (none `.cpp`), which `cl` compiles as C by the suffix
     (no `-TP`); 620 units lowered, none fallen
     back; cm3.exe imports VCRUNTIME140 and the UCRT, no MSVCP140 (no C++
     library).  The EH test passes through M3C, strict and strict
     all-volatile at -O.  m3tests with `@M3msircstrict` on every test
     621/621, 987 test units lowered, none fallen back; I386_NT-c's four
     known failures (p452, p495, r014, r015, #1637) pass.
     Through M3C (`ex_frame`, the same install) m3tests also 621/621.
     CI's packages (`concierge -k buildship all -caltech-other
     -caltech-parser -m3-scheme -DM3_MSIRC`): 170 packages built strict,
     the only failure llvm22bindings, for want of `llvm-config` on the VM
     (CI's full-upgrade does not build it).  m3tests as
     CI runs them (`m3tests-shard.py -DM3TESTS_OPT=-DM3_MSIRC`) 621/621.
   - *msir CI* (run 51938670144 on `msirc-7b`): the new `I386_NT-msirc`
     leg green, MSVC 14.52 x86 (full-upgrade of CI's packages with
     `-DM3_MSIRC`, "every test is compiled with -DM3_MSIRC": 621 tests,
     none failing); `I386_LINUX ex_frame (MSIRToC)`
     green as before (m3tests strict, none failing); every other job
     green, AMD64_DARWIN's two (untouched by 7b) still running when this
     was written.
   - *64-bit targets and default builds*: unchanged by construction, since
     7b changes no source the compiler or runtime is built from (only
     i386_nt.yml, msir.yml and a known-failures list), so no Mac rebuild
     was made.

   *Choices made (for Tony):*
   - *No code change*: 6a's choices stand (C's own 64-bit arithmetic,
     C's exact alignment for 8-byte scalars, INTEGER's width for checks).
   - *The I386_NT CI leg as an input of i386_nt.yml*, as AMD64_NT's
     `seh`, with m3tests' `M3TESTS_OPT` carrying `-DM3_MSIRC` to every
     test rather than a `cm3` wrapper.

   *What remains* (7c's, on I386_NT): plain C there already, by 7d's
   naming (`.c`), compiled in `cl`'s default C dialect with `-EHs` still
   passed (harmless in C); 7c's `/std:c11` (so `M3_STATIC_ASSERT` uses
   `_Static_assert`, not its typedef fallback), dropping `-EHs` for plain
   C, and AMD64_NT/ARM64_NT.  The redundant unsigned `< 0` half of a range
   check could be dropped in MSIRToC.

7c. *Windows compiles MSIRToC's output as C11* (the step 7 plan's step
   7c; no default changes).  *Done (2026-12-27, branch `msirc-7c`; on
   msir):*
   - *Already done before 7c*: the `.c` naming (7o for ex_seh's units,
     7d for plain C's units and `_m3main`), so `cl` compiled the C as C
     by the suffix; `-std:c11` without `-EHs` under ex_seh (7o);
     MinGW's plain C with `gcc`, not `g++ -xc++` (7d); MSVC's C for
     atomics (`CTarget.AtomicsHelper`'s `_Interlocked` branch) and for
     `setjmp`, which 7b and 7o ran.  NT.common links with `link` and
     names only the C runtime (`msvcrt`/`vcruntime`/`ucrt`, or the
     static ones), so no C++ library was ever linked by name.
   - *`-std:c11`, not `-EHs`, for plain C too* (NT.common): I386_NT
     under ex_frame with MSIRToC strictly compiled its C in `cl`'s
     default dialect with `-EHs`.  Keyed on `PlainC()` (cm3's
     `M3_PLAIN_C`, 7d) beside 7o's `M3_EH_MODEL`, so a cm3 from before
     7d, and every default build, gets `-EHs` as before.  A `.cpp` in
     such a build (a unit `@M3nomsirc` sends to M3C) is still C++ by its
     name: `cl` ignores `-std:c11` there, silently (checked), and M3C's
     ex_frame C++ throws nothing.
   - *ex_seh's `_m3main` is `.c`* (Builder, `cMain`), as plain C's is,
     so nothing in an ex_seh program is C++ and an ex_seh bootstrap is
     C only.  Its C is MxGen's, valid C (7d).
   - *A C-only bootstrap compiles as C11 under MSVC* (bootstrap.cmake:
     `/std:c11` when CXX is not enabled, MSVC 16.8 or later); one with
     C++ compiles its C as before.
   - *NT.common's GNU driver* (`C_COMPILER`/`LINKER` "GNU", which no
     configuration selects) is `gcc` under plain C, `g++` otherwise.
   - *CI*: `scripts/ci/windows-plain-c.py` builds a small program
     (RAISE, TRY EXCEPT, TRY FINALLY) and checks that its C files are
     all `.c`, that `cl` has `-std:c11` and none of `-EHs`/`-EHsc`/`-TP`
     (MinGW: `gcc`, not `g++`, no `-xc++`), that it runs, and that
     neither it nor any `.exe`/`.dll` of the installation imports the
     C++ runtime (MSVCP, CONCRT, `__CxxFrameHandler*`,
     `_CxxThrowException`; MinGW: libstdc++, `__cxa_*`,
     `__gxx_personality_*`).  Run by I386_NT-msirc, AMD64_NT-seh,
     AMD64_MINGW (MSIRToC by its configuration on msir) and a new
     advisory ARM64_NT-seh leg (arm64_nt.yml's `seh` input, as
     amd64_nt.yml's; `known-failures/ARM64_NT-seh` empty).

   Verified (2026-12-27, the Windows VM, MSVC 14.44, and msir CI):
   - *I386_NT* (ex_frame, `-DM3_MSIRC`, from the d5.12.3 install):
     upgrade and tcp; m3core 290 and libm3 293 units `.c`, none `.cpp`;
     `cl ... -Oy- -std:c11 -wd4717 -MD` (no `-EHs`); 620 units lowered,
     none fallen back; no cl warning; the EH test (strict, -O) passes;
     windows-plain-c.py passes (11 images); cm3.exe imports VCRUNTIME140
     and the UCRT only.  m3tests (shard, `-DM3TESTS_OPT=-DM3_MSIRC`)
     630, one failing: p466 hung (below).  `make-bootstrap -DM3_MSIRC`:
     `project(cm3 LANGUAGES C)`, 1,396 `.c`, no `.cpp`; CMake builds it
     with `cl /std:c11 /TC` (13 compiler runs, no exception handling in
     the `.vcxproj`), and the bootstrap's cm3 runs, importing no C++
     runtime.
   - *AMD64_NT* (ex_seh, `M3_EX_SEH=1`, from #1772's ex_stack install,
     three passes): m3core 287 and libm3 293 units `.c`; `-std:c11`, no
     `-EHs`; 617 lowered, none fallen back; the program's `_m3main` now
     `.c`; EH test passes; m3tests 630/630.  windows-plain-c.py fails on
     the VM only for the copied install's old ex_stack programs and DLLs
     (`__CxxFrameHandler4`), which the upgrade does not rebuild: the
     check catches C++ where it is.  `make-bootstrap`: C only (1,393
     `.c`, `_m3main.c` included), built with `/std:c11`, its cm3 runs.
   - *AMD64_MINGW* (MSYS2 gcc, `M3_MSIRC` by its configuration, from a
     master install): upgrade and tcp; m3core 633 and libm3 606 `gcc -c`
     runs, no `g++`, no `-xc++`; windows-plain-c.py passes; cm3.exe
     imports msvcrt and system DLLs only; m3tests 630/630.
   - *Default builds unchanged*: on I386_NT (from d5.12.3) and AMD64_NT
     (from #1772), each upgraded with this branch and then with msir
     63682c9764, m3core, libm3 and a program built with `-keep
     -commands`: the generated C byte-identical (586 files each, `.cpp`),
     the commands identical (`-EHs`, no `-std:c11`) but for quake's
     temporary file names and the order of the two bulk `cl` groups.
   - *msir CI* (run 52109785933 on `msirc-7c` 2a4d479b3a): I386_NT-msirc,
     AMD64_NT-seh and AMD64_MINGW pass the new check (146, 146 and 55
     images, none importing the C++ runtime) and m3tests (630, none
     failing); ARM64_NT-seh fails (below); every other job as on msir.
   - *ARM64_NT* (CI only, ex_seh's first run): the upgrade's first pass
     (the d5.12.3 cm3, ex_frame) and the second pass's m3core (ex_seh,
     ARM64 MSVC's C11, atomics included) build; libm3 stops at
     ProcessWin32.m3 208 and 211, `error C2702: __except may not appear
     in termination block`: a TRY EXCEPT inside a FINALLY becomes
     `__try`/`__except` inside a `__finally`, which x64's `cl` accepts
     and ARM64's does not.  A 7o matter (MSIRToC's SEH lowering).
   - *p466 hangs on I386_NT* (#1840's test, the first m3tests run on the
     VM to have it): a deadlock in ThreadWin32's lazy initialisation,
     seen with `cdb -pv` on the hung program: the main thread, in
     UnlockHeap's `Broadcast (HeapWaitCondition)`, holds `initLock`
     (InitCondition) and waits for the heap lock (RegisterFinalCleanup,
     LockHeap); the WeakCleaner thread, in WaitHeap, holds the heap lock
     and waits for `initLock` (`LOCK HeapWaitMutex`, InitMutex).  A lock
     order inversion in m3core's Win32 threads, not in the C (CI's
     I386_NT-msirc passed p466).  Its rate, 60 runs of each
     program with a 30-second limit: I386_NT plain C with 7c's flags 5
     hangs in 120, with the flags before 7c (`-EHs`, m3core and libm3
     rebuilt with msir's NT.common) 3 in 60, so not the C dialect;
     I386_NT's default (M3C, ex_stack) 0 in 60, AMD64_NT ex_seh 0 in 60:
     the race's window, not the order, differs.

   *Choices made (for Tony):*
   - *Plain C's `-std:c11` from `PlainC()`*, not a new variable, as 7d
     chose for the compiler and driver.
   - *ex_seh's `_m3main` `.c`*, which 7o left `.cpp`.
   - *MinGW keeps gcc's default dialect* (gnu17, a superset of C11), as
     the Linux plain C configurations do; `-std=c11` would refuse GNU
     extensions m3core's C may use, for nothing MSIRToC needs.
   - *ARM64_NT-seh kept in msir CI, advisory and failing*, so that a fix
     for C2702 is seen at once.
   - *No AMD64_NT or ARM64_NT ex_frame option*: decision 13 makes their
     C model SEH; their configurations offer only ex_seh and ex_stack.

   *What remains*: C2702 on ARM64, then ARM64_NT-seh's m3tests (both
   done 2026-12-29 on branch `msirc-c2702`, below);
   ThreadWin32's lock order, a master bug, now #1854 (HeapWaitMutex and
   HeapWaitCondition get static critical sections; p466 on I386_NT hung
   8 times in 750 runs before, none in 750 after); the redundant `< 0`
   range check half (7b).

   *Decision (Tony, 2026-12-29): C2702 is fixed by outlining.*  Where a
   FINALLY clause contains a TRY EXCEPT, so
   that MSIRToC would put an `__except` inside a `__finally`, the
   FINALLY code is moved into a function of its own, called from the
   `__finally` block, so that no `__except` is lexically inside a
   termination block.  FINALLY keeps its meaning exactly: lowering that
   FINALLY as a handler instead would bring back #1637's deviation
   (r014), and is rejected.  The outlined function reaches the
   enclosing procedure's locals as other lifted code does (MSIR's
   lambda-lifting: a shim and an environment).  Only ARM64's `cl`
   refuses the nesting (x64's accepts it), but the outlining is done on
   every SEH target, for one lowering (Tony, 2026-12-29).

   *Done (2026-12-29, branch `msirc-c2702`; on msir):*
   - *Where: an MSIR-to-MSIR pass, `msir/MSIROutline`, that MSIRToC runs
     under ex_seh.*  `MSIRToC.Lower`, after `MSIRRuntime.Expand` and before
     anything is planned or laid out, calls `OutlineSEH`: in each
     procedure, the outermost FinallyCode scope that is a `__finally` (its
     owner not lowered as a handler, `IsCorner`) and holds an `__except`
     (an Except scope, or a FINALLY lowered as a handler) is given to
     `MSIROutline.Finally`, until none is left; the procedures it makes are
     visited in turn, so FINALLY code nested in moved FINALLY code is
     outlined again (p474's `Nested` makes `Main__Nested__finally2__finally1`).
     The transformation knows nothing of C or of a target, and MSIRToC's SEH
     lowering is unchanged: the `__finally` now holds a call and the
     continuation.  Not in the front end: m3front would have to compile
     the FINALLY clause as a nested procedure (master's `viaProc`, which
     takes only FINALLY clauses that do not RETURN or EXIT) and carry
     RETURN and EXIT out of it through Marker, front-end machinery for one
     back end's need; in MSIR every use of the procedure's state is an SSA
     value, so the lifting is mechanical.
   - *Lambda-lifted as D15 lifts a nested procedure.*  Every value of the
     procedure's that the FINALLY code uses is a parameter of the new
     procedure, by value: a variable is an alloca, so its address is
     passed and the FINALLY code reads and writes the procedure's
     variable itself (captures by pointer); a formal, a handler's
     argument or another SSA value is passed by value.  An alloca only the
     FINALLY code uses (its own variables and temporaries, which the
     builder hoists to the entry) moves into the new procedure.  No
     closure or shim is needed: the call is direct.  The new procedure is
     internal, named `<procedure>__finally<n>`, with the FINALLY's source
     line, and is in the unit's procedure table (stack dumps name it).
   - *How its exits are carried back.*  Each way out of the FINALLY code is
     a code the new procedure returns (`INT32`), and the caller's
     FinallyCode scope continues it: 0, the end of the FINALLY code,
     `end_finally` as before; a RETURN stores its value in a slot of the
     caller's (an alloca whose address is passed) and the caller returns it
     with `ret_through_envelope`; an EXIT, or any `unwind_to` out of the
     FINALLY code, stores the branch's arguments, if any, in slots and the
     caller unwinds to the target.  Inside the new procedure an exit
     returns with `ret_through_envelope` when it leaves scopes of its own,
     so their FINALLY code runs first.  An exception leaves the new
     procedure as it left the FINALLY code.  With one exit the procedure
     returns nothing; with none, the call is followed by `unreachable`.
     So a RETURN or EXIT out of the FINALLY code while an exception is in
     flight is still a `return` or `goto` out of the caller's `__finally`
     (C4532), as 7o chose.
   - *MSIR primitives for passes* (MSIR.i3's rewriting section):
     `ValueBlock`, `InsnUseCount`/`InsnUse`/`InsnSetUse`,
     `ProcRemoveBlock`, `ProcMoveScope`, `ScopeSetParent`,
     `ProcInheritNames` (the new procedure's fresh names continue the old
     one's, since MSIRToC keys values by name).
   - *`@M3msircoutlinefinally`* (`MSIRToC.outlineFinally`) outlines the same FINALLY
     code on every target, so that the pass is tested by m3tests under
     ex_frame on any host.
   - *Test: m3tests p474*: FINALLY code holding a TRY EXCEPT on the normal
     path and for an exception; an exception raised and handled inside
     it, one propagating out of it, one replacing the exception that
     entered it; RETURN out of it from its own code, from a handler and from
     the protected part of its TRY EXCEPT, of an INTEGER, a record and a
     new reference, with and without an exception in flight; EXIT out of it
     from its code (discarding an exception, through an enclosing TRY
     EXCEPT) and from a handler; nested FINALLYs; FINALLY code in a
     handler reading the handler's argument; a variable declared in it,
     initialised on each entry; up-level access to the procedure's VAR and
     VALUE formals, variables, a record and an array, and a nested
     procedure's FINALLY updating its parent's variables; FINALLY code
     holding only a FINALLY that reads the exception (lowered as a
     handler); ProcessWin32.Wait's two `TRY EXCEPT ELSE`s.

   Verified (2026-12-29):
   - *ARM64_NT, msir CI* (run 52466997581 on 5bd132c68e, ARM64_NT-seh):
     the build passes libm3 and everything else, the plain C check
     passes (146 images, no C++ runtime), m3tests 633, none failing.
   - *AMD64_NT ex_seh, the Windows VM* (MSVC 14.44, from #1772's install,
     three passes): m3core and libm3 617 units lowered, none fallen back,
     no `__except` lexically inside a `__finally` in their 580 generated
     C files (a checker; libm3's ProcessWin32 outlined), and all 580
     compile with ARM64's `cl` (the cross compiler, `-std:c11`) with no
     error or warning, where a hand-written `__except` inside a
     `__finally` gives C2702; the EH test passes; m3tests 633, p474
     failing only for its first version's compiler warnings (fixed); the
     fixed p474 run alone passes, and its C with m3core's and libm3's (582
     files, 63 calls of outlined procedures) has no `__except` inside a
     `__finally` and compiles with ARM64's `cl`, whose only warnings are
     p474's two C4532s.  msir CI's AMD64_NT-seh passes.
   - *I386_NT plain C (ex_frame, `-DM3_MSIRC`), the VM*: m3tests 633, p474
     failing only for its first version's compiler warnings (fixed;
     the fixed p474 run alone passes).
   - *Outlining forced under ex_frame* (`@M3msircoutlinefinally`, strict
     MSIRToC, magpie): AMD64_LINUX 633/634 and I386_LINUX 633/634, the
     one failure p474's first version's warnings; p474's C has 20
     outlined procedures; ARM64_DARWIN (plain C, strict MSIRToC) 634/634,
     p495, r014 and r015 passing as everywhere under ex_frame.
   - *The other targets unchanged* (no outlining off SEH without the
     flag): ARM64_DARWIN C (MSIRToM3CG and M3C) 630/634, the known p452,
     p495, r014, r015; ARM64_DARWIN MSIRObj 633/634, the known p495; the LLVM link test passes; AMD64_LINUX on
     magpie: strict MSIRToC under ex_frame 633/634 (p474's warnings), C
     (MSIRToM3CG and M3C) the known four and p474's warnings; msir CI
     (run 52466997581): every job passes (25, among them the MSIRObj
     ladders on ARM64_DARWIN, AMD64_DARWIN, AMD64_LINUX and ARM64_LINUX,
     the ex_frame MSIRToC jobs, AMD64_NT, I386_NT and I386_NT-msirc).

   *Accepted as is* (Tony, 2026-12-29): the RETURN or EXIT out of FINALLY code during an
   exception is still a `return` or `goto` out of the `__finally` (C4532,
   7o's choice), now on ARM64 too, where CI's m3tests pass with it
   (p474's `RetDiscard`, `ExitDiscard`; r014).

   *FINALLY and LOCK without setjmp* (ex_frame; 2027-01-02, branch
   `msir-finally-proc`).  Under ex_frame MSIRToM3CG and MSIRToC run
   `MSIROutline.ForFrames` after `MSIRRuntime.Expand`.  The IR keeps the
   FINALLY scopes the front end made; this is a choice of the lowering, and
   ex_stack and SEH are not changed.
   - *FINALLY.*  Its code moves into a procedure q (`Finally`, `viaEnv`) with
     one parameter, the address of a record in p that holds the values the
     code uses; p fills it on entry to the TRY.  The frame is of a new class,
     `Cleanup` (M3RT.HandlerClass, RTExFrame.ScopeKind; EF2's layout: q and
     the record's address).  For an exception the runtime calls q and goes on
     raising, so p needs no setjmp, no pad and no activation; for the other
     exits p calls q itself.  There is no closure, so nothing depends on a
     target's closure encoding (O18).  FINALLY code that can RETURN or EXIT,
     that reads the exception, or that uses a value made in the TRY's body
     keeps its setjmp: it may have to continue in p.
   - *LOCK.*  The front end marks the scope (`ScopeSetLock`).  Its frame is
     master's `Lock` (EF4), from which the runtime releases the mutex; the
     release in p stays inline for the other exits.
   - *The selector* goes too where only one exit enters the FINALLY code.
     In MSIRToC a scope without a pad makes nothing `volatile`.
   - *Upgrading.*  The runtime must know `Cleanup` before code that uses it
     runs, which concierge's order gives.  `M3RTCheck` now accepts a
     ScopeKind with more elements than the compiler's HandlerClass, so that
     an older compiler can build a newer runtime.  A compiler from before
     this change, with the stricter check, cannot build this m3core on an
     ex_frame target: start from a release bootstrap there.
   - *Test:* p525.  `@M3nomsircleanup` keeps the setjmps, to bisect.

7f. *The std packages through MSIRToC in plain C on two targets* (the
   step 7 plan's step 7f).  *Done (2026-12-29, branch `msirc-7f`; on
   msir):*
   - *What was built.*  The std set (`do-cm3-std`, concierge's `all`
     less `m3cc`: every package of `pkginfo.txt` the target is offered,
     231 on each; not offered: tcl, tapi, serial, m3gdb), package by
     package past failures, four times from msir-sync1229 `2eb2163c6d`:
     on AMD64_LINUX (magpie, msir CI's `cm3-ci-amd64` image, the d5.12.3
     bootstrap) and on ARM64_DARWIN (this Mac, from d5.12.3), each with
     the default C back end (M3C, `ex_stack`) and in plain C
     (`M3_EX_FRAME=1`, `-DM3_MSIRC`: strict MSIRToC, so a unit MSIRToC
     declined would fail the build).  Each install came from `concierge
     upgrade` in the same mode.
   - *Result: 229 of 231 build and ship in all four, the same 229.*
     The two failures are the same in all four and are the environment:
     `m3-sys/llvm/llvm22bindings` and `llvm22` want LLVM 22's
     `llvm-config` (none in the image; the Mac has LLVM 23, off the
     builds' PATH).  In plain C no unit fell back (strict), every unit
     is MSIRToC's `.c` (no `.cpp` in either tree), and the trees have the
     same unit objects as M3C's (6,844 on AMD64_LINUX, 6,836 on
     ARM64_DARWIN).  No program or library of the plain C installs
     links a C++ runtime (ARM64_DARWIN 191 Mach-O files, otool -L;
     AMD64_LINUX 191 ELF files, of which ldd shows libstdc++ for two,
     libanim3D and libobliqlib3D, only through the system's libGLU:
     neither NEEDs it), against 191 of 191 and 189 of 191 in the M3C
     installs.  The builds' only diagnostics are the front end's, the
     same in both (297 on AMD64_LINUX); the C compilers warn of nothing.
   - *Failures and fixes.*
     1. `caltech-other/voronoi` failed in plain C on ARM64_DARWIN only:
        its hand-written `output.c` defined the plot stubs `line`,
        `circle` and `range` without prototypes in C (with `...` in
        C++) and called them with arguments, which C23 and clang's
        `-Werror` (`-Wdeprecated-non-prototype`, "too many arguments")
        reject; M3C's Darwin build compiles hand-written C as C++ (`-x
        c++`), and gcc 13 accepts it.  Not MSIRToC's: the library's C
        was invalid C.  The stubs now have prototypes (valid C89 to C23
        and C++), 7ebf399afa.  It was the July MSIRObj run's one failure
        too (clang's C89 complaint, O23 item 5).
     2. *A fault in an untyped access was reported in the wrong
        procedure* (found by the programs below).  MSIRToC's helpers
        (`m3_ld_T`, `m3_st_T`, decision 2; DIV, MOD, the odd-width
        extensions) were `static inline`, which neither compiler
        honours unoptimised, so each stayed a function of its own beside
        some other procedure, and a fault in it had its pc outside the
        procedure that made it; RTProcedureSRC.FromPC (the nearest
        procedure below the pc) then named a neighbour or none.  libm3's
        hash test (a NIL reader) reported `Rd__GetSub` through M3C and,
        through MSIRToC, `Rd_I3 in Rd.i3` (gcc) or no procedure (clang):
        the fault was in `m3_ld_ADDRESS`, loading the method suite for
        `LOCK rd`.  A helper is one operation of its procedure, so they
        are now `M3_INLINE`: `static inline
        __attribute__((always_inline))` (gcc, clang), `static
        __forceinline` (MSVC); 7e225d0fa9.  The report now names
        `Rd__GetSub` on both targets, as M3C does.  Test r024 (POSIX
        only: Windows reports access violations through RTWinExc,
        unverified): a NIL method call in `Call`, after `First`, which
        also loads a method suite; before the fix the report named
        `Main__First` (ARM64_DARWIN) or nothing (AMD64_LINUX).  m3tests
        now compares a report's pc line without its addresses
        (`NormalizePCLines`); r024 says `m3_optimize (FALSE)`, as
        MSIRObj's m3tests add -O3 and LLVM inlines `Call` into the main
        body; `m3tests-shard.py` counts a test call indented in an `if`.
        *Cost:* unoptimised code grows, because the inlined helper's
        `memcpy` goes through a stack temporary at -O0 where the call was
        two or three instructions: `__text`/`.text` +12.8% for libm3 on
        ARM64_DARWIN (clang), +15% to +18% for m3core, libm3 and cm3 on
        AMD64_LINUX (gcc), debug info more.  Optimised code is unchanged
        (the helpers were inlined already).  GNU statement expressions
        instead of functions save only 1.5% (tried, not kept).  See the
        decision below.
   - *Pre-existing* (the same in both builds, not fixed): the LLVM 22
     packages (environment).  Among the programs: libm3's `sqrt` and
     `fmtlex/lex` tests and libunicode's two tests do not build (their
     m3makefiles: an error in sqrt, `undefined variable: libm3`, an
     unshipped package's `.M3EXPORTS`); `hash` dies of its NIL reader,
     `sortedtable` and `rw/autotest` of `Params.FatalError` (they want
     arguments), and sortedtableextras' `leveltest` and `randtest` run
     past the two-minute limit; obliq overflows its stack on `sum (5000,
     0)` on AMD64_LINUX in both, and on the Mac usually stops first with
     "Cannot create TCP port" in both (the sandbox).
   - *Programs* (each built from its tree with its install, run under
     both builds, outputs compared): the self-tests of arithmetic,
     bitvector, m3crypto, binIO, slisp, libm3's arith, hash, random,
     sequence, sortedtable, four pickle tests, fmt, scan, rw/autotest,
     both heapsorts and os, sortedtableextras' rbtest, leveltest and
     randtest, patternmatching's regex test, netobj's pkl and pklWide;
     `m3pp` on three sources; obliq and mscheme on fixed scripts;
     `m3totex`, `dirfp`, `cmpdir`; `m3tohtml` over libm3.  The outputs
     are the same, and so are stubgen's and the generics' generated
     sources, but for random seeds (heapsort, leveltest, randtest),
     timings (m3tohtml), the trees' paths (dirfp; same fingerprints),
     the environment (netobj's port when two builds ran at once; obliq
     on the Mac) and the fault report above, which after the fix differs
     only in the pc's offset.
   - *m3tests* (`msirc-7f`): ARM64_DARWIN plain C strict 634/634 (r024
     included), M3C 630/634 (p452, p495, r014, r015, known); MSIRObj 632/634 before r024's `m3_optimize`, failing
     p495 (known) and r024, which then passes there (the -O3 inlining
     above); AMD64_LINUX plain C strict 633/633 and M3C 629/633 (p452,
     p495, r014, r015, known).
   - *Decided (Tony, 2026-12-29): the helpers stay `M3_INLINE`.*  Reports,
     stack dumps and debuggers see the procedure that faulted; the cost is
     unoptimised `.text` 13% to 18% larger, and optimised code is
     unchanged.  Not chosen: under gcc and clang, writing an untyped access
     as a `may_alias` dereference (`*(T __attribute__((may_alias))*)p`),
     one instruction at -O0, which gives up decision 2's "one form on every
     compiler" and assumes the access is aligned; and accepting the
     misattribution.  Open: MSVC ignores `__forceinline` under `/Od`
     (`/Ob0`), so there a helper stays a call.

**Decisions (Tony, 2026-12-12):**
1. *EH on the C path: `ex_frame` only.*  MSIRToC emits plain C
   everywhere, with no C++ compiler or runtime (O22, and A4's direction
   that C returns to `ex_frame`).  Each C target moves to `ex_frame` as it
   switches to MSIRToC, by the two-phase bootstrap; until then the
   `ex_stack` targets (ARM64_DARWIN, AMD64_DARWIN, AMD64_LINUX) stay on
   M3C.  Zero-cost EH comes only from MSIRToLLVM, and #1637 (FINALLY
   treated as a handler under `ex_stack`) does not arise in MSIRToC.
   *Amended (Tony, 2026-12-24): SEH in C on AMD64_NT and ARM64_NT.*
   There MSIRToC's C model is structured exception handling in C
   (`__try`/`__except`/`__finally`, O22's "SEH in C" entry), not
   `ex_frame`: table-based, so TRY entry is free (3.3 ns against
   `ex_frame`'s 13 on x64), still no C++ compiler or runtime (only
   VCRUNTIME's `__C_specific_handler`, or our own handler), and
   conforming, since `__finally` runs for every unwind.  It is the same
   model as MSIRToLLVM's on the MSVC triple (our handler, one raise, one
   exception code), so on those targets C and LLVM units share one model
   and link together.  It is a Microsoft extension (MSVC and clang-cl),
   so MSIRToC's output there is not portable C; m3core gets an `ex_seh/`
   runtime beside `ex_frame/` and `ex_stack/`.  `ex_frame` stays the C
   model of I386_NT (32-bit SEH is frame-based: a raise cost 150 times
   more and a collided unwind failed), of AMD64_MINGW (gcc has no
   `__try`), and of every POSIX target, whose zero-cost path is
   MSIRToLLVM.  Steps 7o and 7p in the step 7 plan.
2. *Untyped access: `memcpy` helpers*, on every compiler: one form,
   standard C, and the same code as `may_alias` types after optimisation.
3. *The type table: semantic, in the module*, from MSIR's own `Struct`
   and `Object` types keyed by GlobalUID.  `DbgT` stays debugger-only;
   B52 (MSIRToM3CG's type declarations for M3C) can move to the table
   afterwards.
4. *Selection: `@M3msirc` during development*, like `@M3msircg`; a
   backend mode only at step 5.

**Not in scope:** the call-convention step (#58: the hidden result first)
applies to MSIRToC as to the other lowerings, whichever lands first; the
alias facts MSIRToC needs are those O25 step 2 already computes.

### O25. Typed field addresses and Modula-3 alias information.

**Decided (Tony, 2026-12-11); next after the master merge.**  #1670 is the
master-side case.  Arrays already have typed element addresses
(`BuildArrayElemAddr`, `BuildOpenArrayElemAddr`), but record and object
fields are still reached by byte offset (`BuildPtrAdd`, about 80 calls in
m3front), so a back end can't tell which field an access touches.  In
order:

1. **A typed field-address operation:** base, record or object type,
   field.  It lowers to `BuildPtrAdd`'s offset in MSIRToM3CG, to a GEP
   in MSIRToLLVM, and to member access in MSIRToC.  Packed (bit) fields
   keep their word-and-shift access; the operation names the containing
   field.

   *Done (2026-12-11):* `field.addr base, +off, in uid.name#index`
   (`MSIR.BuildFieldAddr`; m3front's `MSIRBuilder.BuildFieldAddr` gives
   the container type's GlobalUID).  The field is named by its type's
   GlobalUID and its index among that type's own fields; `in` says
   whether base is the record, the object, or (`ObjectData`) the region
   of the fields an object type adds below an opaque supertype, whose
   place in the object is known only at run time.  For that case base is
   still the object plus the typecell's dataOffset (`ptr.add_dyn`),
   computed once and shared by the fields addressed from it (an object's
   init procedure), so the operation carries no dynamic operand.  Both
   lowerings treat it as `ptr.add`: m3core and libm3 compile to
   byte-identical C and LLVM IR, and m3front differs only where it
   prints `MSIR.Op`, which has one more member.  Converted: field
   designators (`QualifyExpr`: record and object fields, loads and
   stores), record constructors (`RecordExpr`) and `NEW`'s field
   bindings; 26,303 field addresses in m3core, libm3 and m3front, against
   14,098 `ptr.add` left.

   *Done (2026-12-12), field defaults:* `RecordType.InitFieldsMSIR`
   names each byte-addressable field with `field.addr` (record, object,
   and object data below an opaque supertype), a level at a time, and
   passes the field's address on to `Type.InitValueMSIR`, `ZeroMSIR`,
   `StoreScalarMSIR` and `RecordType.StoreDefaultMSIR` at bit offset 0;
   those take a byte address through `Type.ByteAddrMSIR`.  The output
   changes only in its addressing: after `opt -O2` the LLVM IR of m3core,
   libm3 and m3front (409 differing files) is the same but for value and
   block names, and 5 generic instances that print the install's path.
   Still by byte offset:
   - fields under a byte (`BitLocMSIR`: base plus a bit offset);
   - runtime layouts, not Modula-3 fields: open-array dope (`M3RT.OA_*`),
     typecells and method suites (`M3RT.OTC_*`), closures, nested
     procedures' environments, exception activations;
   - whole-record byte operations: equality by chunks, zero fill, packed
     records held as bytes, bit-field word access;
   - ADDRESS arithmetic (`+`, `-`, `INC`, `DEC`), which is untyped by
     definition.
2. **Modula-3 alias information in MSIRToLLVM.**  *Decided (Tony,
   2026-12-12):* MSIR does no alias analysis; LLVM does.  MSIR carries
   back-end-neutral facts, which each back end encodes in its own way:
   MSIRToLLVM as TBAA, MSIRToC (O24) later, and MSIRToM3CG not at all.
   The facts are the field each access names (`field.addr`, step 1) and,
   per module, the set of types the module puns.

   **The rule** (decided, Tony, 2026-12-12): *an unsafe module must not
   hand other modules one piece of memory under two different types.*
   Within an unsafe module, memory may be seen as two types only where
   that module's own LOOPHOLE, ADR or ADDRESS conversion makes it so, and
   its accesses to those types then promise nothing.  Safe modules'
   alias information, and unsafe modules' outside their puns, rest on
   this rule.

   **No byte-type exception** (decided, Tony, 2026-12-12): CHAR and the
   other byte types get no "may alias anything" exception of the kind C
   gives `char`; they are typed like everything else, and punned only
   where a module's own LOOPHOLE or ADR makes them so.  C's exception
   forces a reload around every byte store, which is what text loops do
   most.

   **Reference types, two levels** (decided, Tony, 2026-12-12): "any
   reference" is a scalar type node directly under the Modula-3 root, and
   each reference type (traced or untraced reference, object, opaque,
   REFANY, ADDRESS, procedure type) has its own node directly beneath it.
   The children are flat and do not mirror subtyping: partial
   revelations would make a subtype tree differ between modules, and
   procedure types don't form a tree.  Code compiled for one type tags a
   reference-valued slot with its declared type's node; code compiled
   once for a type parameter (homogeneous generics, not in MSIR yet) must
   tag a slot of the parameter's type with "any reference", the parent,
   which may alias every child.  Nothing uses the parent yet.
   Soundness: in safe code two accesses of different reference types
   never reach the same slot.  VAR needs identical types; a READONLY
   actual of another type is copied to a temporary; fields can't be
   redeclared; array subtyping needs identical elements; and the drafted
   procedure-type variance proposal is contravariance of VALUE parameters
   only, which copies the reference.  Generic code's cross-view accesses
   (a `VAR x: TEXT` formal bound to `Box(TEXT).val` and read by Box's
   shared code, or a generic `VAR x: T` bound to a client's TEXT
   variable) are parent against child, so they may alias.  Unsafe puns
   stay under the rule above: a punned slot gets no tag.  (An earlier
   decision the same day gave every reference one tag, against a
   proposal then allowing contravariant READONLY parameters; it is
   superseded.)

   *Done (2026-12-12):*
   - **Punned types.**  A type is punned in a module if it is the source
     or target of a LOOPHOLE, the type of an ADR argument, or the target
     of a conversion from ADDRESS to a reference type there; the
     referents of punned reference types are punned; the set is closed
     downwards over containment (record and object fields, supertypes,
     array elements, opaque types through their revelations); and a
     record, object or array that holds a punned one inline is punned
     too.  A punned type is punned two ways: its slots (a reference
     type's: variables, fields and elements holding its values) and, for
     a container or a reference type's referent, its memory.  MSIR has no
     LOOPHOLE or ADR operation by the time it is built (both are retypes
     and conversions of machine values), so the front end computes the
     set: `Module.NotePun` records the seeds during checking
     (`LoopholeExpr`, `Adr`, `Type.IsAssignable`), and `MSIRPuns` closes
     them when the module is compiled.  `MSIRBuilder.BuildFieldAddr`
     records each punned container's GlobalUID in the module header
     (`MSIR.ModuleAddPunned`), printed `typed memory, punned 0x...`; a
     punned reference type's slots (from a punned reference type itself,
     or held in a punned container) get no reference class.  Safe
     modules pun nothing.
   - **TBAA.**  MSIRToLLVM builds a tree of scalar type nodes under one
     root, `!{!"Modula-3 TBAA"}`: `"any reference"` below it, a node
     `"ref 0x<uid>"` for each reference type below that, and a node
     `"0x<uid>.<index>"` for each field (container GlobalUID, field
     index), whose parent is its type's: the reference type's node,
     "any reference", or the root for a field that holds no reference.
     LLVM takes two accesses to alias when one's node is the other's or
     an ancestor of it, so different fields don't alias, slots of
     different reference types don't, and a field holding a `REF T` may
     alias a `REF T` element.  A load or store is tagged when its address
     is a `field.addr` of a scalar field, of its whole width, in a
     container the module does not pun; or an element address
     (`array.elem_addr`, `openarray.elem_addr`) whose slot holds a
     reference whose slots the module does not pun.  The front end says
     which with `MSIR.SetAddrSlot` (`SlotKind`: `None`, `AnyRef`, `Ref`
     and the type's GlobalUID), printed `, ref 0x...` or `, any ref`.  A
     reference type's class depends on the type alone: an opaque type,
     or a branded one (which a full revelation can make the same type as
     an opaque one, under another GlobalUID), is `AnyRef`; every other
     reference type is `Ref`.  So every module builds the same nodes
     under the same names, and link-time optimization merges them.  All
     other accesses are untagged and may alias anything: elements that
     hold no reference, runtime layouts, whole-record copies, sub-byte
     fields, dereferences (`p^`), variables and formals, ADDRESS
     arithmetic, and anything the module puns.  Soundness, fields: memory
     reached through two fields' names is one piece of memory seen as
     two record or object types (a field is named by its declaring type,
     so a subtype's access to an inherited field names the same field),
     which only a LOOPHOLE, ADR or ADDRESS conversion can produce; the
     module that does it has both types punned, and by the rule no other
     module is handed both.  Elements: as for reference types above.
     With elements that hold no reference untagged, the byte-type
     decision holds trivially for now.
   - **Fresh memory.**  The allocators (`MSIR.RtHook.NewTracedRef` to
     `NewUntracedArray`, which are RTHooks' `Allocate` procedures) are
     declared `noalias` in MSIRToLLVM, as malloc is: NEW's result is
     memory nothing else reaches.
   - **Fallback.**  `@M3m3front-msir-untyped` turns the alias
     information off for every unit (`typed memory` is then absent from
     the header); `@M3m3front-msir-untyped=A,B` for the units named.
   - **Tests.**  `m3-sys/msir/test/tbaa/run-tbaa-test.sh` builds a safe
     and an unsafe module at -O and reads the optimized IR: the safe
     module's store to one object type's field no longer forces a reload
     of another's, nor a store to a `PA` element a reload of a `PB`
     element; the unsafe module's punned records and elements are
     reloaded; and the fallback brings the safe module's reloads back.

   *Decided (Tony, 2026-12-12): no invariant loads for now.*  An open
   array's sizes in a heap object never change, but its data pointer
   moves with the collector, and a stack dope (an open-array
   parameter's, or a SUBARRAY temporary's) shares a slot that is reused;
   LLVM's `!invariant.load` says the location never changes while it is
   dereferenceable, which a dope reached through a VAR parameter can't
   promise.  Typecells and method suites are written once, by RTLinker
   and RTType at start-up, before any module body runs, but the
   collector reuses an object's memory when it dies.  So nothing is
   marked.  A later step, with benchmarks, may give an object's
   method-suite word `!invariant.group` (as clang does for C++ vtable
   pointers), which only promises the value while that object lives.
   The `!invariant.load` uses sketched in D2 and in the open-array and
   TYPECASE sections are design intent, not implemented, and fall under
   this decision.
3. **MSIRToC (O24; design and steps there)** emitting C that is correct
   under C's rules:
   - fields by member name;
   - deliberate puns (LOOPHOLE, RECORD-as-bytes) through `memcpy` or
     `may_alias` types;
   - wrapping arithmetic in unsigned types, and address arithmetic in
     `uintptr_t`, as Modula-3's FloatMode.i3 and p377 need.

   Then #1669's `-fno-strict-aliasing -fno-strict-overflow -fwrapv` can
   come off for MSIR-generated C.

The old LLVM back end (llvm22, reading M3CG) is frozen: it keeps building
and running in CI until MSIRToLLVM is on master, then retires as llvm13 and
llvm18 did (#1661) (Tony, 2026-12-11).

### O26. GC barriers that LLVM's optimiser can see.

**Decided (Tony, 2026-12-30): MSIR expands `gc.load` itself, just before
lowering, and removes redundant barriers before that.**  Done 2026-12-30:
`MSIRRuntime.Expand` and `MSIRBarrier`.  What follows is
the question as it was open from 2026-12-13, with the measurements.

- **What was decided.**  One MSIR pass turns `gc.load` into operations that
  every lowering has: the load, the tests, and the call.  Any removal of
  barriers is an MSIR pass that runs before it, while each barrier is still
  one instruction.
- **Why.**  Each lowering wrote the barrier out
  (`MSIRToLLVM.EmitGcReadBarrier`, and `ReadBarrier` in both MSIRToC and
  MSIRToM3CG), where master has one copy, `RunTyme.EmitCheckLoadTracedRef`:
  making the header load an acquire was a change in three places.
- **The usual way falls through (Tony, 2026-12-30).**  The usual reference
  is not NIL, not tagged and not to a gray object.  `cond_br` says which way
  it usually goes (`InsnUsual`), and every lowering passes that on: `!prof`
  to LLVM, `__builtin_expect` to C compilers, and M3CG's frequency, which
  M3C and `cm3cg` now heed.  So an optimised build has the call out of line.
  The integrated x86 back end places code in the order it is given, so there
  the usual way still jumps over the call.
- **Which barriers go.**  `MSIRBarrier` runs in `MSIREmit.EndUnit`, before
  `MSIRNil`.  It uses a slot's first reading again where nothing the
  procedure does can have changed the slot (within a block, and into blocks
  entered only from it), and it makes a read whose result is only compared a
  plain load.  In m3core, libm3 and m3front that is 13% of the static
  barriers (904 and 675 of 12,229).  It also removes the NIL checks of a
  reference whose object has already been reached.  `@M3nomsirbarrier` turns
  it off; `@M3msirbarrierstats` counts.
- **What it gives up.**  This is not the option below, where LLVM sees the
  barrier.  LLVM gets the expanded form, as it does today.  The 18-20% of
  barriers removed in the measurement below was LLVM's work, most of it in
  loops and inlined code; the static same-block proxy found 3.5-6%.  An
  MSIR pass has to find its own, and does not see what LLVM inlines.
- **Still written out in the lowerings.**  `gc.load_block` and the write
  barriers.

- **Today.**
  - **The front end decides** whether a load needs a read barrier (D30:
    `Expr.LoadNeedsBarrier`, `Expr.CopyNeedsBarrier`): yes from a global,
    heap or indirect location, no from a local, a temporary or a
    compile-time constant.  With #70 this sits in the expression, as on
    master, and `Variable.Load` adds none.
  - **MSIR records the decision** as an op: `gc.load`, `gc.load_block`,
    or `load unbarriered`; on an atomic read of a traced reference, as
    the op's `MSIR.BarrierDecision` (`barrier` or `unbarriered`).  Write barriers likewise (`gc.store`,
    `gc.dirty`).
  - **MSIRToLLVM expands it at once** (`EmitGcReadBarrier`): a nil test, a
    misaligned test, a load of the object header and a test of its gray
    bit, then a cold call to `RTHooks__CheckLoadTracedRef`.
    The header load is an acquire (2026-12-30, #1863), in all three
    lowerings: a thread that finds the gray bit clear must go on to see
    the object as the thread that cleaned it left it.  The collector
    stores the header with release.
  - **The cost.**  LLVM's optimiser never sees a barrier, only branches, a
    header load and a call that may write memory.  It can't merge two
    barriers on the same reference or hoist one out of a loop, and the
    call blocks other optimisations around it, O25's TBAA among them.
- **The option.**  Keep the barrier opaque through the optimiser and expand
  it late.
  - **Representation:** a call such as
    `%r = call ptr addrspace(1) @m3.gc.read_barrier(ptr addrspace(1) %ref)`,
    marked `inaccessiblememonly`, `nounwind` and `willreturn`.
  - **Expansion:** a late pass, just before code generation, turns it into
    today's inline test and cold call, as `RewriteStatepointsForGC` does
    for statepoints.  Only that pass knows the collector's encoding (the
    header word, the gray bit), so a change of collector changes only the
    pass.
  - **The gain:** LLVM merges barriers on the same reference, hoists them
    out of loops, deletes those whose result is unused, and optimises
    around them.  This also removes barriers the front end must emit only
    because it cannot see dataflow, such as `g.f` read repeatedly in a loop
    with no call in it.
- **The constraint: the reference must be held.**  A reference that has
  passed its barrier stays good for as long as the thread holds it, across
  safepoints too: a flip cleans every page that a thread's stack or
  registers refer to before the thread goes on.  (An earlier version of this
  paragraph said it held only between safepoints.)  What does not stay good
  is the slot: read again after a safepoint, it may hold another reference,
  or one that nothing held.  So a barrier may go only with its load, by
  using the first reading's value again.  The two ways below are for an
  optimiser that removes a barrier and keeps the load.
  - **Cheap and sound:** mark every call that may allocate or poll as
    also touching that inaccessible memory.  LLVM then never merges or
    moves a barrier across one.  This needs no statepoints.
  - **In full:** statepoints and precise stack roots (A3, D11's "later
    refinement") make the safepoints explicit.  Barrier optimisation and
    statepoints would naturally come together.
- **The decision stays in the front end (D30).**  LLVM could approximate
  the rule ("a load of an `addrspace(1)` pointer from memory that is not an
  `alloca`"), but it lacks the front end's semantics: TEXT literals are
  static and never gray, and a VAR formal or a WITH alias may point into
  the frame.  It would have to be conservative where the front end knows.
- **Measured (2026-12-13, AMD64_LINUX, LLVM 22, msir 1868e86224).**
  Builds with barriers removed by a measurement-only switch, timed with
  incremental and generational collection off (`@M3noincremental
  @M3nogenerational`), medians of 7.
  - **Read barriers cost 5-7% of the compiler's CPU at -O2** (3-5% at
    -O0): about one per 105 instructions, 65-70M a second, compiling
    m3core, libm3 and m3front.  The geometry benchmark loses 4%, a
    binary-trees benchmark 2%.
  - **The cost is all in the inline fast path.**  The slow path
    (`RTHooks.CheckLoadTracedRef`) is taken on at most 0.14% of the
    compiler's read barriers and 1.2% of binary-trees'.
  - **Write barriers cost nothing measurable.**  All of binary-trees'
    67M are stores into freshly allocated objects, which the front end
    could exempt.
  - **What LLVM-visible barriers would win.**  With `gc.load` as an
    opaque `memory(inaccessiblemem: read)` call and every other call
    treated as a safepoint (the cheap, sound form above), LLVM -O2
    removed 18-20% of the read barriers executed by the compiler and
    binary-trees, under 1% of geometry's.  A static same-block proxy
    finds only 3.5-6%, so most of the gain is in loops and inlined code.
    The realistic total is about 1-2% of compiler time at -O2, plus
    whatever the barrier call stops blocking.
  - **So:** the attributed call plus late expansion is worth doing as a
    contained step after O25, but is not urgent.  Write barriers follow
    the same pattern if they ever matter.
- **Initializing stores (part of the safepoint work, not on its own).**
  A store into a freshly allocated object needs no write barrier only if
  no collection can run between the `NEW` and the store.
  - **Why it's nearly free today:** objects are born dirty
    (`RTAllocator` packs `dirty := TRUE`), so the inline barrier is a
    header load and a predicted branch, and never takes the slow path.
  - **Why the front end can't drop it now:** the collector clears the
    dirty bit when it copies or cleans an object (`RTCollector`), and a
    collection can start between the `NEW` and the store, either through
    this thread's own allocation in between (`n.left := Make (d-1)`) or
    through another thread's, since threads are preemptive and the world
    stops at arbitrary instructions.  A cleaned object then takes a
    pointer unrecorded: the generational collector misses an old-to-young
    pointer, the incremental one can lose a white object.
  - **When it becomes possible:** with safepoint polls and statepoints
    (A3, D11), "no safepoint between this allocation and this store" can
    be checked.  The front end could skip such stores, or, with the opaque
    barrier above, the allocation could be described as returning a dirty
    object so that LLVM deletes the barriers before the next safepoint.
  - **A partial route without safepoints:** `NEW (T, f := x)`'s
    initializers passed to the allocator and stored under the heap lock.
    It covers constructor-style initialization only.

### O27. A value that is tested and then used is loaded once.

**Asked for by Tony, 2026-12-30, with ordinary accesses staying ordinary.**
Done 2026-12-30: `MSIROnce`.  Since 2027-01-01 the back ends that take M3CG use
master's `M3CG_Once` (#1912) instead, and `MSIROnce` follows a value through
the whole module, as that does.

- **Why.**  In a safe module a race may give a wrong value, and nothing worse
  (`docs/notes/memory-model.md`).  So a value that passed a check must be the
  value that is then used.  In MSIR it is, being one SSA value.  But C and
  LLVM may load an ordinary variable again in place of its value.  gcc 13 does
  so for `switch (*p)` in C written by hand.  No such case was found in what
  cm3 generates.
- **What it does.**  `MSIROnce.Mark` runs in MSIRToLLVM and MSIRToC, after the
  runtime ops are expanded.  It marks a load (`InsnOnce`) of an integer or a reference
  from memory that another thread could write, if the value is tested, itself
  or in a computation, and used again.
- **Through variables and calls.**  C and LLVM may compile a procedure in line,
  and may read the source of a copy in place of the copy.  So a tested value is
  followed back through the whole module: through variables of the frame, whole
  records and arrays too; from a formal to the actuals, and a VAR formal to the
  variables it may be; from a call to the results of its procedure; and through
  block parameters.  Where it was copied from shared memory as part of a record
  or an array, the store or the `memcpy` is marked.  A variable whose address
  is stored anywhere counts as tested.  A call through a variable or of a
  method may be of any procedure in the module that has as many parameters, of
  the same modes, since MSIR has no one list of the procedures whose address is
  taken.  That marks a little more than is needed.
- **How the lowerings keep the value.**  The load is an ordinary one.
  MSIRToLLVM freezes its result: LLVM makes a racing load `undef`, which may
  be a different value at each use, and `freeze` makes it one.  MSIRToC writes
  `m3_once (v)`, an empty asm that may change `v` (`_ReadWriteBarrier` for
  MSVC; nothing when gcc or clang do not optimize).  For a copy, both write an
  empty asm that may change the copy, and only that (`m3_once_copy` in C).
- **The back ends that take M3CG.**  `M3CG_Once`, in m3middle, looks at the
  M3CG that MSIRToM3CG generates, and also follows a value through a
  parameter, a result or a record, since the back end may compile the
  procedure in line.  M3C asks it which
  loads to keep (`CTarget.OnceLoadLines`).  For `cm3cg`, M3Backend puts
  `M3CG_Once.New` in front, which adds the M3CG op `once`.  The integrated x86
  back end needs nothing: it generates each load once.
- **M3CG version 1.22.**  `once` comes after the existing ops, so readers still
  accept 1.20 and 1.21.
- **`LONGINT` on 32-bit targets.**  Two loads can make a value outside a
  subrange, so `Type.CheckTorn` checks it where it is loaded, as master's
  #1879.
- **Cost.**  On ARM64_DARWIN at `-O`, m3core, libm3 and m3front change by
  between -0.2% and +0.3% in size, and loops that load, check and use a shared
  value in each iteration take the same time.  With the gcc back end on
  AMD64_LINUX they grow by 0.1% to 0.6%, and a loop that only walks a list
  is about 10% slower.  `@M3nomsironce` turns `MSIROnce` off.

### O28. A copy moves each reference whole.

**Follows from the memory model (`docs/notes/memory-model.md`).**

- **Why.**  A copy of an array or a record that races with a store must not
  make a value that neither thread wrote, if the language could not have made
  it: half of one reference and half of another, or a number outside its
  subrange.  `memmove` promises nothing about this.  macOS's copies the last
  bytes of a short block one at a time, and glibc's splits a 2-byte copy.
  LLVM copied records of flag bits and a reference by bytes, and so did the
  integrated x86 back end for sizes not a multiple of 4.
- **Which types.**  `MSIRType.CanMix (t)`: references, procedures, and
  enumerations and subranges wider than a byte that do not use every value of
  their bits, or anything containing one.  Copies of other types may still
  tear, as a mixture of two `INTEGER`s or two `[0 .. 16_FFFF]`s is only a
  wrong value.  They keep `memmove`.
- **Where it is decided.**  A record or array type carries the answer
  (`MSIR.TypeWhole`), which the front end sets from `CanMix` when it
  translates the type.  One pass, `MSIRWhole`, runs after the read barriers
  are decided and before the NIL checks are.  It replaces each load and store
  of such a type that is of memory another thread could write.  What records
  and arrays it leaves are copied between variables of the frame, so the
  lowerings may copy them in any way.  The front end's own block copies
  (`MSIRBuilder.EmitMemcpy`) must state the type's `MSIRType.CopyUnit`.
- **Why a pass.**  The first version chose the copy where the front end
  compiled an assignment, and relied on C compilers to copy small records in
  line.  It missed `VAR d := x`, and clang calls `memcpy` for some small
  records without optimization.  p504 failed on both Macs with the C back
  end.
- **How.**  Up to 64 bytes, in at most 16 units of the type's alignment, are
  loaded and then stored in line, as integers.  The rest is copied by
  `RTMisc.CopyElements`, which has `memmove`'s meaning but makes only aligned
  accesses, each as wide as the alignment of both blocks allows, up to 8
  bytes.  Its loop for words is written in assembly for ARM64 and x86-64.
  m3core compiles it with optimization even where the rest is not.
  `RTMisc.ZeroElements` zeroes in the same way.
- **To compare.**  `@M3nomsirwhole` turns the pass off.
- **Packed fields** (decided with Tony 2026-12-31).  A field or an element
  that takes several accesses to load, because its bits are in more than one
  byte or it is not aligned to its size, can be read as a mixture of two
  stores.  If its type has values that are no value of the type
  (`Type.HasSpareBits`), the value loaded is checked against the type
  (`Type.CheckTorn`, `MSIRType.LoadBitLoc`), as a `LONGINT`'s is on a 32-bit
  target, so a race raises an error or gives a value of the type.  This
  counts on `Expr.Alignment`: what is in a packed field at an odd byte is
  less aligned than its type, so it cannot be passed by reference, is copied
  when it is passed by value, and gives its alignment to a WITH alias (p508
  to p511, e053).
- **Units.**  Most packed fields need no check: they are loaded with one load
  of the smallest aligned 16, 32 or 64 bits (up to a word) that hold all of
  the field, and stored by storing those bits with the field's changed
  (`MSIRBitLoc.T.unit`, `QualifyExpr.UnitOf`).  A field in one byte is loaded
  and stored as a byte, as before.  A unit is inside its record, and holds no
  bits of a field that is not packed, so an unpacked field can have a lock of
  its own, or none (p510).  Packed fields that share a word share a lock: a
  store to one can undo another thread's store to the other.  A field with no
  unit goes a byte at a time and is checked: an element of a packed array at a
  run-time index, a field of a record aligned to less than the unit, one that
  crosses a word, or one whose unit an unpacked field is in.
- **Not covered.**  Copies made by the collector and by `RTMisc.Copy` are
  unchanged.

- **Tests.**  p504.

### O29. MSIRToLLVM clears and copies a large value with memset and memmove.

*Done 2027-01-01.*  MSIR loads and stores a whole record or array as one
value, and MSIRToLLVM wrote that as one LLVM load or store.  LLVM splits it
into its elements': InstCombine takes time quadratic in their number, and a
copy leaves an instruction pair for each.  The zero every local starts with
made p348's array of 100,000 INTEGERs take 15 s to optimise on ARM64_DARWIN and
over 90 s on ARM64_LINUX.

A store of zero to, or a copy of, a record or array of more than 128 bytes
(`BigCopy`) is now `llvm.memset` or `llvm.memmove`, as C compilers write it.
`FindBigCopies` finds the copies: a load whose one use is a store in its block
with only loads and address computations between them, so moving the load to
the store changes nothing.  `memmove`, since the two may overlap.  Values with
references are copied as O28 says and do not come here; a copy marked by O27
keeps its `EmitKeepCopy`.

p348 and a program copying arrays of 20,000 elements now optimise in 0.13 s.
m3core's and libm3's code is unchanged; cm3's `__text` is 0.9% smaller.

## Cross-references

- `MSIR.md` — strategic narrative.
- `m3-sys/m3middle/src/M3CG_Ops.i3` — the legacy IR being bypassed for
  the LLVM path (kept for C/gcc backends).
- `m3-libs/m3core/src/runtime/common/RTCollector.{i3,m3}` — collector
  contract: mostly-copying, software barrier, to-space stack invariant.
- `m3-libs/m3core/src/runtime/common/RTHeapMap.{i3,m3}` — gcmap contract
  MSIR reuses unchanged.
- `m3-sys/llvm/llvm22/src/M3CG_LLVM.m3` — existing experimental LLVM
  backend (consumes M3CG; superseded by MSIR for LLVM path, retained as
  a diff-test oracle during transition).

---

## Implementation Reference

This section records current implementation status, key source files,
internal architecture notes, and known limitations.  It is updated
incrementally as features land.

### Test Harness

Use `m3-sys/msir/test/sweep.py` (run from the repo root with `cm3` on
`PATH`) to run the 288 p0/p1/p2 tests with per-test 60-second timeouts:

```sh
PATH="$HOME/cm3/bin:$PATH" python3 m3-sys/msir/test/sweep.py baseline
python3 m3-sys/msir/test/sweep.py summary          # categorised abandon counts
python3 m3-sys/msir/test/sweep.py grep <pattern>   # find tests matching pattern
python3 m3-sys/msir/test/sweep.py rerun <pattern>  # rebuild matching tests
python3 m3-sys/msir/test/sweep.py check            # re-run all tests with prior abandons
```

The harness is essential: `cm3 -DHTML` in m3tests hangs on tests that
loop at runtime (p161/p267); sweep.py kills those after 60 s.

**Important:** sweep results depend on `M3_BACKEND_MODE` in the installed
config.  In `"C"` mode, MSIR runs alongside the C backend (abandons short-
circuit early, VERIFY warnings don't affect linking).  In `"MSIRObj"` mode,
MSIR IS the backend, so more code paths execute through MSIR.

### Validation Ladder (2026-07-24, ARM64_DARWIN)

> **Superseded (2026-11-19).** A clean rebuild of `b28fd265c3` fails
> p165 and e020, and the fixpoint now covers all MSIR-built modules.
> See *Merge from master (2026-11)*.  The record below is kept for history.

The ladder run for the last three `msir` commits (`f6b3f3c5d2`,
`bbf78535cf`, `b28fd265c3`), the last with incremental + generational
GC live:

1. **Stage 1 (the C-backend driver):** full m3tests: **292 tests, 0
   errors** (`m3-sys/m3tests/m3tests-results.xml`, 2026-07-24 16:27).
2. **Stage 2:** stage 1 builds the compiler packages in MSIRObj mode,
   giving a `cm3` whose own code is entirely MSIR → LLVM.  Smoke test
   passes; p292 stress test 10/10.
3. **Full m3tests under the stage-2 driver:** **292 tests, 0 errors.**
4. **Stage 3:** stage 2 rebuilds the compiler packages; the result
   passes the smoke test.
5. **Fixpoint:** stage 2 and stage 3 emit identical IR.  Note: on
   2026-07-24 this compared `Main.msir` only.  The full check (all 383
   compiler-module `.ll` files bit-identical) was last run on
   2026-07-14; see *Bootstrap Fixpoint Stability*.  Re-run the full
   check before relying on it.

Not covered: AMD64_DARWIN and AMD64_LINUX (no runs yet), and
`do-cm3-base` / `do-cm3-std` package sweeps since 2026-07-14.

### Current Status

**MSIRObj mode** (`M3_BACKEND_MODE = "MSIRObj"`, ARM64_DARWIN):

- Smoke test: **124/124 checks pass, exit 0** against real CM3 runtime.
- **181/181** LLVM link-test checks pass.
- m3tests sweep (**288 tests — all of p0, p1, p2**, forced clean builds):
  **286/288 clean; 0 genuine abandons; 2 TIMEOUTs**.
  - 2 TIMEOUTs: p161 (million-element Sieve, takes > 2 min) and p267
    (intentional `WHILE TRUE DO RTCollector.Collect()` loop) — not codegen
    issues.  sweep.py kills the full process group on timeout
    (`start_new_session=True` + `os.killpg`).
  - Zero `msir-verify` errors.
  - Zero genuine abandons.

**LLVM conformance** (`run-msir-conformance.sh`, ARM64_DARWIN, 2026-07-14):
**259/288 PASS, 2 MISMATCH, 27 SKIP**.

Remaining 2 MISMATCH:

| Test | Root cause |
|------|-----------|
| p251, p259 | UNSAFE stack-height measurement (implementation-specific, unfixable — different stack frame layouts between CG and MSIR) |

27 SKIP — all blocked by the CG reference binary failing to build (the harness
requires a working CG executable to compare against; without one, there is
nothing to compare, regardless of what MSIR produces).  They fall into four
categories:

**Compile-time hangs (3):** p161, p224, p267.  The cm3 front-end loops
indefinitely on these inputs; the harness times out and skips.  Unfixable
without front-end changes unrelated to MSIR.

**M3C assertion failures (8):** the C backend aborts when generating code for
these modules, so no CG binary is ever produced.

| Test | Root cause in M3C.m3 |
|------|---------------------|
| p053, p160 | `SET OF` type > 64 bits; `typedef WORD_T* SET` is gated on set-operation opcodes being present, but these modules only use set-constant initializers, so the typedef is never emitted — clang rejects the generated `.cpp`. |
| p109, p232, p269 | Other M3C assertion failures: integer-type assertion (`m3_eq` macro instantiation), C++ parse error in generated code, and a code-gen abort on a specific expression pattern. |
| p248 | `BITS 4 FOR {enum}` hits `bit_size = 8 OR 16 OR 32` assertion in `declare_enum`; 4-bit packed enums are not supported by M3C. |
| p268, p280 | `TIntLiteral` assertion for out-of-range or negative-UINT64 constant values.  p268 intentionally uses record fields initialised with values outside the field's subrange (to test that a runtime error is raised); M3C asserts rather than emitting the constant. |

**Infrastructure — no standalone binary by design (13):**

| Tests | Reason |
|-------|--------|
| p068 | Calls `<*EXTERNAL "_RTHeap__Print"*>` — a CM3 internal function removed from the runtime long ago.  Linker error. |
| p135, p147 | SAFE-module restrictions: the compiler rejects the program at compile time.  No binary produced. |
| p152, p153, p154 | Use C-level `scanf`-family externals not present in the standard runtime libraries. |
| p201 | Exercises a mutually-recursive type definition that the front-end rejects; no binary. |
| p204 | TCP networking test requiring a live network; cannot be built in an isolated harness invocation. |
| p220–p223 | Parse-only tests: the m3makefile contains no `program()` directive, so no executable is linked. |
| p226 | Prints the compiler version string; the output is build-specific and cannot be golden-file compared across compiler versions. |

**`build_standalone()` MxConfig failures (3):** p240, p270, p277.  These
m3makefiles call `build_standalone()`, which directs the M3 static linker to
resolve all package paths at build time.  In the harness environment
`MxConfig__FindConfig` raises `OSError` (cannot locate the required cm3 config
file).  The same packages build without error under a plain `cm3 -build`
invocation with the correct working directory; something about the harness PATH
or CWD breaks the config search.

The authoritative feature checklist (emission and lowering, item by item)
is in `MSIR-ROADMAP.md §What's Working`.  Summary of coverage: arithmetic,
control flow, records, fixed/open arrays, enums, SETs (all widths), globals,
VAR/READONLY/VALUE params, TRY/EXCEPT/FINALLY, RAISE, GC barriers,
TypeCells, NEW (REF/OBJECT/open-array, all ranks), vtable dispatch,
TYPECASE/NARROW/ISTYPE, nested procedures (lambda-lifted), TEXT,
SUBARRAY, ADR/LOOPHOLE/ADDRESS, float conversions, procedure values,
BITS-N-FOR-T packed fields (ByteArrayFallback), compact subrange arrays,
struct-by-value return, opaque types, SET arithmetic, LOCK.

### LLVM Validation Status (2026-06-08)

m3core: **174/174 .ll files pass `llvm-as`** (zero errors).
libm3: **171/171 .ll files pass `llvm-as`** (zero errors).
m3middle: **26/26 .ll files pass `llvm-as`** (zero errors).

Fixes landed to reach this state:
- RTLinker.ll `declare`+`define` conflict: `MaybeAddExtern` now skips `modName_I3`
  since `EmitModuleInfo` always `define[weak]`s it (LLVM 22 rejects declare+define).
- RTCollector.ll missing `!dbg` on GC barrier calls: `EmitGcReadBarrier`/
  `EmitGcWriteBarrier` now accept `locIdx` and emit `!dbg` when debug info is enabled.
- PickleStubs.ll type mismatch: `LoopholeExpr.Noop` now calls `BuildTrunc`/`BuildZExt`
  when LookupVar-widened value has different width than LOOPHOLE destination type.
- FmtBuf.ll `load void`: `SubscriptExpr.LValueMSIR` falls back to
  `MSIRType.Translate(p.taBase)` when `EltType` of a capture-param pointer is Void.
- Capability.ll dominance violation: `LoopholeExpr.Noop` struct path re-fetches
  `CurrentBlock()` after `CompileMSIR`/`LValueMSIR` (invoke may advance the block).
- m3middle M3CG_Check.ll `[N x i1]` vs `[N x i8]` mismatch: `BuildConstAggArray`
  now uses `MSIR.FixedArrayElt(arrMsir)` instead of re-translating `eltT`, so
  BOOLEAN elements in ByteArrayFallback arrays are widened to `i8` via `ConstInt`
  coercion.

### Bootstrap Fixpoint Stability (2026-07-14)

Two consecutive three-stage fixpoint tests confirm the MSIR code generator is
deterministic and self-consistent.

**Protocol:**
1. Build all compiler packages (m3middle, m3linker, m3front, m3quake, m3objfile,
   m3back, cm3) in MSIRObj mode using the C-backend cm3 → stage-N.
2. Install stage-N cm3; repeat the build → stage-N+1.
3. Diff all `.ll` files from stage-N and stage-N+1.

**Results:**

| Round | Starting binary | .ll files compared | Diffs |
|-------|-----------------|--------------------|-------|
| 1 (stage 1→2) | C-backend cm3 | 383 | 0 |
| 2 (stage 2→3) | MSIRObj cm3   | 383 | 0 |

All 383 `.ll` files are bit-for-bit identical across consecutive stages:
m3middle×26, m3linker×12, m3front×299, m3quake×18, m3objfile×4, cm3×15.
(m3back×0 — m3back is a pure C/M3 package with no MSIR-emitted modules.)

The stage-N cm3 binary SHA256 differs between stages (linker non-determinism is
expected); the `.ll` identity is what matters for fixpoint correctness.

**Since then:** the 2026-07-24 runs compared only stage-2 and stage-3
`Main.msir` (identical).  The full 383-file comparison has not been
re-run since the GC-correctness batch (`f6b3f3c5d2` onward).

**Script:** `m3-sys/msir/test/fixpoint.sh` (in session scratchpad; not tracked).
Requires `PATH=$(brew --prefix llvm)/bin:$HOME/cm3/bin:$PATH` and MSIRObj mode
enabled in `m3-sys/cminstall/src/config/ARM64_DARWIN`.

### Package Coverage (2026-07-14)

MSIRObj mode builds the full CM3 standard library collection without a single
codegen failure.

| Build set | Script | Packages attempted | Packages clean | Failures |
|-----------|--------|--------------------|---------------|---------|
| `base`    | `do-cm3-base.sh buildglobal` | 24 | 24 | 0 |
| `std`     | `do-cm3-std.sh buildglobal`  | 198 | 195 (+ 3 omitted on Darwin) | 1 pre-existing C bug |

The one failure (`caltech-other/voronoi`) is a C89 `void*`→`Triple*` implicit
cast in `mod3_main.c` that modern clang rejects in strict mode. It fails
identically with the C backend; it is not an MSIR issue.

Also fixed: `scripts/sysinfo.sh` arm/arm64 detection — `uname -p` returns `arm`
on Apple Silicon; added `arm | arm64) CM3_TARGET=ARM64_DARWIN` to the Darwin
case so `do-cm3-*.sh` scripts run without the `TARGET` override.

### Merge from master (2026-11)

**Status: merged locally (`593cb56d0c`, 2026-11-19); not yet pushed.**

**Starting point.**  Merge base `3faae855fb` (2026-05-08); master is 64
commits ahead (at `d2108205fd`).  A trial `git merge-tree` reports two
conflicts, both expected-output files:

- [x] `m3-sys/m3tests/src/e0/e019/stdout.build`: resolution: took master's (it matches master's
  expanded test, N0..N8); the merged compiler's output matches it.
- [x] `m3-sys/m3tests/src/e0/e020/stdout.build`: resolution: kept msir's at merge time, then
  updated to the merged compiler's output (`cffab7a395`).  Master's early `RETURN ErrType.T`
  in `Type.Check` now runs before msir's supertype-cycle walk in `ObjectType.Check`, so the
  compiler reports the illegal recursive type plus cascading errors instead of 'illegal
  recursive supertype (2.4.8)'.  Still rejected cleanly.  Revisit with #1254.

**Files changed on both sides that merge without conflicts.**  Check
the MSIR paths in each after merging:

| File | master change | MSIR relevance / result |
|------|---------------|-------------------------|
| `m3front/src/exprs/QualifyExpr.m3` | recursion recovery in `Bounder`, `ResolveTypes` (Rodney) | MSIR read barriers on byref field loads live here |
| `m3front/src/values/Formal.m3` | comment only (BITS FOR excluded from by-reference) | MSIR dirties containers at VAR-argument formation |
| `m3front/src/exprs/NamedExpr.m3` | return `ErrType.T` on illegal recursion | |
| `m3front/src/values/Value.m3` | `TypeOf`/`RepTypeOf` short-circuit on `t.error` | |
| `m3front/src/types/Type.m3` | `Check` returns `ErrType.T` on recursion | `Type.GenCellsMSIR` lives here |
| `m3front/src/misc/CG.m3` | `Store_indirect` stack-type fix (p207) | CG path only |
| `m3middle/src/TFloat.m3` | 17-digit LONGREAL | identical change already on msir |
| `m3core/src/runtime/ex_stack/RTExStack.m3` | `RTEHScan` removed | used only for stack printing, not EH |
| `scripts/pkginfo.txt`, `scripts/sysinfo.sh` | python3, Apple Silicon detection | |

**Other master changes that affect MSIR:**

- `ThreadPThread.DisposeStacks` (`dfa907c4a1`): a WITH alias read after
  `DISPOSE`.  It's a bug in the Modula-3 source, so MSIR-built m3core has
  it too; it shows up on Ubuntu 26.04 only.  Needed for the AMD64_LINUX
  ladder.
- Rodney's 2022 front-end commits (packed actuals passed READONLY by
  value, recovery from illegal recursion) update the expected output for
  p047, p179, p207, p228, p280, e019, e020 and e041.  The earlier "p280:
  all 321 cases pass" was measured against the old expected output.
- `0921ea25f6`: `llvm_backend`/`llvm_opt` in `Unix.common` now take their
  level from `m3back_optimize` (`-O2`), which MSIRObj also uses.  Record
  the effective `opt`/`llc` levels for MSIR builds with and without `-O`.
- `cf2fa27f90`: EXTENDED/LONGREAL alignment in `RTTipe`/`ConvertPacking`
  (pickles).  Runtime-only; MSIR builds pick it up.

**Results** (fresh `ci-ladder.sh` runs on ARM64_DARWIN, 2026-11-19, each
from a copy of the installed cm3 in its own worktree):

| Check | Before merge (`068afbd602` = `b28fd265c3` + CI) | After merge (`dcab4efdde`) |
|-------|------------------------------------------------|----------------------------|
| m3tests, stage-2 driver (MSIRObj runtime + tests) | 292 tests, 2 errors: p165, e020 | 293 tests, 3 errors: p165, e020, p295 |
| Fixpoint, stage 1 = 2 = 3 (all MSIR-built `.mb`/`.ib`) | 1416/1416 identical | 1414/1414 identical (`RTEHScan` removed) |
| Smoke test, stage-3 cm3 | pass | pass |
| msir CI | run `44444889638` cancelled (ladder script bugs, since fixed) | not yet run (merge not pushed) |

Failures:

- **p165** (TYPECODE of `REF INTEGER`): runtime abort "A compile-time
  type is missing".  An msir regression present before the merge.
  Fixed in `7067f7d3be`: `MSIREmit.RegisterImport` skipped the RTHooks
  binders, so RTHooks' typecells were never reached from the program's
  import chain.
- **e020**: see the conflict note above; expected output updated in
  `cffab7a395`.  The output then varied between runs: revelations were
  checked in hash-bucket order, keyed on an M3ID number that depends on
  the imports and the compiler build.  Fixed by checking them in
  declaration order (`39fffcecd5`); ported to master with the recursive
  supertype check (`7f3cebbdc5`), where e020 had been accepted and
  crashed at run time.
- **p295**: new test from master; its `stdout.pgm` lacked the trailing
  newline the program prints.  Fixed in `75a09f8f37`; should also go to
  master.
- **p204** (imports `tcp`) failed in an earlier run only because the
  ladder didn't rebuild `tcp` through MSIR; m3core's ABI link guard
  (`RTAbiCG.c`) correctly refused the mixed link.  Fixed in the ladder.

The 2026-07-24 "292/0" could not be reproduced from a clean build.  The
installed `cm3` reports `bbf78535cf`, while the installed `libm3core.a`
and that results file share a 16:27 timestamp, so which commits that run
used is unclear.

**Ladder lessons:** MSIRObj writes LLVM IR as `<unit>.mb`/`.ib` (not
`.ll`) and deletes it unless `cm3 -keep`; any library a test imports
must also be rebuilt through MSIR because of the ABI link guard.

### Abstraction review and decisions (2026-11-19)

Four independent read-only reviews of `git diff d2108205fd msir`, with the
main findings spot-checked.  Decisions (Tony, 2026-11-19):

- **D22. MSIR behaviour attaches through TypeRep/ExprRep methods.**  Add
  methods such as `initValueMSIR`, `storeMSIR` and `checkUseFailureMSIR`
  beside their CG counterparts, override them per node/type, and delete the
  exported helpers and shape inspection that re-implement them.
- **D23. MSIRBuilder is node-agnostic.**  It only constructs IR.  Node and
  type modules own their lowering; capture results move to CaptureAnalysis
  or `Procedure.T`; the builder's symbol maps take handles from callers
  instead of importing node modules.  **Done (2026-12-13)**; see the
  status under D25.
- **D24. RT0 layout has one source.**  Use `M3RT` offsets and sizes
  everywhere; keep the LLVM field-type tables, but assert once that their
  padded offsets equal `M3RT`'s `TC_*`/`OTC_*`/`ATC_*`/`MI_*` values.
  - **Amendment (proposed 2026-11-21, with D27): the authority is RT0, in
    Modula-3; `M3RT` is the compiler's copy, checked against it.**
    - *Authority.*  The runtime's data structures are declared once, as
      ordinary Modula-3 in `RT0` (and `RTException`, `RTExFrame` for the
      `EA_`/`EF_` layouts): typecells, module and import info, procedure
      info, revelations, closures, exception descriptors, and the object
      header.  Runtime code reads them as fields.  The open-array dope
      (`OA_`) has no runtime declaration and stays the compiler's.
    - *The object header becomes a packed record again.*  From SRC
      Modula-3 to February 2022 `RT0.RefHeader` was a record of `BITS`
      fields: SRC's forwarded, typecode, weak, marka, markb and spare, with
      dirty and gray added in 2005 by the incremental and generational
      collector (`943ac04eea`, Tony).  #992 replaced it
      with a plain word and out-of-line accessors using literal bit
      positions (`Word.Extract (h.word, 1, 20)`), keeping the packed record
      only as an unused `RefHeaderBits`, so that one C bootstrap would serve
      both byte orders.  The packed record comes back as `RefHeader`;
      `RT0`'s accessors either go or become field reads that the C backend
      inlines.  Reason: it states the layout in Modula-3, runtime code reads
      `h.typecode` as an inline extract rather than a cross-unit call, and
      the declaration can be checked (below).
    - *Why this is safe for portable C.*  Packed-field lowering depends only
      on byte order, word size and `Allow_packed_byte_aligned` (FALSE for
      the C backend).  Checked 2026-11-21: the C the front end generates for
      reads and writes of the packed header is identical for ARM64_DARWIN,
      AMD64_DARWIN, AMD64_LINUX, ARM64_LINUX and AMD64_FREEBSD (narrow loads
      at fixed byte offsets, e.g. `UINT32` at 0 for `typecode`, `UINT8` at 2
      for `gray`).  Only big-endian targets differ.  They were out of
      scope when this was written; S390X_LINUX (#1627) has since brought
      one into scope, so the revert waited until the lowering handled them;
      the fix belonged there, not in the runtime source (D27).  Done
      2026-12-21 (D27, *Big-endian*): MSIRBuilder's packed fields follow
      the target's byte order as CG's do.
    - *Why `M3RT` stays.*  The compiler needs these layouts for every unit,
      including units that never import `RT0` (every unit has a module info
      and typecells; `RTHooks` does not import `RT0`) and while compiling
      `RT0` itself.  So `M3RT` cannot be derived from `RT0` on demand; it
      remains the compiler's working copy, used by the front end, the
      MSIR lowerings and (through D24's assert) the LLVM field tables.
      m3back and m3linker do not use it.
    - *The check.*  When the front end compiles `RT0`, and whenever it
      loads `RT0` while compiling another unit, it compares the layout it
      computes for `RT0`'s records with `M3RT`: each field's offset and
      size (bits for `RefHeader`), and each record's size.  A difference is
      a compile-time error naming the field.  Building m3core therefore
      fails on any drift, and a compiler whose `M3RT` has changed rejects an
      `RT0` that has not.  Optionally, a layout fingerprint in each module
      info, checked by `RTLinker` at startup, catches a program linked
      against an m3core built by a different compiler.
    - *Considered.*  A compiler-provided interface (`RTLayout`, like the
      built-in `Compiler`) exporting `M3RT`'s values as constants for the
      runtime to use.  It gives one source and real constants, but makes the
      runtime consume compiler constants instead of declaring its own
      structures, needs a bootstrap step (older compilers lack the
      interface), and is unnecessary once the header is a packed record
      again.  Kept in reserve for any value that cannot be stated as an
      `RT0` declaration.
    - *Cost.*  Reverting the header part of #992 in m3core, and the check
      in the front end (one procedure, run when `RT0` is compiled or loaded).
    - *Status (2026-12-22).*  Done: the authority (1) holds, the check (2)
      is in, and the header is a packed record again (3: master's #1802,
      carried into msir by the sync `fd6326b207`).
      - *The check* is m3front's `M3RTCheck`, called from
        `Module.TypeCheck` once the unit's declarations check without
        error, so it runs when `RT0` is compiled and whenever it is loaded
        as an import (once per compiler process, as the AST is cached).
        Its two tables, one line per field, are the contract: `RT0`'s
        ModuleInfo, ImportInfo, ProcInfo, Revelation, Typecell (and its
        alignment, `TC_ALIGN`), ObjectTypecell, ArrayTypecell,
        ProcedureClosure, ExceptionDesc, RaiseActivation and
        RefHeader against `MI_`, `II_`, `PI_`, `RV_`, `TC_`, `OTC_`,
        `ATC_`, `CL_`, `ED_`, `EA_` and `RH_`, each field's offset and size
        and each record's size; `TypeKind` and the builtin typecodes and
        `ClosureMarker` against M3RT's; and, when an `ex_frame` target
        compiles `RTExFrame`, its frames against `EF_`..`EF4_`, its
        `ScopeKind` against `HandlerClass` and its `Alloca_jmpbuf` against
        `Target`'s.  All in bits, for the target being compiled for.  An
        error reads, for example, `runtime layout differs from the
        compiler's (M3RT): RT0.Typecell.dataSize is at bit 320, but
        M3RT.TC_dataSize is 256` (with `dataSize` moved after `type_map`),
        at the field's declaration.
      - *Not checked, and why:* `OA_` (the compiler's own; `EX_`, with
        no runtime declaration and no user, was deleted 2026-12-21);
        `MUTEX_acquire`/`MUTEX_release` (methods of an object type in
        `MutexRep`, not a record); `TypeLink` and the brand record
        (no `M3RT` constants); `RefHeader`'s weak, marka, markb and spare
        (the runtime's own, with no `RH_` constants).  M3RT has no
        `RH_SIZE`; the header record is checked to be one word.  The `RH_`
        offsets are the front end's logical bit numbers, the same on every
        target; where a field lies in the header word is `M3RT.RH_shift`'s
        (point 3).
      - *Drift it found:* `M3RT.EF2_info`, a FinallyProc frame's third
        field, which `RTExFrame.PF2` does not declare and nothing reads or
        writes (msir builds no FinallyProc frames; master's Marker uses
        only `EF2_handler` and `EF2_frame`).  Removed; `EF2_SIZE` is now
        the size the runtime declares.
      - *m3core.h.*  Its C declarations of `RT0`'s records (Module,
        Import, Proc, Revelation, Typecell) are live again, as in Jay's
        #1773 on master (the same hunk, so the merge is clean), and
        static asserts check their offsets and sizes against an
        `M3RT_` transcription of `M3RT.Init`'s formulas in terms of
        `sizeof (INTEGER)` and `sizeof (ADDRESS)` (C11 `_Static_assert`,
        C++ `static_assert`, else `M3_STATIC_ASSERT`).  That is a second
        statement of the formulas; generating it from `M3RT` for the
        target (a driver builtin or option that m3core's m3makefile calls,
        written to a header in the build directory) would make it one, at
        the cost of a compiler-to-runtime build step that the cmake
        bootstrap and older compilers lack; not done.
      - *Point 3* (the header as a packed record again) is **done**
        (2026-12-22).  Master's #1802 (`61eb2b80cb`) reverted #992:
        `RT0.RefHeader` is the packed record, `RefHeaderBits` and `RT0`'s
        accessors are gone, and `M3RT.RH_shift (offset, size)` gives a
        field's position in the header word (its offset on a
        little-endian target, `W - offset - size` on a big-endian one).
        msir took it in the sync `fd6326b207`, which moved every msir site
        that reads or writes the header as a word to that rule:
        `Typecode.m3`'s MSIR path, `MSIRRuntime.TypeTest` (ISTYPE, NARROW,
        TYPECASE), MSIRToM3CG's and MSIRToC's `EmitTextLit`,
        `WriteBarrier` and `ReadBarrier`, and MSIRToLLVM's barriers and
        TEXT literal header (it refuses big-endian, but uses the one rule).
        It is `MSIRBuilder.FieldShift`'s rule with a one-word container.
        `M3RTCheck` checks `RefHeader` itself (above); `m3core.h` declares
        nothing for it, since no C reads the header.  On little-endian
        targets the compiler's output does not change.  msirv on
        AMD64_LINUX, msir `61cd397378` against the sync (`53489c5de2`),
        each built by its own compiler, C and MSIRObj: libm3 identical
        (760 and 466 files); m3core differs in the 9 units whose source
        #1802 and #1785 changed (RT0, RTAllocator, RTAllocStats,
        RTCollector, RTHeapMap, RTHeapRep, RTHeapStats, RTutils, RTStack),
        the 3 that see `RTHeapRep`'s new layout (RTHeapDebug, RTType,
        ThreadPThread) and its `.m3x` (40 of 761 C files, 25 of 473
        MSIRObj); m3front in the 4 units whose source changed (M3RTCheck,
        RefType, Typecode, and MSIRBuilder in line numbers only) and its
        `.m3x`.  The whole tree, C and gcc back ends: only the link
        information (`.m3x`, `.M3WEB`) of m3core, m3middle, m3front and
        msir, and cm3's `VersionCreated.c`.  S390X_LINUX on IBM's runner
        (msir CI run 50967012203): 611 tests, none failing, p457 among
        them.
        - *Trade-off accepted (Tony, on #1802).*  With the record, M3C
          reaches the header through both 32- and 64-bit containers, so a
          little-endian bootstrap's m3core is no longer consistent on a
          big-endian machine, which #992 had allowed.  No target is built
          that way: S390X is cross-bootstrapped per target from the commit
          under test, and #1301's portable bootstrap is 64-bit
          little-endian only (D27 point 3).
        - *Upgrading.*  An msir compiler from before `fd6326b207` cannot
          compile the new `RT0`: its `M3RTCheck` asks for `RefHeaderBits`.
          Start from a release (as CI and msirv do), or build the compiler
          packages before m3core.
- **D25. MSIR becomes the front end's only lowering; EH stays structured**
  (Tony, 2026-11-20).  The end state is m3front → MSIR only, with M3CG
  kept as the input to the existing backends (C, m3cc, IntLlvm*) and
  produced by an MSIR→M3CG lowering, so every node has one lowering and
  every target keeps working.  EH keeps the envelopes of D8/D20.
  - **Gap found.**  The envelope API exists (`NewTryExcept`,
    `NewTryFinally`, `BuildUnwindTo`, `BuildRetThroughEnvelope`,
    `BuildRaise`) but nothing uses it and `MSIRToLLVM` does not lower it.
    TryStmt, TryFinStmt and LockStmt build `invoke`/`landingpad`/`resume`
    and call `__cxa_get_exception_ptr` themselves, so the IR is committed
    to C++ EH before any backend sees it.  An MSIR→M3CG lowering could
    serve the `ex_stack` targets from that, but not `ex_frame` ones.
  - **Order** (revised 2026-11-20: the lowering comes before decoupling,
    and envelopes before the lowering).
    1. D22–D24.
    2. *Optional spike:* lower only procedures without TRY or LOCK to
       M3CG and push m3core through MSIR → M3CG → C.  Measures how much
       type information the C backend needs that MSIR lacks: `M3C`
       builds its C types from 19 `declare_*` methods (`declare_record`,
       `declare_field`, …) fed by m3front's type modules, which the
       lowering would have to regenerate from MSIR types.
    3. TRY/EXCEPT, TRY/FINALLY and LOCK onto EH scopes (D26), with
       `invoke`/`landingpad`/`resume` produced only in `MSIRToLLVM`; the
       verifier checks D8.  Done before the lowering so the lowering's
       EH is written once, for both `ex_stack` and `ex_frame`.
    4. MSIR→M3CG lowering in `m3-sys/msir`, run as a sibling of MSIRObj
       (CG walk discarded as now, MSIR lowered to M3CG for the C
       backend).  Validated with the ladder and m3tests, first on the
       `ex_stack` targets, then `ex_frame` ones.  Checks are behavioural
       (m3tests, bootstrap fixpoint), not diffs against direct CG
       output.  A failure in both MSIR backends points at MSIR or the
       front end; in one only, at that lowering.
    5. Decouple (O17): an MSIR-only driver walk (A), link information in
       a backend-neutral pass (B), skip the discarded CG work (C).
       Checked against both MSIR backends.
    5a. *Fix the reference* (Tony, 2026-11-29).  Just before step 6, merge
       master into msir and tag that merge's master parent `pre-msir`:
       until step 9 master has no MSIR, so it is the CG front end other
       maintainers know, and the tag keeps that commit nameable after msir
       merges.  It is the reference for step 8 and for the CG → MSIR guide.
       Also list msir's own
       changes to shared front-end code that are not part of the CG → MSIR
       translation (for example `Variable.cgInitDone` and
       `DoneAtDeclaration`, which msir added to the CG walk), so step 8
       reviews them as deliberate changes rather than finding them in the
       diff.  The list, against `753598ad48` (master as of #1467), is
       *Step 5a: msir's changes to shared front-end code* below.
       **Done (2026-11-29):** master merged into msir (`53457b9a74`), and its
       master parent `753598ad48` tagged `pre-msir`.
    6. Make MSIR → M3CG the default; delete the per-node CG methods
       (`compile`, `prep*`, `compileLV`, `compileBR`).  With them go the CG-only
       initialization routines (`Variable.LangInit`, `UserInit`,
       `ForceInit`, `Scope.InitValues`), the CG walk's deferral of a default
       value that an explicit initializer will overwrite (`initPending`;
       the MSIR walk makes the same economy, see *Initialization
       economy* in the 6b.2 plan below), and the
       flag that tells the CG walk's setting of `initDone` from a
       declaration's (`Variable.cgInitDone`, `DoneAtDeclaration`):
       `initDone` then means initialized at declaration only.  *Revised
       (Tony, 2026-12-19):* `initDone` means what it does on master, set at
       declaration and by `LangInit`/`UserInit` when they have initialized
       the variable; the MSIR walk's own flags (`msirInitDone`,
       `msirLangDone`), which existed only because two walks shared the
       nodes, fold into it, and `DoneAtDeclaration` goes (step 7).
       Step 6 runs in two parts: 6a makes MSIR → M3CG the default with the CG
       walk kept as a fallback (`@M3msircgstrict` makes a fallback fatal),
       and 6b deletes the CG walk once B52–B56 from the *CG coverage audit
       (2026-11-29)* are closed.

       6b runs in stages, each built and tested on its own (m3tests on
       C, integrated and gcc; the self-build; CI), so a regression points at
       one stage:
       - *6b.1, the walk off.*  Under MSIR → M3CG the front end's M3CG
         stream goes to `M3CG_DoNothing`, as in MSIRObj mode (whose
         rehearsal, 2026-11-29, showed MSIR takes nothing from the walk),
         instead of being recorded for a fallback.  A unit MSIRToM3CG
         cannot lower, an abandoned procedure and a module the verifier
         rejects are errors (`MSIREmit.Authoritative`), and
         `@M3msircgstrict` and `@M3msircgskip` go.  `@M3nomsircg`, the
         walk without MSIR, stays until 6b.2 as the reference.
       - *6b.2, the per-node CG methods.*  `@M3nomsircg` goes, and with it
         `compile`, `prep*`, `compileLV`, `compileBR` and their callers,
         directory by directory, then the CG-only initialization listed
         above (`LangInit`, `UserInit`, `ForceInit`, `Scope.InitValues`,
         `initPending`, `cgInitDone`/`DoneAtDeclaration`).
       - *6b.3, the module-level CG work* (O17 (C)): global data segments,
         typecell declarations in the types' `compile` methods, revelation
         and coverage tables, `ProcBody`'s procedure information,
         `GenGlobalMap`, the CG half of `GenLinkerInfo`.  The link notes
         (O17 (B)) stay, made by backend-neutral code; `Value.Declare`
         keeps the version stamp and loses the CG import.
       - *6b.4, the front end without M3CG.*  `M3Front` no longer takes an
         `M3CG.T`, `misc/CG.m3` goes, and the driver hands each unit's MSIR
         module to MSIRToM3CG or MSIRToLLVM.
    7. Rename the MSIR procedures and methods to the generic names the
       CG path frees: `compileMSIR` → `compile`, `InitTypecellMSIR` →
       `InitTypecell`, `Type.InitValueMSIR` → `Type.InitValue`, and so
       on for every `xxxMSIR`/`xxx_MSIR` name in the front end.  Done
       only after step 6, as one mechanical rename with no behaviour
       change.  So an MSIR name that stands for a CG-path one is that
       name plus the suffix (or the `msir` prefix, for a field), and the
       rename lands on master's name: `ForceInitMSIR` and
       `msirInitPending` (task #40) for `ForceInit` and `initPending`.
       A sweep of the front end's MSIR names against `pre-msir`
       (2026-12-07) renamed the rest that would not: `CrashMSIR`
       (`AssertStmt.Crash`), `GenGlobalMapMSIR` (`Variable.GenGlobalMap`),
       ArrayExpr's `CompileMSIR_MSIR`/`LValueMSIR_MSIR`, and RefType's
       `TypecellMSIR`/`TypeDescMSIR` as `TypecellAddrMSIR`/
       `TypecellDescMSIR` (`Typecell` is an interface RefType imports, and
       master's `TypeDesc` is the pickle type description); Variable's
       `lang_init_msir`/`user_init_msir` bind `LangInitMSIR`/`UserInitMSIR`
       directly, as master binds `LangInit`/`UserInit`.  The 2026-12-07
       exception, that the lvalue family keep `LValue` where master says
       `LV`, is withdrawn (Tony, 2026-12-18): it takes master's names too
       (`compileLV`, `CompileLV`, `CompilerLV`, and `Expr.CompileLValue`,
       which is master's).  The sweep missed the global-declaration
       family (2026-12-13): `Constant.DeclareGlobalMSIR`,
       `Variable.DeclareGlobalMSIR` and `Module.DeclareGlobalsMSIR`, whose
       suffixless names would have collided with or misread as master's
       (`Constant.DeclareGlobal`, `DeclareGlobalData`).  **Done
       (2026-12-13, #69):** the three are gone.  MSIR declarations go
       through the `declare` methods, as master's do (D23's status,
       step 1); what each method has to emit is an object of its own
       module's (`Variable.EmitGlobal` and the others, private), so no
       exported name stands for part of master's `Declarer`, and master's
       names keep their meaning.

       **Done for the names with a master counterpart (2026-12-18,
       branch `msir-rename7`, four commits).**  A name was renamed when
       `pre-msir` has its counterpart, in the same role, under a name now
       free (69 names, and `LValueMSIR` in the ten modules where master has
       `CompileLV`):
       - node methods: `compile`, `compileLV`, `genLiteral`, `NoLiteral`;
         each node module's `Compile`, `CompileLV` and `GenLiteral`, the
         builtins' per-operation procedures as master's `Compile`,
         `CompileL`, `CompileR`; `Expr.CompileLValue`; CallExpr's
         `Compiler`, `CompilerLV` and MethodList's `compiler`, `compilerLV`;
       - initialization: `lang_init`, `user_init`, `LangInit`, `UserInit`,
         `ForceInit`, `initPending`, `Scope.InitValues`, Tracer's `apply`
         with `DoTrace` and `EmitPending`, `Variable.CopyOpenArray`,
         `Variable.GenGlobalMap`, Module's `EmitDecl` and `EmitBody`;
       - types: `initValue`, `InitToZeros`, `GenInit`, `Type.InitValue`,
         `Type.Zero`, `InitTypecell`, `TypecellAddr`, `TypecellDesc`,
         `GenInitProc`, `GenLinkProc`;
       - the rest: `AssertStmt.Crash`, `DebugStmt.EmitDebug`,
         `Marker.EmitExit`, `Marker.EmitReturn`, `AssignStmt.EmitRTCheck`,
         `CheckExpr.EmitChecks`, `Formal.EmitArg`, `Narrow.Emit`,
         `DivExpr.CompileWrapped`, `BitSize.DoCompile`, New's `GenObject`,
         `GenOpaque`, `GenOpenArray`, `GenRef`, Coverage's `CountLine`,
         `CountProcedure`, `GenerateTables`, `tbl`, `lines_offset`.

       The compiler's output did not change: the renamed compiler and the
       one before it build m3core through cm3 (13 packages, C and MSIRObj)
       to the same `.cpp`, `.mb`, `.ib`, `.msir`, `.m3x`, `.mx` and
       `.M3WEB`, but for paths and build stamps.

       **The rest (Tony, 2026-12-19).**  Of the names left open, Tony
       took the recommendations:
       - the suffix goes from the names with no master counterpart: the
         bitLoc family (`bitLoc`, `Expr.BitLoc`, `NoBitLoc`,
         `CompilerBitLoc`), the describe family (`describe`,
         `Type.Describe`, `DescribeHeld`, `NoDescription`; RefType's and
         ObjectType's typecell `Describe` became `DescribeTypecell`), the
         lvalue names master lacks (`Expr.HeapLValue`,
         `ArrayExpr.OpenLValue`, `NotLValue`, and `CompileLV` in UserProc,
         NilChkExpr, TextExpr and ConsExpr), the defaults `NoCompile` and
         Tracer's `NoOp`, and 82 helpers (ArrayExpr's `ConstEltMSIR` as
         `ConstEltValue`, `ConstElt` being taken);
       - CallExpr's compilers are `NewMethodList` parameters again, as on
         master (`compiler`, `compilerLV`, and a defaulted `compilerBitLoc`);
       - TryStmt has one `PushHandler (actSlot := NIL)`, without the CG
         parameters; TryStmt.i3, Swap.mg and Fence.mg lose their `M3CG`
         import;
       - Coverage's `ProcHead` has one `offset`;
       - `checkUseFailure` is the method that emits the fault, as master's
         generated the runtime actions; the check-time test that had kept
         the name is `useCanSucceed`;
       - `Type.GenCellsMSIR` is `GenOwnCells`;
       - Variable has one `initDone`, as on master: `msirInitDone` and
         `msirLangDone`, which separated the two walks' settings, and
         `DoneAtDeclaration` go (see step 6).

       `Procedure.GenBodyMSIR` went with D29's nested-procedure
       convergence (2026-12-19, `b8c96fa7b2`).  The compiler's output is unchanged by these too (13
       packages, C and MSIRObj).

       Kept: names in which MSIR says what a thing is: locals and fields
       holding MSIR types, values, procedures or blocks (`msirT`,
       `eltMsirT`, `msirProc`, `msirActSlot`, Marker's `msirExit`,
       `msirElse` and `msirScope`), conversions to MSIR
       (`Procedure.CapturesMSIR`, `ToMSIR`, `RecordType.FieldsMSIR`,
       `Type.ScalarStorageMSIR`, `QualifyExpr.ArgsMSIR`, `IsPtrMSIR`) and
       lambda lifting's `PreRegisterScopeCapturesMSIR`.
    8. *Post-excise alignment review* (Tony, 2026-11-29).  The point is to
       minimize the shock to maintainers who know the front end through
       `Compile`, `Prep` and CG: the move should read as a translation, not
       a rewrite.  After step 7, against `pre-msir` (step 5a):
       - *Inventory.*  For each AST node and statement, its CG path on
         master (`Prep`, `Compile`, `CompileLV`, `CompileBR`, and the CG
         operations it emits) against its MSIR path (the emitting method and
         the MSIR ops), and every point where they differ: order of
         evaluation and side effects, the `Prep`/`Compile` split, where
         range, NIL and overflow checks are emitted, runtime hooks and
         `RuntimeError` codes, temporaries.  This extends D29's divergence
         table from architecture to every node.  Master stays readable, so
         this need not be done while msir still has both paths.

       Then review the MSIR passes against the inventory, for:
       - *placement and naming*: each node's lowering in the module that
         held its `Compile`, as a node method (the MSIR builder stays
         node-agnostic);
       - *responsibilities*: the same `Prep`/`Compile` division, order of
         evaluation, and points where checks are emitted, or a recorded
         reason for each difference;
       - *vocabulary*: for each CG concept that disappears (the stack
         machine, `Force`, temporaries, `Val`/`Var`), what replaces it,
         stated where a reader of the old code would look;
       - *runtime contracts*: the same hooks, `RuntimeError` codes and M3RT
         layouts, so the runtime sees no change.

       Behavioural parity is not re-argued here: it rests on m3tests on
       every CI target, the bootstrap fixpoint, and the MSIR → M3CG ladder
       jobs.  The changes listed in step 5a are reviewed on their own
       merits.  Deliverables:
       - fixes for unrecorded divergences;
       - a "from CG to MSIR" guide for maintainers (each familiar CG idiom,
         where it lives now and what it looks like), linked from
         CONTRIBUTING.md;
       - the front end's documentation, deferred from the 2026-11-27 module
         review until there is one front end to describe: an overview at the
         head of each front-end interface the review touches and a section
         map in the large implementations, as `m3-sys/msir` has, describing
         the MSIR-only front end under its final (step 7) names, together
         with the review's deferred items that wait for D25 (item 8,
         MSIRBuilder's front-end decisions, is done: D23).

       Reading the code node by node serves the review and the
       documentation at once.  The review is done by at least one
       maintainer other than the author, ideally Rodney Bates, who knows
       the CG layer best (CONTRIBUTING item 7), and covers the
       documentation too, before MSIR is proposed for master.
    9. *Merge msir into master* (Tony, 2026-11-29).
       - *Before:* steps 1–8 done, including the review by someone other
         than the author.  Every master CI target passes through MSIR:
         the `ex_stack` targets through MSIRToLLVM and MSIRToM3CG, and the
         32-bit and Windows targets through MSIRToM3CG, including AMD64_NT
         and AMD64_MINGW (each run once on a Windows VM, 2026-11-29; neither
         is a CI job yet) and the gated Windows known-failures lists.
         *Status (2026-12-20, branch `msir-ci-targets`):* `msir.yml` runs
         every target and back end master's CI runs, through master's own
         workflows (see the *CI: master's targets through MSIR* row of the
         status table).  All pass but S390X_LINUX (MSIR's little-endian
         packed-field bytes on a big-endian target; fixed on msir
         2026-12-21, D27 *Big-endian*); AMD64_NT and ARM64_NT
         (cm3's stack on Windows, from MSIRToM3CG's frame sizes) pass since
         MSIRToM3CG's slot reuse (2026-12-21, branch `msir-stack`, run
         50655649508), with exactly their known failures.  The Windows jobs
         are still advisory, as on master; with these lists they could gate.
       - *The merge:* a merge commit, not a squash.  This document cites
         msir commits by hash (the review bug batch `4a1fc240e0`, the D31
         deletions `aa912bbb1c`, the progress entries), and a squash would
         leave those pointing at commits that are not on master; it would
         also collapse msir's reviewable history into one commit.
         `pre-msir` is tagged before the merge (step 5a).
       - *After:* new bootstraps and a release, since the bootstrap's
         pre-translated C then comes from the MSIR path, so that CI and
         users start from an MSIR-built compiler; and an announcement
         (m3devel and a Discussion) pointing to the CG → MSIR guide.
       - *Version plan* (Tony, 2026-12-09):
         - *d5.12.x:* maintenance releases on master until msir lands.
         - *d5.13.0:* the first release with msir on master.
           - It is link-incompatible with d5.12, so every library must be
             rebuilt, and version stamps enforce that.  The reasons:
             - the reserved-slot removal changes VAR stamps (6b.3);
             - the CONST and EXCEPT fingerprints drop their offsets;
             - the large-result convention changes on the gcc path
               (contract item 4);
             - the `m3_abi_msir` guard moves to v2.
           - The release notes must say "rebuild everything; units from
             d5.12 do not link".
           - Upgrading is still from a bootstrap.
         - *6.0.0:* at O23, when MSIRToLLVM is the preferred back end on
           the main targets and the one-ABI contract (*Goal: one ABI per
           target*) is complete.  That means the per-target EH model, the
           m3linker EH-model check, and the mixed-link test passing.
           - This is also when to decide whether to drop the "d" prefix.
             If it is dropped, the tag and `CM3VERSIONNUM` become `6.0.0`
             and `060000`.
           - Before that, check the scripts that parse the version, and
             Victor's variant tags.
- Clutter (session transcripts, a test binary, editor backups) removed in
  `77a724b298`.

- **D26. Exception scopes: a flat CFG with a per-block EH scope**
  (proposed 2026-11-21, for review; D25 step 3).  Replaces the unused
  envelope API (`NewTryExcept`, `NewTryFinally`), whose single-block body
  cannot hold a TRY body, with a representation that keeps D20's flat CFG.
  - **Representation.**  A procedure keeps its flat list of blocks.  It also
    has a tree of *EH scopes*; every block belongs to exactly one scope (the
    procedure's root scope if no TRY encloses it).  Scope kinds:
    - `Except` (TRY/EXCEPT) and `Finally` (TRY/FINALLY, LOCK) are
      *protected*: an exception raised in their blocks is handled by them.
      An `Except` scope lists its handlers, each an exception (an
      `ExcDesc`) or ELSE, and the entry of the handler's code.  A `Finally`
      scope has the entry of its FINALLY code.
    - `Handler` and `FinallyCode` hold a handler's or a FINALLY's code.
      They are not protected by their own TRY: their parent is the TRY
      scope's parent, and they name the TRY scope as their *owner*.  They
      exist so the lowering knows where that code ends (amended
      2026-11-21): under `ex_stack` every way out of handler code must call
      `__cxa_end_catch`, and FINALLY code ends by resuming what entered it.

    A handler's entry block takes the exception's argument as its one
    parameter when the handler uses it (a handler naming several exceptions
    binds the argument only if they share its type).  Nothing is nested in storage, so
    passes that walk blocks are unchanged; the scope tree is consulted only
    where EH matters.
  - **Control (D8).**  An edge whose target is in the same scope, or enters
    a child `Except`/`Finally` scope through its entry, is an ordinary
    `br`/`cond_br`.  `Handler` and `FinallyCode` scopes are entered only by
    the EH mechanism, never by a branch.  Any other edge leaves one or more
    scopes and must be explicit: `unwind_to target(args)` (EXIT, normal
    completion, a handler finishing) or `ret_through_envelope v` (RETURN).
    This holds for normal completion of a TRY/EXCEPT too.  Under `ex_stack`
    leaving an `Except` scope needs no code, but under `ex_frame` it pops
    the scope's setjmp frame, so the exit must be visible to the lowering.
  - **Raising.**  `raise exc, arg` is a terminator; the lowering calls the
    runtime's raise hook (`RTHooks.RaiseEx` today).  Calls in protected
    blocks stay plain `call` / `call_indirect`: the lowering decides which
    may raise.  D10's `raises` attribute covers direct calls only, so in
    practice every call in a protected block is treated as possibly raising
    (indirect calls, methods and runtime hooks such as `ReportFault`, which
    raises runtime errors), as today.  A fault that is not a call (a signal
    converted to an exception) is not covered, by this or by either current
    backend.
  - **FINALLY.**  The front end emits the FINALLY code once, in a
    `FinallyCode` scope.  Each lowering chooses between duplicating it per
    exit path (D9) and dispatching on a selector; MSIRToLLVM keeps today's
    selector scheme.  Semantics the lowering must keep:
    - FINALLY runs on normal completion, on every explicit exit leaving the
      protected scope, and on an exception propagating out of it;
    - the FINALLY code finishes with `end_finally`, which resumes the
      outcome that entered it: the exit continues, the RETURN returns, or
      the exception is re-raised;
    - if the FINALLY code itself leaves by `unwind_to`,
      `ret_through_envelope` or `raise`, that outcome *replaces* the pending
      one.
  - **Language rules stay in the front end** (amended 2026-11-21).  MSIR's
    scopes are mechanism: protection, handlers chosen by exception identity
    or ELSE, FINALLY with resumption, explicit exits.  What Modula-3 means
    is expressed with them by the front end.  In particular EXIT and RETURN
    are exceptions in Modula-3, so EXCEPT ELSE catches them: inside the
    protected blocks of a TRY with an ELSE, the front end compiles EXIT and
    RETURN as `unwind_to` the ELSE code, and the exception path reaches the
    same code through the ELSE handler.  MSIR has no rule for it.
  - **LOCK.**  The front end emits the acquire, then a `Finally` scope whose
    FINALLY code releases the mutex.  No new op.
  - **RAISES checking.**  A procedure whose RAISES clause excludes some
    exceptions must turn any other into a `BlockedException` runtime error.
    That stays a procedure attribute (`ProcSetRaises`, D10), and each
    lowering generates what its scheme needs, as CG's `StartRaises` does
    (`ex_frame`: a `RaisesNone` or `Raises` frame; `ex_stack`: only the
    frame save CG emits today).
  - **Exception arguments.**  `ExcDesc` gains the argument's MSIR type (NIL
    if none), so the verifier can check a handler's block parameter and
    the lowering knows whether the activation carries the argument by value
    or by reference.
  - **The C++ EH logic moves into MSIRToLLVM verbatim.**  The front end's
    current `TryStmt`, `TryFinStmt` and `LockStmt` MSIR code builds
    catch-all landing pads (not cleanups, so phase 1 of the Itanium search
    stops in this frame), only peeks at the activation without
    `__cxa_begin_catch`, and re-raises through `ResumeRaiseEx`.  Each of
    those choices fixed a failing test (p004, p140); the lowering must copy
    them unchanged, checked against the EH m3tests before anything else
    changes.  *Amended 2026-12-16 (#1637):* a Finally scope's pad is now
    a cleanup unless the exception is caught in the frame anyway, and its
    FINALLY code ends in `resume`; see A4.
  - **Verifier.**  Checks that the scope tree is well formed (handlers and
    FINALLY entries in `Handler`/`FinallyCode` scopes owned by their TRY),
    D8 as above, `end_finally` only in `FinallyCode`, and that handler
    parameters match their exceptions' argument types.  The ops only the
    EH pass produces (`invoke`, `landingpad`, `extractvalue`, `resume`) are
    rejected in MSIR that has not been through it.
  - **The EH pass** (the middle course, 2026-11-21).  MSIRToLLVM first runs
    an MSIR-to-MSIR pass that rewrites scopes into today's
    invoke/landing-pad form, carrying the front end's current EH code over
    as builder calls; its output can still be printed and verified.  Once
    the EH tests are stable, folding it into MSIRToLLVM's text emission
    (and deleting those ops from MSIR) can be decided.
  - **Order.**  (1) MSIR API, printer and verifier; (2) MSIRToLLVM lowering
    of scopes, reproducing today's output semantics; (3) TryStmt,
    TryFinStmt, LockStmt, ReturnStmt and ExitStmt emit scopes (ladder,
    m3tests under MSIRObj); (4) MSIRToM3CG lowers scopes, first CG's
    `ex_stack` scheme, then `ex_frame`.
  - **Why ex_frame still matters.**  If every C-backend target moves to
    `ex_stack` (Discussion #1266), `ex_frame` remains for the M3CG consumers
    that have no invoke: m3cc and the integrated x86 backend, which are
    what MSIR→M3CG would feed.
  - **Added while implementing** (2026-11-21):
    - `handler.activation` yields the activation record of the exception
      being handled by the nearest enclosing handler code
      (`Compiler.ThisException`); the verifier allows it only there.
      *Amended 2026-12-16:* FINALLY code counts as handler code, as the
      front end's check (`TryFinStmt.Check` pushes a handler) and
      `Compiler.i3` ("inside an active TRY-FINALLY or TRY-EXCEPT handler")
      already said.  Until then the check passed, the verifier rejected
      the call, and the lowering crashed (`HandlerOwner` was NIL).  In
      FINALLY code `handler.activation` is the activation that entered it
      if an exception did, and NIL otherwise: both lowerings test the
      scope's selector for `Sel_Exc` (`MSIREHPlan.HandlerOwner` now
      returns the Finally scope for FINALLY code).  Master under
      `ex_stack` returns NIL after normal completion and the activation
      after an exception, as MSIR does, but after EXIT or RETURN it
      returns `Marker`'s outcome codes -2 and -1 as addresses, which are
      not the `RT0.ActivationPtr` the interface promises; under
      `ex_frame` (`TryFinStmt.Compile3`) it returns the frame's info
      field, never NIL, whose `exception` word is NIL, one of those
      codes, or the exception.  MSIR gives NIL for every entry that is not an exception,
      on both models (p448).
      *Amended 2026-12-16 (ELSE):* an ELSE clause's code is not in its
      Handler scope (EXIT and RETURN in the TRY body reach it too, below),
      so `handler.activation` there failed the verifier as it had in
      FINALLY code.  The front end now gives the ELSE code a slot (an
      alloca in the TRY body, NIL on entry) that the ELSE handler sets to
      its `handler.activation`; `Compiler.ThisException` in the ELSE code
      loads it, so it is the exception's activation, or NIL after EXIT or
      RETURN.  The front end's handler stack (`TryStmt.PushHandlerMSIR`,
      pushed around handler, FINALLY and ELSE code as master's `Compile`
      pushes it) says which applies: the nearest handler, FINALLY or ELSE
      code decides.  Not a block parameter: MSIRToLLVM does not lower
      block parameters other than a handler entry's.  The master fix for
      #1751 gives the same results there (p449, p450 on both trees).
    - `ExcDesc` records whether the raise passes the argument by reference
      (the front end's `Exceptionz.ArgByReference`), so the lowering reads
      the argument word correctly without recomputing the convention.
    - A module records the runtime's re-raise hook (`ResumeRaiseEx`), set by
      `MSIREmit` when any procedure has scopes.
    - Within a protected body of a TRY with an ELSE, the front end routes
      EXIT and RETURN to the ELSE code (`MSIRBuilder.PushElseFrame`); the
      ELSE handler's own code just leaves for the same ELSE code, so the ELSE
      body runs after `__cxa_end_catch` under `ex_stack`.
  - **The activation a landing pad keeps** (2026-12-16, with master's
    #1747 in its "option 2" form, which fixes #1745).  Under `ex_stack`
    `RTExStack.Raise` throws the address of a heap copy of the activation,
    one per raise.  The runtime keeps that copy, and the argument it may
    hold the only reference to, alive only from the throw to the landing
    pad: a per-thread raising slot (`RTThread.MyRaising`), which the
    collector scans as an ambiguous root, and which the thread's next raise
    overwrites.  `ResumeRaise` throws the copy it is given again, with no
    allocation.  So a pad whose code resumes the activation after
    Modula-3 code has run keeps two words in the frame, which the
    collector scans: the thrown address (which pins the copy) and the
    argument; and it stores the argument back into the activation before
    the resume.  That store is the later use that keeps the frame's copy of
    the argument live: without it the C compiler (or LLVM) deletes the
    pad's store as dead, since the slot's address never escapes.  Master's
    front end does this in `Marker.CatchActivation` and `LoadCaught`
    (`info` is two words); MSIR's front end emits no pads, so the
    lowerings do it:
    - *Which pads.*  A Finally scope's (FINALLY and LOCK: `end_finally`
      resumes after the FINALLY code) and the RAISES check's
      (`RTHooks.CheckRaises` is Modula-3 code).  MSIREH keeps the two
      words in allocas (`actSlot`, `argSlot`), or for the RAISES pad in
      SSA values live across the call; MSIRToM3CG in two locals (`act`,
      `arg`; `raisesAct`, `raisesArg`).  The store-back precedes
      `ResumeRaiseEx`.  `ex_frame` is unchanged: there the activation is
      the frame's own.
    - *A TRY-EXCEPT pad keeps nothing.*  It reads all it needs before any
      Modula-3 code runs: the exception's uid, and the argument, which goes
      into the handler's parameter, a frame slot.  An unmatched exception
      is re-raised at once (`ResumeRaiseEx`, which records it in the slot
      again).  `handler.activation` (`Compiler.ThisException`) is the heap
      copy, as on master; in a handler that binds no argument nothing keeps
      the argument alive once the handler raises and handles one of its
      own, also as on master.
    - *A cleanup pad (#1637, A4).*  It continues the exception with
      `resume`, not `ResumeRaiseEx`, so it keeps the same two words and
      stores the argument back before the `resume`.  It reads the thrown
      address from the C++ exception, as the catches do, but only for a
      C++ exception: a foreign unwind (for example a forced unwind) also
      runs cleanups, and its header is not ours, so its two words are NIL.
      A C++ exception of another type, thrown through Modula-3 FINALLY
      code, would be taken for ours; that was never supported (before
      #1637 it skipped the FINALLY code), and the Modula-3 personality
      (O22) will tell them apart.
    - *Retired.*  The first version of this (3ecd34bde4, written against
      #1747's first form) copied the whole `RaiseActivation` into the frame
      at each pad that needed it, with `MSIREHPlan.ActivationType` and
      `CopiesActivation`; it never reached msir, and both are gone.
  - *Why a copy at all: SRC did without one* (2026-12-16).  SRC 3.6's own
    `ex_stack` (ALPHA_OSF, DS3100; `m3core/src/runtime/ex_stack/RTException.m3`)
    had no in-flight window, no copy and no allocation, and cost nothing
    on entry to a TRY.  The compiler emitted a per-module table of PC
    ranges, one `RTExRep.Scope` per TRY, TRY-FINALLY, LOCK and RAISES
    scope, each with the **frame offset of its `info`**.  `Raise`
    searched the stack against those tables first; on finding the
    handler, `InvokeHandler` wrote the exception and the argument
    straight into that frame (`p := f.sp + s.offset; p.exception := en;
    p.arg := arg`), then unwound to it.  `info` was two words
    (`RTExRep.ExceptionInfo`), written only by the runtime, so nothing
    initialised it on entry.  The collector saw the argument in the
    handler's frame before any frame was popped.
    - *Why master's M3C can't do that.*  Under C++ exceptions the C++
      runtime picks the handler, and our runtime never learns its frame,
      so the activation must travel in the thrown object and be kept
      alive until a pad takes it: the raising slot and the heap copy
      above.  SRC's tables need a PC range per scope, which portable C
      can't give (label addresses are a GCC extension; MSVC has none),
      which is why CM3 stopped emitting them (`Marker.EmitScopeTable`).
    - *What master chose, and why* (Tony, 2026-12-16).  #1747 as first
      built copied the whole `RaiseActivation` into every pad's `info`.
      M3C zero-initialises every struct local (`={0}`), so that 80-byte
      `info` was zeroed on every entry to a TRY, TRY-FINALLY or LOCK:
      +0.57 ns per TRY-EXCEPT entry at `-O2` on AMD64_LINUX, and +1.6 ns
      in ARM64_DARWIN's default (unoptimised) build, with a stack-protector
      canary on Ubuntu besides.  Option 2 (a two-word `info`: the thrown
      address and the argument; the per-raise heap copy kept for good;
      the store-back before a resume) compiles at `-O2` to the same
      machine code as master had before #1745, on AMD64_LINUX (g++) and
      ARM64_DARWIN (clang).  Master took option 2.
    - *What that means for msir.*  msir follows master's runtime contract
      exactly (the m3core part is master's, byte for byte) and its pads
      keep the same two words, so M3C code from master's front end,
      MSIRToM3CG and MSIRToLLVM code mix in one program.  MSIR keeps them
      only at the pads that resume (above), where master keeps them at
      every pad.  The per-raise allocation stays until the personality
      below.
    - *The end state does what SRC did.*  A Modula-3 personality (O22)
      runs in each frame during the search and, from the LSDA, knows the
      handler's frame.  It can deposit the exception and the argument
      into a slot of that frame at a fixed offset, as `InvokeHandler`
      did, before the cleanup phase pops anything.  The raising slot, the
      per-raise allocation and the pads' two words then go.  The LLVM
      path gets SRC's costs; M3C keeps the heap copy for as long as it
      uses C++ exceptions.
  - **Considered and rejected:** nested regions (envelopes holding block
    lists), the first draft of this decision.  Tree-shaped storage
    contradicts D20 and would force every block-walking pass to recurse.

- **D27. C is a lowering, not the definition of Modula-3** (Tony,
  2026-11-21).  The language's semantics belong to the report, the front
  end and MSIR.  The C backend, and any portable C distribution, are
  lowerings that must implement those semantics, not shape them.
  - **Why.**  C has been defining Modula-3 by default:
    - `ROUND` took the C library's tie-breaking (halves away from zero)
      against the report's `FloatMode.RoundDefault` (NearestElseEven) in
      both backends built on C-family runtimes: the C backend (`round()`)
      and the gcc backend (`lround`, earlier `TRUNC (x +/- 0.5)`).  The
      integrated x86 backend (x87 round-to-nearest-even before `FISTP`) and
      MSIR's LLVM path (`llvm.roundeven`) followed the report.  Both fixed
      in #1281.
    - `EXTENDED` is whatever C type a platform has: `_Float128` on
      AMD64_LINUX, `double` elsewhere.
    - Exceptions under `ex_stack` are C++ exceptions (`throw _M3Exc`), and
      MSIR's LLVM path uses `__gxx_personality_v0`.  A backend that cannot
      emit C++ `try` (the integrated x86 backend) cannot use `ex_stack`.
    - Runtime source bends to C's limits: object-header bitfields became
      `Word` operations behind out-of-line `RT0` procedures (#992; undone by
      #1802, 2026-12-22), so every header test in the collector's loops was
      a cross-unit call the C backend cannot inline; interfaces avoid data
      (for `dllimport`); platform constants become calls, so they cannot be
      CASE labels or be folded.
    - Proposals for one portable C bootstrap would make the generated C
      the canonical form, so every feature would be judged by whether it
      survives as portable C.
  - **Decision.**
    1. *Semantics.*  The report decides; where it leaves a choice, a
       D-entry here does.  C helpers (`m3_round` and the like) implement
       those semantics.  A disagreement between backends is a bug in the
       one that departs from the report.
    2. *Runtime source is written for Modula-3.*  C interop and platform
       specifics (Mach thread primitives on Darwin, signals on Linux, OS
       structs and constants) live in thin `#ifdef`'d C files behind
       interfaces that are the same on every platform.  A change that costs
       Modula-3 expressiveness or performance only for the sake of C
       portability needs a measured case, and a hot-path abstraction must
       stay inlinable (defined in the unit that uses it, or `static inline`
       in `m3core.h`).
    3. *The bootstrap is an artifact, not a design driver.*  Per-target
       bootstrap tarballs built by CI are an acceptable cost.  If one
       portable artifact is wanted, it is generated from MSIR by a lowering,
       so C's limits stay in that lowering.  A portable bootstrap fixes the
       generated code's target parameters (64-bit, little-endian, one
       `EXTENDED` size, C++ EH); a target's native rebuild then uses its own.
    4. *Layout has one source* (D24, amended).  The runtime's structures,
       the object header included, are declared in Modula-3 in `RT0`; the
       compiler's `M3RT` copy is checked against them, rather than the bit
       positions being duplicated by hand.
  - **Longer term, not scheduled.**  An EH personality owned by Modula-3
    (its own unwinder personality and tables, not C++'s) would separate
    exceptions from the C++ runtime.  A portable IR bootstrap would need
    MSIR with symbolic, target-neutral layout; today the front end resolves
    sizes before building MSIR, so MSIR is per-target like the C it
    replaces.
  - **Big-endian: done (on msir 2026-12-21).**  msir
    assembled a packed field's bytes little-endian whatever the target
    (`ExtractRawBits`, `InsertBitField`, `PackConstBits` and the rest of
    MSIRBuilder's bit-field code), while a field of whole bytes at a byte
    offset is read and written with a natural load or store.  On
    S390X_LINUX the two disagreed: `NEW (Mx.Revelation, lhs := ...)`
    wrote m3linker's `BITS 32 FOR` `Mx.TypeName` a byte at a time, MxOut
    read it back with a 32-bit load, the bootstrap's link info had its O,
    R, r and most Q records byte-reversed, and the bootstrap cm3 stopped
    in m3core with "missing opaque object info".  The fix is in the
    lowering, as this note asked, and follows master's CG exactly (`Load`,
    `Load_indirect`, `Store`, `AdvanceInit` and `Init_int` on
    `Target.endian`; #1627, #1629):
    - *The convention.*  The front end's packed offsets are logical bit
      numbers, the same on every target; logical bit k is in byte k DIV 8.
      On a little-endian target it is bit k MOD 8 of that byte, counted
      from the least significant, and a field's least significant bit
      comes first; on a big-endian target it is bit 7 - k MOD 8, and a
      field's most significant bit comes first (CG's `extract` at
      `size - offset - width` in a container of `size` bits).  That is one
      stream of bits through memory, so a field is the same bits read from
      the bytes it lies in, as MSIRBuilder reads it, or from a whole word
      around it, as CG reads it; and a field of whole bytes at a byte
      offset is what a natural load or store of those bytes gives, on
      either byte order.  A record or array value in a packed field is its
      bytes, byte j at the field's bits 8j .. 8j + 7: on a big-endian
      target it is left-justified in the field, as CG's `Force_byte_align`
      and #1629's `CompileNCopyStructWInWord` left-justify it in a word.
    - *Where.*  MSIRBuilder's section "the byte order of packed bits":
      `ByteShift` (where byte j of n goes in an integer of them, the rule
      `MSIRLayout.OddIntShift` already used in the lowerings),
      `FieldShift`/`DynFieldShift` (the shift that brings a field to the
      low bits), `AggByteShift` and `ByteHead` (a record or array value's
      bytes), used by `ExtractRawBits`, `InsertBitField`, the 5- to
      9-byte spans, `ExtractWide`/`InsertWide`, `RhsBits`, `BitsToValue`,
      the run-time positions (`SpanAt`, `ExtractRawAt`, `InsertBitsAt`,
      `SpanPart`) and the packed-array elements at a run-time index
      (`Extract/InsertBitFieldDyn`); `PackConstBits` and a new
      `PackConstByte` for constants (RecordExpr's floats and set words
      through it, as integers of their field's width).  Also a wide text
      literal's characters are now in the target's byte order
      (`TextExpr.WideBytes`, as `Brand.Image` already was).  Every
      lowering gets the IR MSIRBuilder builds, so MSIRToM3CG and MSIRToC
      are right by construction; MSIRToLLVM, which no big-endian target
      uses and which still assumed a little-endian one in places
      (`FPHex`), now refuses a big-endian target (its byte-order faults
      fixed 2026-12-24, O23; the refusal stays for the C convention and
      the exception model).  A little-endian
      target's IR is unchanged: every procedure builds the same
      instructions in the same order there (verified byte for byte, below).
      The big-endian shifts were also checked against a model of the bit
      stream above (static and run-time positions, reads and writes,
      20,000 random offsets and widths up to 64 bits).
    - *Why not whole-container loads.*  This note proposed reading a field
      with a load of its word-aligned container.  With the convention
      above that is the same bits as reading the bytes it lies in, so the
      byte-wise lowering stays (and little-endian output with it); what
      changes is only which byte order it assumes.  Loading the container
      would be fewer loads for some fields, a separate, measurable change.
    - *A second big-endian fault, not in a packed field.*  LOOPHOLE of a
      value to a record or an array (`V_to_S`, and `V_to_A`'s open array)
      stored the value in a temporary at its computation width, a word,
      and read the record from the temporary's first bytes: the high half
      of the word on a big-endian target.  m3core's
      `Swap.FindByteOrder` (`LOOPHOLE` of an `Int32` to a record of four
      bytes) then matched neither byte order and raised `Swap.Failure` in
      Swap's initialization, so every program linking Swap stopped (p282,
      p292, p308, p446 on IBM's s390x runner).  `LoopholeExpr.SourceValue`
      fits the value to its type's storage type first (`FitToSlot`), as
      CG stores it at the source's size (`LoopholeExpr.Prep`).  The same
      family as B39's word slot read as a BOOLEAN: a value at its
      computation width in memory where its storage width belongs.
    - *Test.*  p516 checks the bytes of packed records and arrays against
      the image these rules give for the target (whole bytes at a byte
      offset written by `NEW`, as `Mx.Revelation`; fields across two to
      four bytes, and five to eight on a 64-bit target; a constant, a
      run-time constructor and assignments; packed arrays at run-time
      indexes in a byte, in a word and across words; a record value in a
      field not at a byte, passed by value, the #1629 case; an object's
      fields by `NEW`; an `Int32` constant and value LOOPHOLE'd to a
      record of its bytes, as Swap's), and reads every field back.  It
      passes on S390X_LINUX with master's compiler (CG), so its images are
      master's layout, and on every little-endian target.
    - *Results.*  Little-endian: with the packed-field change the 13
      compiler packages compile to byte-identical C, M3CG, MSIR and LLVM
      IR on AMD64_LINUX, C and MSIRObj (only cm3's `VersionCreated.c`
      differs); the LOOPHOLE change alters only `Swap.m3` among them (its
      temporary `alloca i32`, was `i64`).  ARM64_DARWIN m3tests C 606/610
      and MSIRObj 609/610, known failures only; LLVM link test 181/181;
      magpie AMD64_LINUX (msirv) C 606/610 and MSIRObj 609/610, known
      only, no abandons; the gcc leg (AMD64_LINUX, m3cc) none failing.
      S390X_LINUX: the bootstrap cm3, which stopped in m3core, builds the
      compiler (concierge upgrade under qemu-user on magpie); on IBM's
      s390x runner (msir CI
      run 50675173096) the full build and m3tests, 610 tests and none
      failing, as master's nightly; under qemu-user (run 50675169136)
      the full build, and m3tests failing p005, p006, p007, p442 and p446
      as master's qemu list does, and p425.  p425 is msir's and not
      big-endian: MSIRToM3CG reaches a local record's field through its
      address (`load_address`, `add_offset`, `store_indirect`), which M3C
      does not access as volatile in a procedure that calls setjmp (#1638,
      `Var_Volatile`), so the qemu image's g++ 14 drops a store made in a
      TRY; CG stores to the variable at an offset, which M3C makes
      volatile.  Fixed the MSIRToM3CG way (accesses at a constant offset
      from a local as that local's, *MSIRToM3CG: a local's parts as the
      local* in the status table), and p425 is off
      `S390X_LINUX-msircg-qemu` again.  The msir compiler
      builds the tree under qemu-user about twice as slowly as master's
      (the CI job's full build 3 h 13 min, master's 1 h 13 min; m3tests
      1 h 14 min, master's 35 min), well inside the job's 350 minutes.
    - *D24's third point* (the object header as a packed record again) is
      done (2026-12-22, #1802 on master, carried into msir in
      `fd6326b207`).  On a big-endian target the record's logical bit k is
      not `Word` bit k of the header word, so the compiler's own uses of
      the header as a word (a TEXT literal's header, TYPECODE's extract,
      the GC barriers) place each field with `M3RT.RH_shift`; see D24.

- **D28. External globals: C variables and interface variables are
  different things** (Tony, 2026-11-22: option B).
  - **Problem.**  MSIR marks two kinds of global "external" alike
    (`MSIR.GlobalIsExternal`), so MSIRToM3CG cannot lower either and falls
    back on any unit that uses one (most of m3core's remaining 30 units):
    - *C variables*, declared `<*EXTERNAL*>` (`Uerror.E2BIG`,
      `Unix.O_RDONLY`, `Usocket`, `Usignal`, `Ustat`, `WinReg.HKEY_*`):
      real linker symbols in every back end.
    - *Interface variables referenced by the module that exports them*
      (`ASCII.Control`, `RTHeapRep.allocatedPages`,
      `RTCollectorSRC.gcRatio`, `IEEESpecial.LongNan`).  CG and the runtime
      place an interface's variables in the interface unit's data segment
      (`I_<Intf>`), reached through the import chain; they are not linker
      symbols.  MSIR→LLVM instead emits a "backing global" symbol, from both
      the interface unit and its exporting module (Variable.m3).
    Units that *import* another interface's variable already use the import
    chain in MSIR (`GlobalMapAddImport`: owner binder `<Intf>_I3`, byte
    offset), as CG does.
  - **Option A (annotate).**  Keep `isExternal` for `<*EXTERNAL*>` C
    variables only; give an interface variable its owner binder and byte
    offset (as imports have).  MSIR→LLVM keeps its backing symbols;
    MSIRToM3CG lowers C variables to `import_global` and interface
    variables through the import chain.  Smallest change; the two lowerings
    keep different models.
  - **Option B (one model).**  The exporting module reaches its own
    interface's variables through the import chain, exactly as importers
    do, in MSIR itself.  The duplicated backing globals go; both lowerings
    follow the layout CG and the runtime use (D24's direction).  Costs one
    load per access to such a variable in the exporting module, as the CG
    path already pays, and touches the LLVM path, so it needs the ladder.
  - **Recommendation: B**, as the representation the runtime actually has
    and the one D27 asks the IR to own; A if the LLVM path should not move
    now.  Either way `<*EXTERNAL*>` C variables stay external symbols.
  - **Decided: B.**  An earlier MSIR attempt at the import chain here was
    dropped for RTLinker, which writes its own `argc`/`argv` in
    `InitRuntime`; but `InitRuntime` runs `FixImports` on itself first ("make
    sure we can at least reference our own interface variables!"), as the
    CG path relies on.  Done (2026-11-22): `Module.DeclareGlobalsMSIR`
    routes an exported non-external interface variable through the import
    chain; MSIRToM3CG declares `<*EXTERNAL*>` variables with
    `import_global`.  m3core: all 291 units lower, none falling back; the
    lowered m3core links and runs the test programs unchanged.

- **D29. The MSIR front end keeps master's architecture** (Tony,
  2026-11-23).  Decided: the principle, D29a, and keeping lambda lifting.
  - **Principle.**  Apart from CG being replaced by MSIR, maintainers should
    see a front end that has not diverged significantly from the one on
    master: the same driver (`Module.Compile`, `Procedure.GenBody`,
    `Scope.InitValues`, `LangInit`/`UserInit`), the same modules and stacks
    (`Marker`), the same node methods (`compile`, `compileLV`, ... with MSIR
    bodies), and backend state kept where master keeps it (on the nodes, as
    `Variable.cg_var` and `Procedure.cg_proc` are).  MSIR-specific machinery
    is justified only where the IR needs something CG did not; such cases
    are listed here and decided explicitly.  Step 7 of D25 (renaming the
    MSIR procedures to the generic names) is the last step of this, not
    the whole of it.
  - **Where the MSIR front end diverges today** (to converge, unless
    marked):
    | Area | Master | MSIR today | Direction |
    |------|--------|------------|-----------|
    | Control frames | `Marker` | `Marker`, its frames carrying MSIR's exit block, ELSE code and EH scope (Marker.m3:18-24) | **Converged** (D29a, 2026-11-23, `9bac24977d`, `3b17dcd2e0`, `f72e42fb9e`): MSIRBuilder's exit and cleanup stacks are gone, leaving it `EmitGoto` and `EmitRet` (MSIRBuilder.m3:1113, 1122); EXIT and RETURN go through `Marker.EmitExit` and `EmitReturn` (Marker.m3:137, 154), master's names since D25 step 7 (`51b8749961`).  The deleted CG walk's parameters and frame fields went on 2026-12-19 (`fa538fb111`) |
    | Variable storage | `cg_var` on `Variable.T` | `cg_var` on `Variable.T`, an `MSIRBuilder.Var` (Variable.m3:71) | **Converged** (D23 step 4, 2026-12-13, `5527b1c736`): `varMap` is gone; the two `Abandon` messages that still named it (MSIRBuilder.m3:1160, 1385) went on 2026-12-19 (`b8c96fa7b2`) |
    | Procedures | `cg_proc` on `Procedure.T` | `cg_proc` on `Procedure.T` (Procedure.m3:43), reached through master's `Procedure.CGName` (Procedure.m3:538) | **Converged** (D23 step 2, 2026-12-13, `593307dcab`): `procMap` is gone.  MSIRBuilder keeps two tables keyed by `MSIR.Proc`, not by node: `procs` (MSIRBuilder.m3:121), the unit's procedures for `BeginProc`'s name scans, and `shimMap` (MSIRBuilder.m3:128), the closure shims of lambda-lifted procedures, which goes with lambda lifting, a **Keep** (up-level access, below) |
    | Nested procedures: when compiled | after the parent (`ProcBody.EmitAll`) under `-unfold_nested_procs`, which cm3cfg.common passes in the C and LLVM back-end modes; inline, where the parent's initialization reaches it, under `Host.inline_nested_procs` (the front end's default, Host.m3:27; the gcc back end) | master's unfold route, whatever the flags: `Procedure.EmitBody` (Procedure.m3:1003) compiles every body, a nested procedure's after its parent's (`ProcBody.EmitAll`), through one `GenBody` (Procedure.m3:1012) for top-level and nested procedures; master's guard against compiling a value twice, `Value.LangInit`'s `compiled` flag (Value.m3:268) | **Converged** (2026-12-19, `b8c96fa7b2`, `2a095c9b77`): first `GenBodyMSIR`, its `HasBody` guard and its save of the scanner's position went, and `Tracer.SetAside`/`Restore` with them, MSIR then honouring the flag as master does.  Then the option was retired (Tony, 2026-12-19): under lambda lifting every nested procedure is a top-level function whose captures are its leading parameters, registered before the parent's body (`PreRegisterScopeCapturesMSIR`), so the flag chose only the order of the functions in the output.  `Host.inline_nested_procs` is gone; the front end accepts `-inline_nested_procs` and `-unfold_nested_procs` as no-ops (Host.m3:134), so the configs are unchanged.  `Procedure.LangInit` went too (without the inline branch master's does nothing, and its other branch, `note_procedure_origin`, MSIR never emits), and with the inline branch `Tracer.Suspend`/`Resume`, the last difference from master's `SetAside`/`Restore` here: compiled after its parent, a lifted body sees none of the parent's traces, pending or persistent.  Master's gcc back end, compiling inline, still runs an enclosing `BEGIN <*TRACE ...*>` block's trace in a nested body through the static link (#1541); MSIR never did.  Output: C (MSIRToM3CG) and MSIRObj unchanged (they already unfolded: 13 packages byte-identical, and the whole tree on AMD64_LINUX); on the gcc leg (whole tree) only the order of procedures changed, with what follows from it: the data laid out in procedure order (procedure table, text literals, typecell links), where an import is first declared, and 14 stray line markers gone, which gave the parent's next local's initialization the line where an inline nested body had ended |
| Nested procedures: up-level access | static link to the parent's frame | captures lambda-lifted into parameters, closure shims | **Keep** (Tony, 2026-11-23): lambda lifting is a deliberate choice for the best LLVM code, the one justified divergence here |
    | Initialization | `LangInit`/`UserInit`, `initPending`/`initDone` | `LangInit`/`UserInit`, `initPending`/`initDone` | **Converged** at D25 steps 6 and 7 (2026-12-18; the one `initDone`, Tony, 2026-12-19) |
    | Unit driver | `CG.Begin_unit`/`End_unit` from `Module.Compile` | `MSIREmit.BeginUnit`/`EndUnit` where master calls those (Module.m3:792, 800), in master's driver (`CompileInterface`/`CompileModule`, `ProcBody.EmitAll`, `GenBody`/`EmitBody`) | **Converged** (O17 (A), 2026-11-23; the C walk gone with 6b.2 to 6b.4, 2026-12-07 to 09, `07769b65a7`).  Review 2d's hook points (`Variable.Declare`, `Revelation.GenList`, `Type.GenCells`, `Module.BuildImportLink`, now `NoteImportLink`) are no longer hooks inside CG emission: with the C payload gone they are the work of master's entry points.  The module's GC map is built where master builds it (2026-12-19, `3382d65440`): `type_map := Variable.GenGlobalMap` after `ProcBody.EmitAll` (Module.m3:839, 873), placed by `GenLinkerInfo` (Module.m3:979).  **Keep**: `MSIRPuns.Begin` (Module.m3:793), beside `BeginUnit`: master has no counterpart (O25's alias facts are MSIR's own), it is unit-start state at the point where master's `Compile` sets up its unit (`Begin_unit`, `Widechar_size`), and moving it into `MSIREmit.BeginUnit` would have the IR layer read the front end's pun list (D23) |
    | Globals and typecells | `Module` global segments, `Type.compile` | Globals: the values' `declare` methods, each handing its emission to `Module.DeferDeclaration` (Module.m3:886), emitted after `Revelation.Declare` (Module.m3:829, 860); no segments, the lowerings lay globals out.  Typecells: `Type.GenCells` from `GenLinkerInfo` (Type.m3:761; Module.m3:983), as on master | Globals **converged** (#69, 2026-12-13, `cbd26c5a7b`: `DeclareGlobalsMSIR` gone).  Typecells **converged** (2026-12-19, `440691e701`): `Type.GenOwnCells` (`GenCellsMSIR` until D25 step 7) and `Revelation.AddInherited` are gone.  They registered again in a module what its interface's compilation had registered, because a module's `.ll` overwrote its interface's (review 2d); each unit now writes its own `.ib` or `.mb`, and a module reaches a cell another unit owns through a type link.  Without them the output of 13 packages is byte-identical (C and MSIRObj, ARM64_DARWIN), and m3tests pass as before |
    | Node methods | `compile`, `compileLV`, `prep*` | `compile`, `compileLV`, `genLiteral`, `bitLoc` | **Converged (D25 step 7, 2026-12-18)**: the methods and the procedures that implement them have master's names, the lvalue family too (`compileLV`, `CompileLV`, `CompilerLV`; the 2026-12-07 exception that kept `LValue` is withdrawn, Tony, 2026-12-18).  `bitLoc`, which master has no counterpart for, lost its suffix (Tony, 2026-12-19) |
  - **D29a. One Marker stack for both walks** (approved as proposed, Tony,
    2026-11-23: one `Marker`, frames with a payload per walk, both payloads
    on one push procedure; goes with O17 (A)).
  - **Done** (2026-11-23, steps 1 to 3 below: `9bac24977d`, `3b17dcd2e0`,
    `f72e42fb9e`).  Since the C walk went (6b.2 to 6b.4, 2026-12-07 to
    09) only type checking and the MSIR walk push frames; the emitters are
    `Marker.EmitExit` and `EmitReturn` since D25 step 7 (`51b8749961`).
    What the CG payload left went on 2026-12-19 (`fa538fb111`): the push
    procedures' label, info and calling-convention parameters, and the
    frame fields only the CG walk read, the exception set among them, so
    a frame holds its kind, the procedure's result type and variable, and
    the MSIR payload (Marker.m3:18-24).  `msirScope` is recorded but not
    read, as step 3 intended.
  - **Before D29a (2026-11-23).**  `Marker` is a stack of control frames
    (procedure, loop, TRY, TRY ELSE, TRY FINALLY, LOCK, RAISES).  It is
    pushed twice over:
    - by type checking, with no labels, for `ExitOK`, `ReturnOK` and
      `ReturnVar` (e.g. `LoopStmt.Check`, `Procedure.Check`);
    - by the C walk, with CG labels, the setjmp frame variables and the
      result temp, for `EmitExit` and `EmitReturn` (which run the
      intervening FINALLY and LOCK code).

    The MSIR walk pushes neither.  It keeps its own equivalents in
    MSIRBuilder: an exit stack and a cleanup stack (`PushExitBlock`,
    `PushElseFrame`, `CleanupKind`), with `EmitExitMSIR` and
    `EmitReturnMSIR`, and the EH scopes of D26 for TRY/FINALLY and LOCK.
    Where an MSIR statement needs a fact that `Marker` holds, it records it
    some other way: `ReturnStmt` notes its procedure's result type during
    checking (B21), because `Marker.ReturnVar` is valid only in the C walk.
  - **Decision.**  Both walks push the same `Marker` frames, through the
    same procedures, and `Marker` alone answers "where does EXIT or RETURN
    go from here".
    - A frame has a part common to both walks (kind, result type and
      variable, exception set) and a part for each walk: CG labels and
      variables for the C walk, and for MSIR the exit block, the ELSE
      target and the EH scope.
    - The push procedures take both payloads, with defaults, so that call
      sites look the same in both walks:
      `Marker.PushExit (l_stop := CG.No_label;  msirExit: MSIR.Block := NIL)`.
      The C walk passes labels as today; the MSIR walk passes blocks.  Step
      6 of D25 then drops the CG parameters without touching call sites'
      shape.  (Not chosen: parallel names such as `PushExitMSIR`, which
      would keep two vocabularies alive.)
    - `EmitExit` and `EmitReturn` get MSIR counterparts in `Marker`
      (`EmitExitMSIR`, `EmitReturnMSIR`) that walk the same frames and
      call MSIRBuilder for the IR: an ordinary branch within a scope,
      `unwind_to` or `ret_through_envelope` out of one (D26).  MSIRBuilder
      keeps only IR construction (D23): its exit and cleanup stacks move
      into `Marker`.
    - `Marker.ReturnVar` serves both walks; `ReturnStmt.result` goes.
  - **Nested procedures.**  MSIR compiles a nested procedure's body inline,
    in the middle of its parent's.  It pushes a procedure frame first, and
    `ExitOK`, `ReturnOK` and the emitters already stop at a procedure frame,
    so the parent's frames are not visible to the nested body.  The
    builder's per-procedure context (current block, abandon state) is
    unaffected.  Until (A) gives MSIR its own walk, a nested body can also
    be compiled from `LangInit` in the middle of the C walk's parent body;
    the same procedure-frame boundary separates the two, provided pushes
    and pops balance.  (Since 2026-12-19 a nested body is compiled after its
    parent, never in the middle of it; the procedure frame is still pushed.
    See D29's table.)
  - **Order of work.**  Each step is a refactor, checked by MSIR output being
    byte-identical before and after (libm3, m3quake, m3front), then the
    ladders:
    1. procedure frames: `PushProcedure` in the MSIR walk, `ReturnVar` for
       RETURN.  **Done**: `GenBodyMSIR` and `GenBody`'s MSIR half push
       the frame around the body; libm3's MSIR is byte-identical;
    2. loops and EXIT: `PushExit` with an exit block, `EmitExitMSIR`.
       **Done**, together with TRY ELSE's frame: an EXIT or RETURN in a
       TRY ELSE's body goes to the ELSE code, so the loop and ELSE frames
       have to share one stack, and moving only the loops would have split
       it.  Loops push `Marker.PushExit (msirExit := ...)`, TRY ELSE
       `Marker.PushTryElse (msirElse := ...)`; `Marker.EmitExitMSIR` and
       `EmitReturnMSIR` walk the frames; MSIRBuilder's exit and cleanup
       stacks are gone, leaving it `EmitGoto` and `EmitRet`.  MSIR output
       of libm3, m3quake and m3front is byte-identical;
    3. TRY EXCEPT, TRY FINALLY, LOCK: their frames carry the EH scope.  The
       MSIR emitters already skip them (the EH scopes run FINALLY and LOCK
       code), so this step is for `Marker` to describe the MSIR walk's
       nesting fully, not for routing.  **Done** with O17 (A).
- **D30. The front end decides read barriers, once, for both payloads**
  (Tony, 2026-11-26).
  - **What a read barrier is.**  `RTHooks.CheckLoadTracedRef (ref)` acts on
    the reference *loaded*: if its target is gray it is scanned black, so
    the mutator never holds a reference to a non-black object (the strong
    tricolor invariant).  So the question is whether the loaded value can
    be a gray heap reference.  A load from a global, heap or indirect
    location can yield one; a load from the mutator's own state (a local,
    a temporary) cannot, and neither can a compile-time constant (NIL, a
    TEXT literal: static, never gray; the hook asserts it is never given a
    TEXT literal).
  - **Today.**  Each payload decides alone, and differently.
    - C: in each expression's `Prep`/`Compile` (`SubscriptExpr.Prep`,
      `NamedExpr`, `QualifyExpr`, `DerefExpr`).  `SubscriptExpr.Prep`
      looks only at the element type, so it barriers a load from a `CONST`
      array (http's `StatusReason[StatusType.OK]`) or from a local array,
      which `NamedExpr` would not barrier for a local scalar.
    - MSIR: at 14 `BuildGcLoad` sites in m3front, each from the MSIR type
      of the address (`GcSlot`, or a pointer to `gc_ref`): a proxy for the
      container, not the rule.  `MSIRVerifier.AuditReadBarriers` audits by
      the same proxy (a plain load of a `gc_ref` from a non-local address).
    - Found by the std-package parity run: http's `.m3x` loses
      `RTHooks.CheckLoadTracedRef` when `InitTypecell`'s C payload is
      skipped, because only C's needless barrier on the constant imports
      it.
  - **Decision.**  One front-end predicate on the designator answers "does
    loading this traced value need a read barrier?" (under
    `Host.doIncGC`): yes for a load from a global, heap or indirect
    location; no for a local or temporary, or a compile-time constant.
    Both payloads call it: C's emits `EmitCheckLoadTracedRef`, MSIR's
    emits `gc.load`.  At D25 step 6 only the MSIR call remains (D29: one
    driver, two payloads).  MSIRBuilder and the lowerings only carry the
    decision out; `AuditReadBarriers` becomes a check that the IR agrees
    with the front end, not the definition.
  - **Master first, as its own PR.**  The predicate and the C payload's use
    of it go to master (dropping the needless barriers on constants and
    locals, with an m3test), and are merged into msir; then the MSIR
    payload's 14 sites move onto the predicate.
  - **Done (2026-11-26).**  Master: #1385 (`Expr.LoadNeedsBarrier`, the
    `inFrame` method, p318), merged into msir.  MSIR: the 12 live
    `BuildGcLoad` sites (the count of 14 included a stale backup file) take
    their decision from the predicate and pass it to one helper,
    `MSIRBuilder.LoadTracedRef (addr, refT, barrier)`, which decides
    nothing: `gc.load`, or `MSIR.BuildUnbarrieredLoad`, a plain load that
    records the decision (printed `load unbarriered`).  Variable reads in
    `LookupVar`, which have no designator, used `Expr.VarLoadNeedsBarrier`,
    the same predicate with the variable's storage as the container
    (`Variable.InFrame`, shared with `NamedExpr.InFrame`); since D23 step 1
    the expression decides, as master's `Prep` does (`NamedExpr`,
    `QualifyExpr`, `VarExpr`), and `LookupVar` loads without a barrier.
    `AuditReadBarriers` now reports a plain `gc_ref` load from non-local
    storage only when it carries no front-end decision.  The module's
    `gc_flags` come from the front end (`MSIR.SetModuleGcFlags`, as
    `Module.m3` sets them for C) instead of a constant 3, so `-NoIncGC`
    stays honest.  p318 under MSIR: 8 `gc.load`s, as C's 8 barrier calls.
  - **Block copies (2026-11-26).**  #1385 exempted loads from a frame's
    records and arrays on the assumption that the frame is black, but a
    block copy (`local := heapRef^`, a VALUE record, a returned record)
    brought references to gray objects into the frame with no barrier: the
    stage-2 crash on msir.  The fix (master #1388, Tony's choice over
    restoring barriers on loads from local aggregates) barriers the copy:
    `RTHooks.CheckLoadTracedBlock (dst, map, n, stride)` after the copy, on
    the destination, decided by `Expr.CopyNeedsBarrier`.  MSIR carries it
    as `gc.load_block` (D31): `MSIRBuilder.LoadBlock` copies a record or
    array read from outside the frame into a temporary, barriers it there
    and loads from it; direct copies get `gc.load_block` after the copy.
    `AuditReadBarriers` also reports an aggregate holding gc_refs loaded
    from non-local storage with no decision (`load unbarriered` records
    one).  m3test p322.

- **D31. A runtime interaction is an MSIR op when the IR needs its meaning;
  otherwise it is a plain call** (Tony, 2026-11-26).
  - **Today it depends on history, not on a rule.**
    - Dedicated ops, with the RTHooks procedure bound per module and expanded
      by the lowerings: the GC barriers (`gc.load`, `gc.store`, `gc.dirty`;
      `gc.load_block` for block copies, #1388), TYPECASE (`ScanTypecase`),
      and the EH machinery (`ResumeRaiseEx`, `PushEFrame`/`PopEFrame` behind
      the EH ops; the TEXT literal hooks behind literal method tables).
    - Plain calls built in the front end (`MSIRBuilder.HookProc` +
      `EmitCall`): NEW (`New.m3`), ISTYPE/NARROW of object and opaque types
      (`CheckIsType`), RAISE (`RaiseEx`, and `NewTracedRef` for an
      aggregate argument), `Concat`, `AssertFailed`, every runtime-check
      fault (`ReportFault`), and the VALUE open-array copy
      (`NewTracedArray`).
    - Ops declared but never built by the front end: `New`, `OpenArrayNew`,
      `Narrow`, `Istype`, `Raise`, `Dispatch`, `NilCheck`, `RangeCheck`,
      `SubscriptCheck`.  MSIRToLLVM implements none of them; MSIRToM3CG
      only some.
  - **Rule.**  An op when the operation carries meaning the verifier, an
    optimiser or a lowering needs to see: GC barriers; allocation (escape
    analysis, statepoint and root placement); type tests and NARROW
    (devirtualisation, check removal); RAISE (the EH lowering); the runtime
    checks (redundant-check removal); method dispatch.  A plain call for an
    ordinary library function with no meaning to the IR: `Concat`, the TEXT
    literal methods.  `ReportFault` and `AssertFailed` are then only what
    the check ops lower to.  An op the front end will not build is deleted,
    not left declared.
  - **Plan.**  After `gc.load_block`: the front end builds `New`/
    `OpenArrayNew`, `Narrow`/`Istype`, `Raise` and the check ops, and both
    lowerings implement them; `Dispatch` likewise, or is deleted if method
    calls stay as loads and indirect calls.  Each conversion keeps the
    MSIR→M3CG ladder and the IR fixpoint green.

- **D32. Runtime checks are typed instructions that may fault** (Tony,
  2026-11-27; the first conversion under D31).
  - **Ops.**  `nil_check v`, `range_check v, lo, hi` (an explicit
    `unsigned` flag: the value's MSIR type is often i64 when the Modula-3
    range is unsigned; a one-sided check passes the type's extreme as the
    other bound, and the expansion omits that compare), `subscript_check
    i, n` (unsigned `i < n`) and `shape_check n, m` (two dimension counts
    must be equal; per dimension, since a fixed formal has no array value
    to compare), each with its fault code (`M3CG.RuntimeError`) and the
    source line; and `fault code`, a terminator, for an error the front end
    knows is inevitable.  ASSERT stays a conditional
    call to `AssertFailed` for now; NARROW's check belongs to the `Narrow`
    op.
  - **Not terminators.**  A check is an ordinary instruction in its block:
    the IR stays compact and a later pass sees the check as a unit (to
    remove or hoist redundant checks), which is why checks are ops at all.
  - **Lowering.**  One shared pass, `MSIRRuntime.Expand`, run first by both
    lowerings, turns each check back into a compare, a branch to a fault
    block calling `RTHooks.ReportFault (module, line*32 + code)` and the
    rest of the block in a continuation; the new blocks keep the original
    block's EH scope, so inside a TRY the EH lowering (MSIREH, or
    MSIRToM3CG's own) makes the fault call an invoke as for any call.
  - **Order.**  nil, then range, subscript, fault and shape; each step keeps
    the MSIR ladder and the IR fixpoint green.
  - **Status (2026-11-27).**  All five ops are in, and every open-coded
    fault in the front end is now a check op except NARROW's and ASSERT's
    (as above).  MSIR m3tests unchanged at each step.  Testing them inside
    TRY found two C-backend bugs on master, which the MSIR lowerings
    already got right: a failed check in a TRY body with no call escaped
    its handler (M3C's catch re-threw; #1401, m3test p328), and
    Word.Extract/Insert of the full word width shifted by the width
    (#1402, m3test p329).

- **D33. ISTYPE and NARROW are type-test ops** (2026-11-27; the second
  conversion under D31; reviewed by Tony 2026-11-27).
  - **Ops.**  `istype v, cell` (an i1) and `narrow v, cell` (a check op
    whose result is v at the destination type, faulting with NarrowFailed
    unless the test passes; review: the result states the narrowed type in
    the IR, for devirtualisation, where the front end used to retype v
    itself).  The typecell is an operand, as a
    TYPECASE clause's type is part of that op, and the type's GlobalUID
    goes with it for reading the IR and for analysis.  Three kinds:
    `exact` for a REF type (its typecode; a tagged reference has REFANY's),
    `subtype` for an object or opaque type (the typecode first, then
    `RTHooks.CheckIsType`, the module's type-test hook), and `null` for
    NULL (only NIL; no typecell).  NIL is of every reference type.
  - **Lowering.**  MSIRRuntime.Expand expands both, before EH lowering, into
    the code the C backend emits for NARROW (Narrow.EmitCore); the answer
    goes through one i1 slot at the head of the entry, as the lowerings
    take no block arguments.  ISTYPE of an object now also tries the
    typecode before calling the runtime, as NARROW always did (kept on
    review: same answers, one expansion).
  - **Note.**  Neither front end checks `NARROW (x, NULL)` (NULL counts as
    untraced in Narrow.Emit), so a non-NIL x passed.  Fixed on master
    (m3test p330) and in Narrow.EmitMSIR, which uses the null kind.

- **D34. Allocation is an op** (2026-11-27; the third conversion under
  D31; reviewed by Tony 2026-11-27).
  - **Ops.**  `new cell` (a REF to a fixed type, or an object) and
    `openarray.new cell, n0, n1, ...` (a REF to an open array), traced or
    untraced, with the type's GlobalUID; the result has the Modula-3
    type's MSIR type.  The typecell's initProc applies defaults, as in the
    C backend; NEW's keyword fields are ordinary stores after the op (kept
    on review: an analysis follows the new object's uses anyway).  The
    declared-but-unused `new`/`openarray.new` builders are replaced.
  - **Lowering.**  MSIRRuntime.Expand calls the allocator (`RTHooks.New*`);
    for `openarray.new` it fills an open-array shape (M3RT.OA_*) in an
    alloca (BuildAlloca puts every alloca at the head of the entry block,
    as it did for the front end's shape before).
  - **Runtime hooks.**  Every runtime procedure a lowered module calls is
    one table, `MSIR.RtHook`, bound per module: the ones MSIRRuntime expands
    ops into (ReportFault, CheckIsType, RaiseEx, the six allocators) and,
    on review, the ones the lowerings call themselves (the GC barriers,
    ScanTypecase, ResumeRaiseEx, PushEFrame/PopEFrame, the TEXT literal
    methods).  `MSIRRuntime.Hooks` says which a module needs and MSIREmit
    binds each to its RunTyme hook; the thirteen per-hook setters and
    getters are gone.
  - **VALUE open arrays.**  On review, the copy of an open array passed by
    VALUE is an `openarray.new` of the actual's shape and a block copy, so
    every heap allocation is an op.

- **D35. RAISE is an op** (2026-11-27; the fourth conversion under D31;
  reviewed by Tony 2026-11-27).
  - **Op.**  `raise exc, arg` (terminator) with the source line.  An
    argument passed by value is the typed value, as the handler receives it
    (`ToHandler`); one passed by reference (an aggregate, or wider than an
    address: `Exceptionz.ArgByReference`) is the argument's address.  The
    typecell of a REF to the argument's type, for its heap box, is on the
    exception descriptor (`ExcDescBoxCell`, set by RaiseStmt the first time
    it raises the exception in a module; on review, rather than an operand
    of every raise), since only the front end can name it.  The op was declared, with MSIREH's case and the
    verifier's argument check, but never built.
  - **Lowering.**  MSIRRuntime.Expand lowers it to `RTHooks.RaiseEx (exc,
    arg, module, line)` and `unreachable`; inside a TRY the EH lowering
    makes the call an invoke.  The argument word is as before: a scalar
    converted to an address, and a by-reference argument (wide sets
    included: they are wider than an address) copied to a new heap box
    (`NewTracedRef`), as the C backend's raiser procedure does, since the
    frame does not survive the unwinding.  `RaiseEx` joins the RtHook
    table.
  - **Use.**  With RAISE visible, a later pass can turn a RAISE whose
    handler is in the same procedure into a branch.

- **D36. Method lookup is an op; the call stays `call_indirect`** (Tony,
  2026-11-27; the last conversion under D31; reviewed).
  - **Op.**  `method obj, +off, .name` is the procedure in obj's method
    suite at byte offset off (the suite pointer is obj's first word), a
    ptr; `method obj, cell, +off` adds the holder's `OTC_methodOffset`, for
    a method under an opaque supertype whose offset is known only at run
    time.  The name is for reading the IR; on review the op also carries
    the GlobalUID of obj's static type, which a class-hierarchy analysis
    needs (the possible targets are its subtypes' overrides).  The call is the ordinary
    `call_indirect` with obj first, so argument modes, invoke inside TRY
    and results stay in the one call path.
  - **Why not a full `dispatch`.**  Lookup and call in one op would make
    both lowerings reproduce everything `call_indirect` does, and the
    declared `dispatch` found methods by name through MSIR object types,
    which cannot see a method offset fixed only at run time.  The lookup
    op is what devirtualisation needs: where obj's exact type is known (a
    `new` result, a sealed type), a pass replaces the lookup by the
    procedure and the call becomes direct.  The declared `Dispatch` op,
    its verifier check and `ObjectMethodIndex` are deleted.
  - **Lowering.**  MSIRRuntime.Expand emits the loads QualifyExpr and
    EmitMethodCall used to emit.  LOCK's acquire and release are method
    lookups too.
  - **The run-time-offset form** arises when a client is compiled before
    the module revealing its opaque supertype: the front end records a
    "wish", and the driver recompiles the client once the revealer has
    supplied the sizes ("new opaque info -> recompiling").  So a finished
    build normally keeps only the static form, though the dynamic form is
    generated and lowered on the first pass.  Its expansion was checked by
    fault injection (2026-11-27): a local build forcing the run-time offset
    for every method call ran a program of overriding, inherited,
    opaque-subtype and NIL methods, LOCK and FINALLY with the same output
    as C mode.
- **D37. Static method suites stay; link information may record what they
  name** (Tony, 2026-11-29; option (a) of the extra-imports question).
  - **The two forms.**  C fills every method suite at startup:
    `RTType.FinishTypecell` callocs it, copies the parent's suite, and calls
    the type's `linkProc`, which stores only the methods the type declares or
    overrides.  MSIR (`ObjectType.InitTypecellMSIR`) emits the whole suite as
    constant data when every slot is known at compile time (no opaque
    supertype in the chain, every inherited default a nameable procedure),
    and otherwise falls back to C's form (`GenLinkProcMSIR`).
  - **Why static.**  No startup allocation, copy or `linkProc` call; the
    suite is read-only data; and it is visible to the optimizer, so LLVM can
    turn a method call on an exactly known type into a direct call and
    inline it.  That last is the reason to keep it.
  - **What it costs.**  C's form keeps a subtype's object code from naming
    its parent's default procedures, so changing a supertype's defaults does
    not force recompiling subtypes in other packages.  A static suite names
    them, so the unit depends on them: the extra `i` records (version stamps
    of inherited defaults such as `RdClass.CloseDefault` in vbtkit's
    `MTextRd` and `TypescriptVBT`) and their `t` records.  The coupling is to
    interfaces like `RdClass`, which change rarely.
  - **Rule for (B) parity.**  MSIR's link information must contain every
    record C's does.  It may contain more where MSIR's code genuinely
    references the item: the version stamps and types of the procedures a
    static suite names.  This widens the 2026-11-23 rule, which allowed extra
    `t` records only.
  - **Opaque-type records too (checked 2026-11-29).**  MSIR also writes
    extra `Q t s` records (an opaque type and its supertype) in some
    modules: three in http, one in zeus.  Each repeats, with the same
    supertype, a record C already writes in other units of the package (C
    writes `Q2125cb83 2125cb80` five times in http, MSIR eight; zeus's
    `Q94448da3 94448da0` twice and three times): `OpaqueType`'s compiler
    writes it wherever the type is compiled, and the MSIR walk compiles
    types in a few more places.  The linker (`MxCheck.NoteOpaques`) keeps
    the first record and ignores repeats with the same supertype (it
    reports only a different supertype), so they are harmless and allowed.

- **D38. Coverage (`-Z`) is made by MSIR and reported by the runtime**
  (Tony, 2026-11-29; closes B56).  Coverage stays, in MSIR rather than the
  CG walk, so that `-Z` works on every back end and no longer needs the CG
  walk.  The CG walk's counters had not worked through the C back end for
  years (M3C declared the table twice), and the runtime half,
  `report_coverage.o`, found the tables by scanning the main executable's
  data segment between `etext` and `edata` for their marker strings, which
  works on neither macOS nor Windows nor for units in shared libraries.
  - **Table.**  Unchanged in layout, so `analyze_coverage` reads the data
    as before: header, timestamp, file name, first line and line counts,
    then each procedure's name and count, then the trailer, each part
    padded to whole integers.  `Coverage.GenerateTablesMSIR` builds it as a
    writable array of target integers (`ConstArraySetWritable`: the data
    segment in MSIRToM3CG, `private global` in MSIRToLLVM), with the
    characters packed in the target's byte order.
  - **Counting.**  `cov_count table, off` adds 1 to the integer at byte
    offset `off`: at the first statement on each line (`Stmt.CompileMSIR`)
    and at each procedure's entry (`Procedure`).  `MSIRRuntime.Expand` makes
    it a load, an add and a store for both back ends; MSIRToLLVM can instead
    lower it to `llvm.instrprof.increment` with a coverage map later
    (region coverage for `llvm-cov`).
  - **Reporting.**  `cov_register table`, at the start of the unit's
    initialization, calls the new `RTHooks.RegisterCoverage`.
    `RTCoverage` (m3core) keeps the registered tables and, from an
    `RTProcess` exitor, appends each to `coverage.out` (or
    `$COVERAGE_DATABASE`) as `[long length][contents]`, the record
    `report_coverage.o` wrote, through C stdio (`RTCoverageC.c`).  So
    every unit whose initialization runs reports: shared libraries, and
    units added later with `RTLinker.AddUnit`.  Limits: counts are lost
    if the program does not exit normally, and a unit unloaded before
    exit (nothing in M3 does that) would leave a dangling table.
  - **Driver and tools.**  The driver no longer links `report_coverage.o`
    (`M3_COVERAGE_LIB` and `M3_COVERAGE` are gone from the configs);
    `report_coverage.c` is deleted.  `m3-tools/coverage` (analyze_coverage)
    is in pkginfo (`core`), built on POSIX targets; it is not yet ported
    to Windows.
  - **Tests.**  m3tests p345 compiles, links and runs a `-Z` program.
    Checked by hand: two runs of a small program give `analyze_coverage`
    the expected line and procedure counts (10 calls of `F`, its branches
    4 and 6, `Never` 0).
  - The CG walk's counters stay until step 6b removes the walk; #1473
    (drop `-Z` on master) is withdrawn in favour of this.

**Progress (2026-11-22, evening): PickleStubs' fallback; a LOOPHOLE bug on master.**
- PickleStubs' fallback (below) was `LOOPHOLE (x: REAL, Swap.Int32)`, with
  `Swap.Int32 = BITS 32 FOR [-2^31 .. 2^31-1]`: MSIR widens the subrange
  to i64 before converting it to f32.  A float/integer convert of
  different widths is defined as in MSIRToLLVM (the integer truncated or
  zero-extended to the float's width, then a bitcast), and MSIRToM3CG now
  lowers it so (`cccd2b94a9`).  A test of the same pattern lowers and
  runs correctly; a full ladder rerun, to confirm no unit of the base
  packages falls back, is still to do.
- Master's C backend gets the same LOOPHOLE wrong: the subrange's stack
  type is Int64, so `LoopholeExpr.Compile` asked for `Loophole (Reel,
  Int64)` and M3C emitted a value conversion (`LOOPHOLE (1.5, Swap.Int32)`
  was 1).  PickleStubs.SwapReal is broken on master as a result.  Fixed
  for CG in PR #1300 (through the memory type Int32/Word32), with m3test
  p308; both MSIR lowerings already get p308 right.
- Master also lacks the ex_stack terminate backstop (see the correction
  below); being ported in its own PR.

**Progress (2026-11-25): master merged; packed-array layout; no fallbacks.**
- Master merged (`0fab3bcad6`, then #1378), with `InitTypecell`'s notes
  made outside its C payload (D25 step 6 rehearsal: full parity, above).
- p315 found three bugs in small packed arrays whose elements may cross a
  byte (element size not a power of two):
  - *Stores of 3, 5, 6 and 7-bit elements* through a run-time subscript
    now go through the array's container (`InsertBitFieldDyn`,
    `536b5e4d57`).
  - *Record layout* (`MSIRType.TranslateRecord`): a record's struct left
    padding to LLVM, which aligns a field it sees as bytes ([N x i8], a
    packed array) to 1 where M3 aligns it to its size.  A field after one
    sat too low and the record was short, so the last field ran past its
    alloca; at -O3 LLVM read it as 0 (p315's "direct local 7").  The
    struct now has explicit padding before each field and at the end
    (`03003c26d7`); record constants fill it with zero, debug info omits it.
  - *Alignment*: MSIR record and array types carry M3's alignment
    (`MSIR.TypeAlign`), which MSIRToLLVM states on an alloca, never below
    LLVM's, and MSIRToM3CG uses for its aggregate temporaries
    (`72ec4b0f82`).
  The C path had the same element bug on master (#1378: a run-time
  subscript into such an array goes through its bytes).  p134 had been
  changed in 2008 to expect the C back ends' wrong 54; it expects 46 again.
- LLVM ladder (run 45596624373, `72ec4b0f82`): m3tests 316/316 on all
  three targets, smoke, IR fixpoint 1420 files.
- MSIR -> M3CG ladder (ARM64_DARWIN, `b73458199d`): **no fallback** in any
  stage (PickleStubs now lowers, closing the bitcast item); generated C
  identical across three stages, 1415 files; smoke; m3tests with every
  test lowered too 316/316.  Built by the C backend directly, 7 tests fail
  (p109 p126 p137 p201 p268 p270 p280), which master's C build also fails
  on ARM64_DARWIN.
- Next: the same `.m3x`/`.msir` parity check over the std packages; the
  MSIR -> M3CG ladder on an `ex_frame` target; then D25 step 6.

**Progress (2026-11-29): `-OverflowChk` and the DIV wraparound in MSIR.**

Master gained an opt-in checked mode for integer overflow (#1438) and
wraparound for FIRST DIV -1 (#1439); the MSIR front end now matches both
(Tony, 2026-11-28: checked arithmetic is an MSIR op, not checks expanded in
the builder).

- New check ops `IAddOvf`, `ISubOvf`, `IMulOvf`: the result, or the fault
  `RuntimeError.IntegerOverflow` at the op's line on signed overflow.  Like
  the other checks (D32) they are visible to the verifier and replaced by
  `MSIRRuntime.Expand` with a flag, a branch to the fault block and the
  plain operation.
- New pure ops `IAddOverflows`, `ISubOverflows`, `IMulOverflows` (i1),
  which Expand emits: MSIRToLLVM lowers them to
  `llvm.s{add,sub,mul}.with.overflow`; MSIRToM3CG computes the flag
  branch-free, as the front end's `OverflowChk` does.
- Unary minus and ABS check with a `range_check` on `[FIRST+1, LAST]`, and
  DIV with one on the flag `a = FIRST AND b = -1`, as on master.
- Unchecked DIV and MOD use master's transformation (`DivExpr.
  CompileWrappedMSIR`, beside `CompileWrapped`) where the bounds allow
  FIRST and -1, so FIRST DIV -1 wraps and FIRST MOD -1 is 0 with no trap
  in either lowering (LLVM's `sdiv` would otherwise be undefined there).
- The MSIR counterparts sit beside the CG ones (`OverflowChk.ArithMSIR`,
  `CheckNotFirstMSIR`, `CheckDivMSIR`), as D29 asks.

On ARM64_DARWIN p338 and p339 pass through the C backend, MSIRToM3CG and
MSIRObj; the LLVM IR uses the intrinsics.

**Progress (2026-11-28): 32-bit targets through MSIRToM3CG.**

The 32-bit review's audit found 72 places assuming 64 bits, 49 of them in
MSIRToM3CG.  Fixed, in order:

- Two width rules that only coincide on 64-bit targets: a set intrinsic's
  element index is a `Target.Integer.size` bit index (the verifier and
  MSIRToLLVM assumed i64), and LONGINT computes at `Target.Longint.size`
  (`MSIRType.ZWidth`; `ComputeType`, the variable map and the local and
  formal slots widened it to INTEGER).
- MSIRToM3CG computes at CG's stack widths (`StackZ`/`StackW`, mirroring
  `CG.Init`'s StackType): INTEGER-or-narrower at `Target.Integer.cg_type`,
  wider at Int64.  Runtime and static-data fields typed INTEGER by M3RT use
  the target's INTEGER; alignments come from `Target`; index, count and
  shift operands are pushed at INTEGER (`PushAs`).  The two "not a 64-bit
  target" guards are gone.
- Front-end bugs the 32-bit run exposed: `Word`/`Long.Shift` and `Rotate`
  zero-extended their INTEGER count to a LONGINT's width (p292); a set wider
  than a word but exactly 64 bits was typed `i64`, so `SetExpr`'s multi-word
  path and `IsWideSet` disagreed (now `MSIR.TWideSet`, kind IWide; p319);
  memcmp is called as M3C's `m3_memcmp`, whose preamble prototype has C's
  types (p034, p280).
- A static global initializer with no MSIR image was silently dropped
  (the global stayed zero); the module now falls back, as a constant did.
- MSIR's integer constants are `Target.Int`, as M3CG's are
  (`MSIR.ConstIntT`, `GetTIntVal`).  As host INTEGERs they could not hold a
  LONGINT beyond 32 bits on a 32-bit host (the I386_LINUX compiler is itself
  32-bit), and those units fell back.

Testing: an I386_LINUX container on magpie (`g++-multilib-i686-linux-gnu`,
the d5.12.0 bootstrap) runs m3tests through `@M3m3front-msir @M3msircg`
with ex_frame.  C mode fails 10 (p040 p047 p137 p172 p173 p185 p207 p306
p308 p324); MSIRToM3CG fails 7, all among those.  On ARM64_DARWIN the same
compiler passes 478/478 through MSIRToM3CG with ex_stack and with ex_frame,
every unit lowered.

Limitation: on a 32-bit target an odd-width packed LONGINT field of 33-63
bits is an IWide, which MSIRToM3CG takes for a multi-word set.

The ladder's I386_LINUX job (non-gating at first) then ran clean, and after
master's #1430-#1433 were merged into msir (`4cad160099`; I386_LINUX's C
build now uses SSE2 arithmetic, and p040 has a 32-bit expected output), the
seven shared failures pass too: 478/478 through MSIRToM3CG, with an empty
`known-failures/I386_LINUX-msircg`.

I386_NT (Windows, ex_frame), on a Windows VM, from `msir-nt` (msir at
`152b57f6c5` plus `@M3msircgverbose=FILE`, which appends MSIRToM3CG's
per-unit report to FILE): the tree built with the C backend, then m3tests
in C mode and through `@M3m3front-msir @M3msircg`.  Every unit lowered (787
reports, no fallback or abandon), and the two runs fail the same five tests
by program output: p040, p306 and p324 (fixed on master by #1430 and #1432)
and r001 and r002 (Windows runtime-error reporting, not MSIR).  So both
32-bit targets of master's CI go through MSIRToM3CG with no regression.

**Step 5a: msir's changes to shared front-end code (2026-11-29).**  The
changes msir makes to front-end code that exists on master and are not the
CG → MSIR translation itself (new `*MSIR` procedures, `src/msir/`, and D29's
calls from master's driver into them are left out).  Base `753598ad48`
(master as of #1467); 75 changed pre-existing procedures were examined, of
which 28 were new MSIR code placed after them, 8 only D29 hook calls and 1
whitespace.  None changes the C path's output in a normal build: every
behavioural change is guarded by a BackendMSIRSet mode, `MSIREmit.IsEnabled`
or `MSIRBuilder.InProc` (the typecell rework's claim of unchanged output,
`cf01a2f2d4`, was not re-checked by a build here).
- *The CG walk's control flow.*
  - `Procedure.GenBody`: the CG body is wrapped in `IF p.cg_proc # NIL`
    (`2412c555bd`), so MSIRObj skips it; a second `Marker.PushProcedure`
    frame serves the MSIR walk (D29a); `Scope.Exit` moved inside the
    TRY/FINALLY after the CG `Marker.Pop`; the CG calls are unchanged.
  - `Module.EmitBody`: master's early return when `cg_proc = NIL` now
    applies only when MSIR is off; the CG body calls are under
    `IF x.cg_proc # NIL`, and the MSIR body (warnings muted) comes between
    `Stmt.Compile` and the skip label.
  - `Variable.UserInit`: the CG emission (`LoadLValue`, `AssignStmt.DoEmit`)
    is skipped in BackendMSIRSet modes, where it tripped an assertion in
    `Module.LoadGlobalAddr` for imported structured initializers (p205); it
    sets `cgInitDone` beside `initDone`.  `Variable.DeclareGlobalMSIR` sets
    `initDone` for globals with a constant initializer in those modes only.
  - `Type.GenCells`: `ObjectType.NoteOffsets` moved here from the end of
    `ObjectType.InitTypecell`, run once in every mode, same order
    (`cf01a2f2d4`).
  - `Error.Toss`: a `muted` count drops warnings while the MSIR walk
    compiles a body the CG walk also compiled (`f471df0b68`).
- *Refactorings, no change in behaviour.*
  - `CompareExpr` and `EqualExpr` have their own `Op` enumerations instead of
    `CG.Cmp` subranges, mapped to CG by a `CGOp` table at each CG call;
    `ExprParse.E3` passes them (`bf60ae08ad`: the interfaces no longer import
    CG).
  - `TextExpr`: the literal table holds each uid's representative `P`, with
    its offset in a new `cgOffset` field, instead of offsets, so that both
    walks share one registry (`ab5e8a5fe6`); allocation is unchanged.
  - `NamedExpr.InFrame` calls a new `Variable.InFrame`; `Expr.LoadNeedsBarrier`
    has its traced-reference half split out as `TracedRefLoad` (D30).
  - `TipeMap.Finish` and `TipeDesc.Finish` are `Emit (FinishBytes ())`, the
    same bytes (`0c3753fb94`), so MSIR can place the maps.
  - `ObjectType.InitTypecell` and `RefType.InitTypecell`: a backend-neutral
    `Describe` (new interface `types/Typecell.i3`) and then the CG writes;
    `GenTypeMap`/`GenTypeDesc` renamed (`FieldsMap`/`FieldsDesc`,
    `TargetMap`/`TargetDesc`); `RefType.OpenArraySizes` split out.  The map
    and descriptor walks now run before `Brand.Compile`, but allocation
    order is master's.
  - `Marker.PushTry`/`PushTryElse`/`PushFinally`/`PushExit` take trailing
    MSIR parameters, all defaulted, so master's call sites are unchanged.
  - `CallExpr.MethodList`, `Tracer.T` (`msir_apply`, `Suspend`/`Resume`;
    `Suspend`/`Resume` gone 2026-12-19 with `inline_nested_procs`, D29) and
    alignment-only edits in OVERRIDES blocks.
- *A bug fix to master code.*  `CaseStmt.FlattenTree` clears the stale
  `less` link (`cf7ce08446`): master's left the flattened list with search-
  tree links, so flattening the same CASE twice (the MSIR walk after the
  CG walk) made a cycle.  Latent on master, where a CASE is compiled once;
  it could go to master on its own.
- *New fields and state on master types.*  `Variable.T`: `cgInitDone` (with
  `DoneAtDeclaration`, `f7dacff31d`: without it the MSIR module body
  re-initialized globals the runtime had set, crashing the stage-2 cm3),
  `msirInitDone`, `msirLangDone`.  `Procedure.T.captures`.
  `TextExpr.P.cgOffset`.  `Type`'s `foreign_cells` (`cd64dbadc6`, behind
  `IsForeignCell`/`OwnsCell`).  New methods on `Expr.T`, `Stmt.T`,
  `Type.T`, `Value.T` (`capture`, `compileMSIR` and the like), Marker's
  `msirExit`/`msirScope`, `Error`'s `muted`.
- *New helpers on master interfaces.*  Used by the CG path:
  `Variable.InFrame`, `Describe`, `Typecell.i3`, `OpenArraySizes`,
  `FinishBytes`/`Emit`, `Error.MuteWarnings`, `Expr.TracedRefLoad`.  Used
  only by MSIR or capture analysis: `Variable.IsUpLevel`/
  `DeclLine`/`DoneAtDeclaration`,
  `Scope.Encloses`/`Within`/`ForEachValue`, `Type.OwnsCell`/
  `IsForeignCell`, `Procedure.Captures`, `misc/CaptureAnalysis` and others.
  `m3front`'s m3makefile imports `msir`.

At step 6 most of the first group goes with the CG walk; the refactorings
stay (they are the shape the MSIR-only front end keeps); the CaseStmt fix
can go to master at any time.

**Progress (2026-11-29): AMD64_NT and AMD64_MINGW through MSIRToM3CG.**
Both were run once on a Windows VM: the msir tree built with the C backend,
then m3tests in C mode and again through MSIRToM3CG (`@M3m3front-msir
@M3msircg`, with the per-unit report).  Neither is a CI job yet.
- *AMD64_NT* (`ex_stack`, MSVC), at msir `7663564aff`.  The run first
  found that msir did not build with MSVC: the CG-side ABI marker used
  `__attribute__((used))`, which MSVC rejects, and the marker, a data
  symbol, was not exported from m3core.dll, because mklib exports only
  functions.  Fixed in `2c6ea9ea2e` (under `_MSC_VER`, `#pragma comment
  (linker, "/include:...")`) and `7663564aff` (under MSVC the marker is an
  empty function).  Then: C mode 482 tests with exactly the 24 known
  failures of `AMD64_NT-c`; MSIRToM3CG 22 failures, all on that list, with
  c136 and p269 passing; 795 units lowered, no fallbacks.
- *AMD64_MINGW* (`ex_frame`, GCC), at msir `83ec13a189`.  The run found two
  MinGW bugs on master, not in MSIR, fixed there in #1465: a MinGW-built
  cm3 reported HOST as AMD64_NT, so a plain `cm3` built for the wrong
  target; and the config echoed its link command into every test's build
  output.  With both fixed: 13 failures in 12 tests in C mode, the same 13
  through MSIRToM3CG; every unit lowered, no fallbacks.  The C-mode list is
  master's `known-failures/AMD64_MINGW-c` (p204 passes in CI).
So every master CI target has now been through MSIRToM3CG with no failure
that C mode does not have.

**Progress (2026-11-29): the missing imports examined.**  The nine std
packages where MSIR's `.m3x` lacked imports C makes (2026-11-26 entry) were
built again at `fb49784de2`, in C mode and in MSIRObj mode, and compared
unit by unit with names resolved (`N`, `V` and the name in `A`/`B`/`C`/`D`/
`o`/`p`/`R`/`X`/`r`/`x` records; the earlier counts compared raw indices,
which differ when the name tables are numbered differently).
- sx, mst, modula3scheme, mscheme, unittest-numeric: identical.
- http (`HTTP`) and zeus (`ZeusPanel`): MSIR lacks `i RTHooks.AllocateOpenArray`
  and three `t` records of its signature.  Both come from a constant open
  array: `SUBARRAY (HTTPSlash, ...)` and `CodeView.DefaultFont` passed as a
  READONLY default.  C copies the constant to the heap; MSIR describes the
  static data with a stack `openarray`, never calls the hook, and so needs no
  import.  Not an omission: the C half's extra work, like D30's barriers on
  constants, and it goes with step 6.
- vbtkit (`VTVirtual`): MSIR lacks `i RTHooks.CheckStoreTraced`, from
  `view.virtual.start` passed VAR to `VTBase.Up`.  C's `QualifyExpr.PrepLV`
  decides the barrier on the object field (`virtual: Virtual`, which holds a
  traced `line`); `Formal.EmitArgMSIR` decides on the actual's type
  (`VirtualStart`: integers and a BOOLEAN), so it emits no `gc.dirty`.  The
  callee cannot store a reference through that formal, so MSIR's rule is the
  exact one and nothing is lost.
- sstubgen: the `C`/`D`/`o`/`p` records for `M3CHash`'s layout are in
  `AstToType` under C and in `AstToVal` under MSIR.  Cause, reproduced in C
  mode with no MSIR: `ObjectType.GetOffsets` caches an imported object
  type's offsets on the type, which lives for the whole `cm3` run, and only
  the lookup (`FindMagic` -> `find_opaque_magic`) writes the records.  So
  only the first unit compiled that needs the layout records the
  dependency; a later unit using the same offsets records none.  MSIR
  translates the type in `AstToVal`, first; C needs it only in `AstToType`.
  Two modules that both subclass `M3CId.T` and access a field: only the
  first gets the records.  A latent bug on master: the builder and linker
  use these records to catch a stale layout, so the second unit could keep
  stale offsets if `M3CHash.Id` changed.  Fixed on master in #1467
  (`NoteMagicUse`: every unit that uses the cached offsets records the
  dependency; m3test p341), not in MSIR.
- The extras in MSIR are as before: version stamps of inherited method
  defaults (`RdClass.CloseDefault` and others, in vbtkit's `MTextRd` and
  `TypescriptVBT`), their `t` records, and opaque `Q` records in http and
  zeus.  Decided (D37): the version stamps and types that a static method
  suite names are allowed, and the `Q` records repeat ones C already
  writes, which the linker ignores.

**Progress (2026-11-26): std-package parity; two step 6 blockers; eleven
MSIR bugs.**  Each of the 155 std packages that a C build ships (beyond the
13 base packages) was built three ways from `72ec4b0f82` on ARM64_DARWIN:
by the C backend; in MSIRObj mode; and in MSIRObj mode with the C-only
steps skipped (the D25 step 6 rehearsal: `DeclareGlobalData` and the body's
declaration, `EmitBody`'s initialization, `Coverage.GenerateTables`,
`Variable.GenGlobalMap`, and the C payloads of `InitTypecell`/
`GenCellPtrs`; throwaway switches, not committed).  `GenLinkerInfo` is not
skipped: it holds `Type.GenCells`, which makes both payloads.  Dependencies
came from an install with an MSIR-built runtime and C-built libraries, so
programs fail to link (`_m3_abi_cg_v1`); the units still compile and write
their `.msir` and `.m3x`.
- *Rehearsal.*  139 packages compile.  Their `.msir` is byte-identical with
  and without the C-only steps.  Their `.m3x` is identical except in two,
  each losing imports that only the C half notes:
  - **m3-scheme/mscheme** (12 records): with `Scope.InitValues` skipped,
    four modules lose their import of `Atom` (`B`, `Atom.FromText`'s `i`,
    a `t`).  C's compile of a global's initializer makes the import; the
    MSIR half calls `Atom.FromText` without noting it.
  - **m3-www/http** (2 records): with `InitTypecell`'s C payload skipped,
    interface `HTTP` loses `RTHooks.CheckLoadTracedRef` and a `t`.
  Both must be noted by the MSIR half before step 6 drops the C half (as
  `NoteUsedMSIR` was for method defaults).
- *C against MSIR `.m3x`* (packages whose MSIR build compiles): 58
  identical, 54 programs (no `.m3x`), 9 differing only by extra MSIR
  imports, 18 otherwise.  The extra imports include version stamps (`i`),
  e.g. rdwr's `RdClass.CloseDefault`: inherited method defaults in MSIR's
  method suites.  (B)'s rule allows extra `t` only, so this needs a
  decision.  In sx, mst, modula3scheme, mscheme, unittest-numeric,
  sstubgen, http, zeus and vbtkit MSIR is *missing* imports C makes, the
  pattern of B21-B30; still to examine, as are stable's and sstubgen's
  `C`/`D`/`o`/`p` differences.  opengl differs only in the `WINAPI`
  fingerprints (`E`/`T`), as decided.  (`m3xcanon.py` now resolves the name
  in `o`/`p` records; unresolved, any extra name made false differences.)
- *MSIR compile failures*, B33-B43 below: a crash (sgml), three
  unsupported constructs (nested procedure result as an lvalue, in
  simplegrid and arithmetic; a capture missing from the outer map, magic;
  an unsupported statement, deepcopy), three verifier errors (udp, cm3ide,
  webvbt) and four invalid LLVM IR (cit_util, boxes, m3cgcat, m3tk).  The
  remaining failures are the mixed install's (the scheme and anim3D
  packages' `bad version stamps` against installed libraries; anim3D's
  through the `WINAPI` fingerprints).
- Next: the two step 6 blockers; the sgml crash; B34-B43; the missing
  imports.

**Progress (2026-11-22, later): D25 step 4 on the whole compiler; five MSIR bugs.**
- MSIR -> M3CG ladder (ARM64_DARWIN, `ex_stack`), from a C-built cm3 at
  msir HEAD.  Stage 1 builds the 13 base packages (m3core, libm3, set,
  sysutils, tcp and the compiler) with `@M3m3front-msir @M3msircg`:
  1376 units lowered, 1 falling back (libm3's PickleStubs: a float/integer
  bitcast of different widths).  The resulting cm3, whose own code is all
  lowered, does the same (stage 2), and so does its output (stage 3).
  **Fixpoint: the generated C is identical across the three stages, 1414
  files.**  m3tests under the stage-2 cm3 (C backend): 299 tests, 12
  errors (p047 p109 p126 p137 p201 p227 p268 p269 p270 p277 p280), all of
  which master's own C build also fails on ARM64_DARWIN.  Master fails 16:
  r001 r003 r004 r005 as well, because an unhandled exception under
  ex_stack reaches std::terminate ("terminating due to uncaught exception
  of type _M3Exc"); the terminate backstop that reports it (f096d61405)
  is on msir only.  (Corrected 2026-11-22: this entry first said the 12
  were exactly master's failures.)  The smoke
  test passes built lowered; built with CG against the lowered libm3 it
  fails (IO.Error raised by lowered code is not caught by the CG unit), a
  lowered/CG boundary like the closure one below, which per Tony
  (2026-11-21) is not to be bridged.
- Bugs found on the way (each its own commit):
  - *Packed reads wider than four bytes* (`MSIRBuilder.ExtractBitField`):
    a field with bitInByte + bitWidth > 32 was read through an i32, losing
    its high bits (RTHeapRep.Desc.link: 2^31 read back as 0).  Both
    lowerings.
  - *Imported procedures' READONLY scalars* (`LookupOrCreateProc`, closure
    shims) were declared by value, though definitions and calls pass a
    pointer.  MSIR -> LLVM did not notice; MSIR -> M3CG's C prototype
    did (M3File's call of FS.SetModificationTime).
  - *Floating-point `#`* was `ONe`, FALSE for a NaN; it is `UNe`, as
    `NOT (a = b)` and the C backend have it.  Both lowerings.
  - *Enumerations stored at 8 bytes* (`Type.ScalarStorageMSIR` did not
    list the Enum kind): a default like FIRST(M3CG.ZType) = 4 was stored
    as an i64 into a 1-byte field.  M3CG_MultiPass.load_t's initializer
    thus wrote 7 bytes past the object; at a page boundary that cleared
    the next free page's descriptor.  This is why an MSIR -> LLVM-built
    cm3 corrupted its heap as soon as it ran the M3CG code (the lowering,
    or the C backend with `@M3nogc`), which the LLVM ladder never does:
    its m3tests run in MSIRObj mode.  Both lowerings.
  - *Fallbacks removed* (`MSIRToM3CG`): Formal's constant-dope globals
    get data-segment space; REAL <-> 32-bit bitcasts go through Int32.
    Fallback was not only a coverage gap: a lowered unit calls a closure
    with its environment first (MSIR's shims), a CG nested procedure takes
    its static link last, so Utils.WriteFile (lowered) calling
    M3Build.InstallFile.Emit (CG) crashed the stage-2 cm3.
- LLVM ladder with these fixes (`074567661a`): m3tests 298/299 under the
  MSIR-built cm3, smoke, IR fixpoint 1419 files; that cm3 now lowers all
  291 m3core units through MSIR -> M3CG, with and without `@M3nogc`.  The
  one error, p006, is a runtime deadlock, not a code-generation fault:
  the first collection builds RTHeapMap's global map (`NEW` of an
  untraced array, so `calloc`) while the other threads are stopped, and
  the main thread was stopped inside `calloc` (Thread.Join -> InitMutex)
  holding malloc's lock.  Shared by every backend: in 200 runs each, the
  MSIR-built p006 hung 0 times and master's C-backend p006 twice.
  Belongs with #1287.
- Next (D25 step 4, remaining): the same ladder on an `ex_frame` target
  (magpie); PickleStubs' bitcast (done 2026-11-25); then step 5
  (decoupling, O17).

**Progress (2026-11-22): MSIR to M3CG, ex_frame EH and memcpy/memset.**
- On a target without ex_stack, MSIRToM3CG lowers D26 scopes to CG's
  ex_frame scheme (TryStmt.Compile2, TryFinStmt.Compile3).  Each protected
  scope has an EF1 frame and a jmp_buf allocated at the procedure's entry
  (`alloca(m3_jmpbuf_size)`).  Entering it sets the frame's class (Except,
  ExceptElse, Finally), for Except the address of its NIL-terminated uid
  list in the constant segment, links it with RTHooks.PushEFrame and calls
  setjmp, whose nonzero return goes to the scope's pad.  There the
  activation is the frame's info field (the runtime has already unlinked
  the frame); dispatch, the Finally selector and end_finally are as for
  ex_stack.  Leaving protected scopes normally makes one RTHooks.PopEFrame
  call, restoring the handler stack past the outermost frame left.  Calls
  are plain calls.  m3front records the frame hooks in the MSIR module
  (`MSIR.SetModuleFrameHooks`) on such targets.
- RAISES checks (added later the same day): m3front records an enforced
  RAISES clause on the MSIR procedure (D10, amended).  Under ex_frame the
  lowering pushes a RaisesNone frame, or a Raises frame pointing at the
  clause's NIL-terminated uid list, at the procedure's entry and pops it
  before every return; a RETURN out of protected scopes needs only that
  pop.  The runtime reports an exception that reaches the frame and is not
  in the list ("not in RAISES list").  MSIREmit registers the frame hooks
  for a module with checks even if it has no TRY.  Under ex_stack nothing
  is emitted, as for CG.  Note that CG under ex_stack does not enforce
  RAISES clauses at all: Marker.SaveFrame records the scope, but the scope
  table (`Marker.EmitScopeTable`) is no longer emitted, so a blocked
  exception propagates and is reported as unhandled, or is caught by an
  outer handler.  That is a gap on master, not in MSIR.
- memcpy/memset: MSIRBuilder's calls to the C library (aggregate copies;
  zeroing, always fill 0 and a constant size) are lowered to M3CG
  `copy_n` and `zero`, as the CG path does, instead of being declared as
  procedures, whose C prototypes gcc reports as clashing with its
  built-ins (22 m3tests failed on Linux for those warnings alone).
  (M3C deliberately does not implement `zero_n`.)
- Results on AMD64_LINUX (ex_frame, magpie): m3core lowers completely, 291
  of 291 units, and p304, a runtime test and TextConv run unchanged against
  it; m3tests with every unit lowered differ from the baseline only in the
  five doubled-warning tests.  ARM64_DARWIN (ex_stack): unchanged.

**Progress (2026-11-21): D19 set intrinsics for multi-word sets.**
- m3front emits the set intrinsics for sets wider than a word (still typed
  iN): `set_union`, `set_intersect`, `set_difference` and new
  `set_sym_difference` for `+ * - /`; `set_member` for IN (the element's
  i64 bit index, biased by FIRST, guarded when the element's range exceeds
  the set's); new `set_singleton` and `set_range` for constructors, constant
  and runtime; subsets as `set_union`/`set_intersect` then `icmp eq`.
  Single-word sets keep integer operations.  `MSIRBuilder.IsWideSet` and
  `SetIndex` decide and convert from the MSIR types alone.
- MSIRToLLVM expands each intrinsic to the `iN` code it emitted before
  (`set_range` selects 0 when lo > hi, so its shifts may be poison).
- MSIRToM3CG treats a multi-word set as an aggregate of N/64 words, word
  aligned as CG lays sets out, and maps the intrinsics onto M3CG's
  `set_union`/`set_intersection`/`set_difference`/`set_sym_difference`/
  `set_member`/`set_singleton`/`set_range`, `icmp eq/ne` onto
  `set_compare`, and an iN constant (0 or -1) onto a filled temporary.
  m3core: 260 units lower; ASCII and TextConv no longer fall back for
  sets (ASCII's module still does for its exported variables).
  m3tests, lowered: the five warning-duplication differences only.  p136,
  newly lowered, exposed `Word.Rotate` lowered through `rotate_left`,
  whose word-typed count turned a negative constant into a huge one that
  M3C's C rejects; rotations now use `rotate` (signed count), negated
  for right rotations.
- Found on the way, on master's C backend (fixed separately): for
  multi-word sets M3C's `set_compare` passed `<=`/`<`/`>=`/`>` operands
  in reverse, read memcmp the wrong way round for `=`/`#`, and did not
  declare `SET` when a comparison was a unit's only set operation.

**Progress (2026-11-21): MSIR to M3CG, small gaps.**
- TYPECASE: a `RTHooks.TypecaseCell` table per `typecase` in the data
  segment (uids; defn filled lazily by `ScanTypecase`), the hook call, and a
  compare chain to the clause blocks, ELSE last.  (Since B54, a
  `case_jump` on the hook's result, as `TypeCaseStmt` compiles it.)
- `fpfloor`/`fpceil`/`fpround` (float to float): `cvt_int` with the matching
  rounding then `cvt_float`, as the CG path computes real MOD.  (Only
  below 2^63 in magnitude since B114.)
- Large globals (size > `Max_zero_global`, MSIR's standalone backing
  globals): their own zeroed `declare_global`, the module slot initialised
  to its address, as `Variable.Declare` does for CG (`t.bss_var`).
- Integers of odd width below a word (the `i11`/`i24` of packed fields,
  kind `IWide` in MSIR): words on the stack, LLVM's allocation size in a
  struct, never loaded or stored directly.
- Results: m3core 259 of 290 units lower; besides external globals only
  ASCII and TextConv (multi-word sets, next: D19 set intrinsics) fall back.
  m3tests with every unit lowered where possible: the same differences
  as before (p019, p020, p023, p104, p272: warnings printed twice).  These
  come from running the CG and MSIR passes side by side, each reporting
  the unit's warnings; they go with D25's single lowering.  Not worth
  suppressing meanwhile: several goldens (p104, p268, p270, p272, p273,
  p304) legitimately repeat a warning at one position, so deduplicating
  in `Error` would change them.
  *Corrected:* this note first said those five now passed; that run had
  used the installed compiler, not the lowering (`run.sh` resolved its
  wrapper relative to the directory it was started from).
- **Divergence found, not changed here:** the report breaks `ROUND` ties by
  `FloatMode.RoundDefault`, NearestElseEven.  MSIR's `fpround` (roundeven)
  does; M3C's `m3_round` used C's `round` (halves away from zero), and the
  lowering inherits it through `cvt_int(Round)`.  The gcc backend did the
  same with `lround`.  Both fixed separately (#1281).

**Progress (2026-11-21): D26 step 4, EH scopes lowered to M3CG (ex_stack).**
- `MSIRToM3CG` lowers scopes to CG's `ex_stack` scheme, as
  `TryStmt.Compile1` and `TryFinStmt.Compile1` emit it.  A protected scope's
  blocks are placed together between `start_try` and `end_try`, entered
  only by falling in (branches to its entry go to a label before
  `start_try`; C++ forbids a jump into a try block); its calls are
  `invoke`s naming its landing pad, which follows `end_try` with the
  dispatch.  Handler and FINALLY code are placed with the TRY's parent
  scope, so outside the try block.  Leaving a `Finally` scope stores a
  selector and runs the FINALLY code; `end_finally` continues the outcome
  (re-raise through `ResumeRaiseEx`, an exit, or the return, whose scalar
  value waits in one slot per procedure).  The outcomes each `end_finally`
  continues are found before emission, inner FINALLYs first.  `ex_frame`
  targets still fall back for any unit with scopes.
- In combined mode `MSIRToLLVM` ran first and rewrote the module's scopes in
  place (`MSIREH`), so the lowering saw `invoke`/`landingpad`.  When the
  driver lowers (`@M3msircg`) it now calls `MSIREmit.SetDriverLowers`, and
  `EndUnit` writes no `.ll` for a verified module.
- Results: m3core 246 of 290 units lower, none falling back for EH (most of
  the rest for external globals).  m3tests with every unit lowered where
  possible: the same five differences as `@M3m3front-msir` alone; p268 and
  p270 now pass where the baseline fails.  New m3test p304.  A link
  procedure's name with a negative uid (`tc_obj_-1621784506_linkproc`) is
  now a valid C name.
- **Bug found on master's CG path, not changed:** under `ex_stack`, a TRY
  with a named handler and an ELSE crashes when its body does RETURN or
  EXIT; `TryStmt.Compile1` sends the RETURN to the handler tests, which
  read the return marker as an exception.  The MSIR path is correct.

**Progress (2026-11-21): D25 step 2 spike, full lowering with per-module
fallback** (Tony chose full lowering over a hybrid that kept CG's data).
- `MSIRToM3CG` (msir package) lowers a whole unit to M3CG for the C
  backend, using CG's data conventions so lowered and CG-compiled units link:
  one data segment (ModuleInfo, user globals at the front end's offsets,
  ImportInfo records, typecells, type links, revelations, exception
  descriptors) and one constant segment (proc names and ProcInfo, file name,
  GC maps, brands, names, method suites, TEXT literals, constant arrays).
  `Lowerable` falls back to the front end's own stream for anything not yet
  lowered.  Driver: `@M3m3front-msir @M3msircg`; `@M3m3cgtext` dumps the
  stream M3C sees; `@M3msircensus` reports per-procedure blockers.
- m3core: 240 of 291 units lower; a threaded program linked against that
  m3core runs.  m3tests with every test unit lowered where possible: no
  failure caused by the lowering (the six that differ from the baseline
  differ under `@M3m3front-msir` alone: warnings reported twice, verifier
  messages).  Remaining fallbacks: TRY/LOCK (`invoke`/`landingpad`, step 3;
  lowered since, see above), external globals, multi-word sets (`IWide`), TYPECASE,
  FLOOR/CEILING/ROUND, indirect (large) globals.
- **Answer to the spike's question:** M3C needs *no* type declarations from
  the lowering.  Locals take typeid 0; CG passes by-value records as
  addresses (the callee copies) and large results through a hidden
  `_result` address, so `pop_struct`'s typeid is never needed.
- **CG compatibility is not a goal** (Tony, 2026-11-21).  Lowered units
  follow CG's conventions only so per-module fallback can mix them with
  CG-compiled units during the spike; nothing is added to MSIR for it.  No
  hand-written C in the tree reads unit data by CG's layout: RTBuiltin.c
  and RTLinkerC.c use only RT0 records, which every backend must match.
  Consequences: a unit referencing an external global falls back, since
  MSIR does not distinguish a C variable from an exported interface
  variable (an alias symbol in MSIRToLLVM's output, interface data in
  CG's).
- **Front-end completeness fix:** a structured constant declared in a unit
  has a global slot holding its address, which importing units read; the
  MSIR path now emits it (`Constant.DeclareGlobalMSIR`, a global
  initialiser to the constant's MSIR image).  `MSIR.ModuleSetIncomplete`
  marks a module whose data the front end could not fully describe; the
  M3CG lowering then declines it.
- **Struct layout:** MSIR struct types have natural (LLVM) layout;
  `Field.offset` is debug information, set only for structs translated
  from M3 records.  The lowering lays structs out naturally.
- **Gaps found, not changed:** MSIR carries no linker names (both backends
  reconstruct them, `CSymbol` copies `LLSymbol`'s rules); narrow ordinals
  such as `[0..255]` translate to signed `i8` where CG declares `Word8`,
  which matters at separately compiled procedure boundaries.
- M3C bug found and fixed (also on master, with m3test p302):
  `address + offset` was rendered unparenthesised, so a comparison macro's
  cast split it into a sum of two pointers; `p = ADR (z)` for a module global
  did not compile even through CG.

**Progress (2026-11-20).**
- **D24 done** (`db7908eb1d`).  `MSIRToLLVM` checks once per run that its
  Typecell, ObjectTypecell, ArrayTypecell, ModuleInfo and ExceptionDesc
  field tables pad to `M3RT`'s offsets and sizes.  `OTC_defaultMethods`,
  the RefHeader bits, the ModuleInfo size and the open-array dope offsets
  come from `M3RT`; RefType's CG and MSIR typecells share one dope-size
  computation; M3C's ABI guard uses `Target.Has_stack_walker`.
- **D22, default initialization done** (`5f1a89dc08`).  `TypeRep.T` has
  `initValueMSIR (base, bitOff, zeroed)` beside `initValue`, overridden by
  Subrange, Named, Packed, Array, OpenArray and Record and dispatched by
  `Type.InitValueMSIR`; `RecordType.InitFieldsMSIR` serves records and
  objects.  Fixes B3 and B4; new m3test p299 (also on master; numbered p296 until #1258).
- **D22, `storeMSIR` / `checkUseFailureMSIR` done** (`1aa16bfdb5`).
  ExprRep methods replace the four-module sub-byte store probe in
  AssignStmt/INC/DEC and the `EmitUseFailureMSIR` exports; the
  SubscriptExpr, NamedExpr and VarExpr interfaces are back to master's.
- **D22, method calls done** (`24f1f7ca59`).
  `QualifyExpr.CompileMethodCallMSIR` owns receiver, actuals and
  dispatch; the four QualifyExpr accessors are gone.  Fixes B2; new
  m3test p301.
- **D22 done: constant images.**  The constant-array lowering
  (constructor elements, the '..' repeat-last rule, sub-byte packing, the
  open-element workarounds) moved from MSIRBuilder into ArrayExpr:
  `genLiteralMSIR` builds an inline ConstAggArray (`ConstAggMSIR`) and
  `ArrayExpr.ConstArrayMSIR` a named CONST's global, with its per-unit
  cache (now unbounded; it stopped caching after 64).  MSIRBuilder keeps
  only `ConstArrayGlobal(eltT, elts)`, and `EltCount`/`Elt` are gone.
  `RecordExpr.TryConstFieldMSIR` became `Expr.ConstLiteralMSIR` (fold,
  then `genLiteralMSIR`); `TryCompileConstMSIR` is private to RecordExpr.
  MSIRBuilder no longer imports Expr, ArrayExpr, ArrayType,
  OpenArrayType or RecordExpr.
- **D23 done (2026-12-13).**  It was queued (Tony, 2026-12-13) after three steps that apply the same rule to the nodes, each its own commit with byte-identical MSIR: (1) declarations through the `declare` methods (globals by a list emitted after `Revelation.Declare`; formals and locals from `MSIRBuilder.BeginProc`'s scope walk), replacing `Module.DeclareGlobalsMSIR`'s TYPECASE; (2) the `load` method restored, so `NamedExpr` and `QualifyExpr` read values through `Value.Load` as master does; (3) a `capture` method on `Value`, replacing the TYPECASEs on `Variable.T` in the capture walks (no divergence, though master has no capture analysis).  D23 then makes MSIRBuilder what master's `CG.m3` is, importing no node module: values hold their MSIR handles (B11 superseded), capture results move to `Procedure.T` or CaptureAnalysis, and type queries move to callers or MSIRType.
  - **Step 1 done (2026-12-13, #69): declarations through the `declare`
    methods** (Tony's option 1, a deferred list, widened to formals and
    locals).  `Variable.Declare` has master's branches again (external,
    imported, global, formal, local), `Constant.Declarer` and
    `Exceptionz.Declarer` theirs, and each hands what it has to emit to a
    list as an object whose `emit` method is its own module's
    (`Module.Declaration`; Variable's `EmitGlobal`, `EmitImport`,
    `EmitExternal`, `EmitFormal`, `EmitLocal`, Constant's `EmitImage`,
    Exceptionz's `EmitDesc`), so no TYPECASE chooses.  A unit's list is
    emitted where `DeclareGlobalsMSIR` ran, after `Revelation.Declare`
    (`Module.DeferDeclaration`; one declared after that point is emitted at
    once).  A procedure's formals and locals are declared when it is
    (`Procedure.Declarer`'s `Scope.Enter`, before its body exists), so they
    wait on the `Procedure.T` (`Procedure.DeferDeclaration`) and are bound
    in order just after `MSIRBuilder.BeginProc`.  Statement scopes are
    entered where master enters them (BlockStmt, ForStmt, TryStmt's
    handler, TypeCaseStmt, WithStmt), and a local declared there is bound
    at once.  WithStmt is master's shape (evaluate, `Scope.Enter`,
    initialize); an alias holding a copy of a designator with no address
    is marked first (`Variable.BindByValue`, replacing `AddLocalMSIR`'s
    `force`), and an open-array alias gets no slot (`size < 0`, master's
    test).  Gone: `Module.DeclareGlobalsMSIR` and
    `ExportedViaImportScope`, `Variable.DeclareGlobalMSIR`,
    `Constant.DeclareGlobalMSIR`, `MSIRBuilder.AddLocal`, `BeginProc`'s
    scope walk and its `syms` parameter, and the exports of
    `AddLocalMSIR` and `BindFormalMSIR`; MSIRBuilder no longer declares
    anything through Variable (it still reads `Variable.Split` and
    `StorageType` for captures, for D23 itself).
    - *Output.*  Not byte-identical; every difference is an order or a
      dropped unused declaration, none changes code.  Across m3core, libm3
      and m3front (old and new compilers on the same source), 41 `.msir`
      differ in C mode and 37 in MSIRObj, out of 656 each, and the C or
      LLVM of 8 units (9 in MSIRObj) whose `.msir` is the same
      (exception descriptors and text literals, which the printer does
      not show in order):
      (a) a block's locals now get their slots before their
      initializations (master's `Scope.Enter` then `InitValues`), where
      the slot used to be made by the first initialization; (b) the unit's
      declarations follow `Scope.Enter`'s order, the import scope first,
      so external globals (ThreadPThread, FSPosix, SocketPosix), exception
      descriptors (TextToFloat, the `*PQ` interfaces), constant images
      (`constarray_N` renumbered in Fmt, FmtBuf, Type, WebInfo) and text
      literals (Scanner, Method, RefType, TryFinStmt) are numbered or laid
      out in another order, and the MSIR type cache, which names a record
      by the route that first translates it, prints some records without
      their names (RTAllocator, TimeStamp, Procedure) or with them
      (PickleStubs); (c) an exported interface variable the module never
      uses is no longer registered, as `Value.Declare` skips it on master
      too: Unix loses 200 unused external declarations, MathPosix
      `signgam`, and DragonInt a type-table entry.  `.m3x` link
      information is identical.  The four risks in the plan: (1) order, as
      above, accepted as master's; (2) unused imported values, as (c);
      (3) no body is compiled twice (no variable got a slot in two
      procedures, checked with an instrumented compiler); (4) TextExpr's
      `InProc` is FALSE where the list is emitted, as before.
    - *Checks.*  m3tests 589/589 in C and MSIRObj modes (as before);
      `run-llvm-link-test.sh` 181/181; the type-table test passes.
      `LangInitMSIR`'s lazy `AddLocalMSIR` never made a slot (probed in
      the package builds and m3tests), so it is now a test that the slot
      exists.  Front-end time (`cm3 -times`, compiling plus garbage
      collection, median of three C-mode runs against the step-1
      compiler) is within noise: m3core +0.1%, libm3 -2.1%, m3front
      -1.1%.
  - **Step 2 done (2026-12-13, #70): the `load` method restored**, under
    master's names.  `ValueRep.load (): MSIR.Value` is back in master's
    place with `NoLoader` (ASSERT FALSE), and `Value.Load` is master's
    body returning the value, as MSIR has no evaluation stack.  The
    overrides: `Variable.Load` and the exported `Variable.LoadLValue`
    (each notes the variable used, declares it through `Value.Declare`,
    which replaces the lazy `RegisterExternMSIR`, and stores a deferred
    default first; neither adds a read barrier), `Constant.Load` (an
    array constant read from its image, anything else compiled in place),
    `EnumElt.Load`, `External.Load` and `Procedure.Load` (ProcExpr's
    body; `ProcExpr.CompileMSIR` is now `Value.Load`).  `Exceptionz` and
    `Formal` keep `NoLoader`, as no MSIR path loads them by name.  The
    callers are master's shape: `NamedExpr` and `QualifyExpr` decide the
    block barrier on a copied structure in the expression, as master's
    `Prep` does, then call `Value.Load`; both `LValueMSIR`s take a
    variable's address from `Variable.LoadLValue` (`CASE
    Value.ClassOf`); `VarExpr` calls `Variable.Load`.  Gone: the
    TYPECASEs on `Variable.T` in `NamedExpr.CompileMSIR`,
    `LValueMSIR`, `BitLocMSIR` and `QualifyExpr`'s `importDecl`,
    QualifyExpr's fold of an imported constant or enumeration literal,
    and the exports of `RegisterExternMSIR` and `ForceInitMSIR`.
    A named constant whose address is needed has its own lvalue path,
    `Constant.LoadLValue`, the counterpart of `Variable.LoadLValue`
    (NamedExpr's constant-lvalue code, moved): master's `CompileLV` calls
    `Value.Load` there, which in M3CG pushes a structured constant's
    address, but MSIR keeps values and addresses apart.
    `Value.NoteUsedMSIR` is gone.  A follow-up commit points
    `QualifyExpr.LValueMSIR`'s constant arm there too, so an imported
    structured constant used as an lvalue (`M.a[i]`, a READONLY actual, a
    copy) reads its image instead of a folded copy built in a stack
    temporary; generated code changes in 3 m3core units, 1 libm3 unit and
    64 m3front units, each hunk an inline construction replaced by the
    image (and, for a BOOLEAN array, an element read as the image's `i1`
    rather than the temporary's `i8`).  Nothing stores through it: a
    constant is not a designator, a READONLY formal is not written, and a
    large VALUE formal or VALUE open array is copied.
    - *Output.*  Across m3core, libm3 and m3front, 18 m3front units'
      `.msir` differ in C and MSIRObj modes, all by Q4: an imported
      constant array read through `QualifyExpr` (`TInt.Zero`,
      `TInt.One`, ...) is loaded from this unit's constant image, as a
      named one already was, instead of being built in a stack temporary
      element by element.  Two more units differ only in their C (the
      order of C typedefs, Module and ObjectType), as an imported
      variable's type is now compiled when the variable is first loaded.
      The `.m3x` of all three packages lists the same version stamps for
      every unit; only the order in which they are recorded changed.  m3core
      and libm3 code is otherwise identical.
    - *Checks.*  No MSIR abandon in the package builds or m3tests, so
      `NoLoader`'s ASSERT stands.  m3tests 589/589 in C and MSIRObj
      modes.  p104 counts `<*OBSOLETE*>` warnings: master's last comes
      from `CheckExpr.EmitChecks`, which folds the right-hand side before
      compiling it and so looks the name up again.  `EmitChecksMSIR`
      folded only when a range check was needed, and MSIR matched master
      only because QualifyExpr folded the constant itself; it now folds
      unconditionally, as master does (Tony, 2026-12-13), using the
      folded value only for the bounds.  `run-llvm-link-test.sh`
      181/181.  Front-end time (as for step 1, against the step-1
      compiler) within noise: m3core +1.7%, libm3 +1.2%, m3front -2.2%.
    **2027-01-02:** `LoadLValue` is a method too, `Value.T.loadLV`, called
    through `Value.LoadLValue` as `load` is through `Value.Load`; `Variable`
    and `Constant` override it and no longer export theirs, any other value
    gives a temporary that holds it, and `NamedExpr` and `QualifyExpr` no
    longer ask for the value's class.  A record constant now has an image, as
    an array constant has: `Constant.Image` keeps one address per constant
    and unit, in the constant itself, and `Load` and `LoadLValue` both use
    it.  A record whose value cannot be laid out is built at each use, as
    every record was, and so is a set.
    **Interfaces close to SRC's (Tony, 2027-01-02).**  The front end's
    interfaces stay as close to SRC 3.6's as they can, and enforce its
    abstractions the same way: a module exports only what others use and
    keeps its `T` private where SRC did, what does the job of something of
    SRC's has SRC's name, and a procedure that several values, types or
    expressions each have their own form of is a method.  So
    `Variable.SetLValue` (was `BindAddr`), `TipeMap.Finish`,
    `TipeDesc.Finish`, `WebInfo.Declare_indirect`, and the method
    `packConst` of expressions.  This is for master too, where the
    interfaces have also drifted.
  - **Step 3 done (2026-12-13, #71): a `capture` method on `Value`**.
    `ValueRep` has `capture (ca, written)` and `capture_init (ca)`
    (no-ops by default), reached through `Value.Capture` and
    `Value.CaptureInit`; the capture set is `M3.CaptureSet`
    (== `CaptureAnalysis.T`), as `M3.ExSet` is `ESet.T`, so ValueRep
    imports no capture module.  The overrides: `Variable.Capture` (an
    up-level variable is a capture, written if assigned),
    `Variable.CaptureInit` (what its initializer reads) and
    `Procedure.Capture` (a nested procedure named from another procedure,
    as a value or called: its frame variable by reference and its own
    captures, each with its own `written`).  Every other value captures
    nothing; a constant cannot name a nested procedure (2.6.15, checked
    by `Constant.Check`).  The callers: `NamedExpr.NoteCapture`,
    `ProcExpr.Capture` and `VarExpr.Capture`/`CaptureLV` call
    `Value.Capture`; `BlockStmt.Capture` and
    `Procedure.CaptureOwnScopeInits` call `Value.CaptureInit` on each
    value of the scope.  Gone: the TYPECASEs on `Variable.T` in all of
    them, the two copies of the propagation loop (NamedExpr's and
    ProcExpr's, whose test for module globals was already
    `CaptureAnalysis.Note`'s), `Variable.InitExpr`, and the TYPECASEs in
    `Procedure.FrameVar`, `Captures` (both now take a `Procedure.T`),
    `FrameVarOf` and `PreRegisterNestedCaptures` (`Value.ClassOf`).
    MSIRBuilder's capture maps are untouched (D23).
    - *Output.*  Byte-identical: the `.msir`, C, LLVM and `.m3x` of
      m3core, libm3 and m3front (old and new compilers on the same
      source) in C and MSIRObj modes, and caltech-other/magic's (B35) in
      both modes.  An assert that no `External` reaches the scope walks or
      `PreRegisterNestedCaptures` held through those builds and m3tests,
      and was then removed.
    - *Checks.*  No MSIR abandon.  m3tests 589/589 in C and MSIRObj
      modes (p035, p326, p376 among them); `run-llvm-link-test.sh`
      181/181.
  - **D23 done (2026-12-13, #72): MSIRBuilder node-agnostic, as master's
    `CG.m3`**.  Seven steps, each its own commit with byte-identical
    output.  (1) The read barrier is decided by the expression (it knows
    the type), not by the builder.  (2) A `Procedure.T` holds its
    `cg_proc`, reached through `Procedure.CGName` as in master (with
    master's `impl_peer` redirect, `used` and `Value.Declare`), and the
    call convention and argument modes come from MSIRType.  (3) Exception
    descriptors come from `Exceptionz`.  (4) A `Variable.T` holds its
    `cg_var`; the builder binds and reads the handle (B11 closed), and
    the per-context bindings described under lambda-lifting replace the
    maps keyed by node.  (5) A direct call's captures come from
    `Procedure.CaptureCallee`, so `Captures` is no longer exported; a
    closure with no frame is a NIL `Var` (the `hasFrame` flag is gone).
    (6) Type queries leave the builder, one group per commit: GC block
    maps (`MSIRType.BlockMap`, `ByteSize`, `LoadBarrier`); type links by
    UID (`RefType.CellUID` reduces an opaque type to its revealed REF);
    field addresses (`MSIRType.FieldOf` gives a field's MSIR facts and
    `MSIRBuilder.BuildFieldAddr` emits the address from them; `NoteSlot`
    in MSIRPuns); packed and atomic values as MSIR types
    (`MSIRBitLoc.Bits`, from `MSIRType.BitsOf` at the read, so a
    bit-field alias is extracted by `Variable.LoadWide` and the builder's
    `Load` abandons on one); and the type table's notes
    (`MSIRType.NoteType`, `DescribeTypes`).  (7) These notes.
    - *Imports.*  MSIRBuilder imports no front-end node module: not
      Value, Variable, Procedure, Type, RefType, OpenArrayType,
      RecordType, ObjectType, Field or TipeMap.  What remains is what
      master's CG imports or the MSIR side of the front end: RunTyme,
      M3RT, Target, Error, Scanner, Host, M3CG; MSIR, MSIRType, MSIREmit
      and MSIRBitLoc.  MSIRType and MSIRBitLoc import Type, as they must
      (they translate types), so the builder reaches it only through
      them.
    - *Output.*  Byte-identical at every step: the `.msir`, C, LLVM and
      `.m3x` of m3core, libm3 and m3front in C and MSIRObj modes (on
      ARM64_DARWIN or AMD64_LINUX).  Steps 5–7 also checked as one chain
      on top of the #77 fix.
    - *Checks.*  No MSIR abandon; `msir-verify` clean.  m3tests 589/589 in
      C and MSIRObj modes after each step (590/590 for the chain, with
      #77's test); `run-llvm-link-test.sh` 181/181.  Front-end time for m3front within noise: 16.80 s against
      17.34 s before D23 and 16.61 s after step 4 (mean of three
      interleaved runs each, ARM64_DARWIN, spread ±1.5 s).
- **2b, cell ownership done; B1 fixed** (`cd64dbadc6`).  As in CG, a
  module emits typecells only for REF/OBJECT types whose cells no other
  unit owns: `Type.IsForeignCell` (predefined, or an imported unit's full
  cell) sends NEW/RAISE through `RefType.TypecellMSIR` to a TypeLink, and
  foreign supertypes, re-declared types and inherited revelations are no
  longer copied.  The owning cell carries its brand (`Type.OwnsCell`).
  Branding first crashed the stage-2 cm3: an unbranded local copy
  registered first made the owner's branded cell a duplicate
  (DuplicateBrand); then a re-declared inherited revelation reached
  RTLinker before its cell (MissingType).  New m3test p300.
- **2b done.**  `Typecell.T` (`m3front/src/types/Typecell.i3`) describes
  the data parts of a REF or OBJECT typecell: uid, fingerprint, traced,
  kind, data size and alignment, the three byte programs (type map, GC
  map, pickle description), brand, name, the open-array and object
  extensions.  `RefType.Describe` and `ObjectType.Describe` build it; the
  CG `InitTypecell`s and the MSIR `InitTypecellMSIR`s both write it out.
  The code parts (init proc, link proc, default methods) stay per path.
  `TipeMap.Emit`/`TipeDesc.Emit` let CG emit the finished bytes, so the
  CG output does not change (libm3's C is byte-identical).  The REF
  descriptor moved from MSIRBuilder to `RefType.TypeDescMSIR`, taking
  `RefMapBytes`, `RefPickleDescBytes`, the `SetRefInitProcGen` callback
  (2c) and the dead `ObjectTypeCellRef`/`ArrayTypeCellRef` with it;
  `TypecellMSIR` no longer takes sizes from its NEW/RAISE callers.
  `MSIR.TypeDesc` loses `dataOffset` and `methodOffset`, which
  `MSIRToLLVM` never wrote (it emits 0 and RTLinker fills both in).
  Changes on the MSIR side: a REF cell's size and alignment come from
  the REF type as in CG, not from each caller's view of the stripped
  referent (they differed only for `REF BITS n FOR T`); REF cells now
  carry `TC_name`.
- **Found on the way:** MSIR has block parameters (D20) but `MSIRToLLVM`
  never lowers them to phis, and nothing in the front end uses them; loops
  use alloca counters, which the lowering hoists to the entry block.

Scope: `git diff d2108205fd msir` (master merged in) over m3front, m3middle,
m3-sys/msir and the cm3 driver.  Four independent read-only reviews, with the
most serious findings spot-checked against the code.  Nothing built.

#### Summary

- **Holding:** the `*Rep` interfaces are still imported only within their own
  subsystems.  Every expression and statement kind adds `compileMSIR` /
  `capture` methods to ExprRep/StmtRep and dispatches through Expr/Stmt, which
  is the intended pattern.  The `m3-sys/msir` package imports nothing from
  m3front, keeps every IR handle opaque and is lowered only through its own
  API.
- **Not holding:** where MSIR needs per-type or per-node behaviour that CG
  gets from a TypeRep/ExprRep method, it was mostly added as exported
  procedures, cross-module probes, or code in MSIRBuilder that inspects node
  and type shapes.  Several of those copies already disagree with the CG
  path.  The MSIR layer and the front end now import each other, and MSIR
  piggybacks on the CG pass's state and ordering (see O17).

#### 1. Bugs (no judgement call needed)

| # | Where | Problem |
|---|-------|---------|
| B1 | `MSIRToLLVM.m3:3608` | **Fixed** (`cd64dbadc6`). `TC_brand_ptr` always `null`: BRANDED types lose their brand at runtime. |
| B2 | `UserProc.m3` `LValueMSIR` (~582) | **Fixed** (`24f1f7ca59`). Method-call args compiled with `Expr.CompileMSIR`, not `Formal.EmitArgMSIR`: VAR/READONLY/open-array modes ignored. |
| B3 | `ObjectType.m3:805` `GenInitProcMSIR` | **Fixed** (`5f1a89dc08`). Skips fields with no explicit default but `InitCost > 0` (CG calls `Type.InitValue`), and skips packed fields (`:931`). |
| B4 | `RecordType.m3:584` | **Fixed** (`5f1a89dc08`). `GenInitMSIR` silently skips non-byte-aligned fields. |
| B5 | `MSIRBuilder.m3` maps | **Fixed.** Fixed-size tables silently dropped entries when full: a module with more than 256 globals built a program that failed at run time. The module-wide maps (`procMap`, `captureMap`, `globalMap`, `shimMap`) now grow; the per-procedure `varMap` and the exit and cleanup stacks abandon on overflow. `captureMap` was also never reset between modules, so in one compiler run it filled across a package; `BeginModule` now resets it. |
| B6 | `WithStmt.m3` `CompileMSIR` | **Fixed.** Paths that could not bind the alias (no value, no lvalue, untranslatable type, no local slot) returned without `Abandon`, silently omitting the WITH body. Each now abandons the procedure. |
| B7 | `Tracer.m3`, `Variable.m3`, `BlockStmt.m3` | **Fixed.** `<*TRACE*>` was ignored under MSIR: no trace node overrode `msir_apply`, the MSIR variable and formal initializers never scheduled a trace, and module and block traces were never pushed. Variable and block trace nodes now compile their call under MSIR; `LangInitMSIR`/`UserInitMSIR` schedule traces where `LangInit`/`UserInit` do; `InitValuesMSIR`, `GenBodyMSIR`, the module body and `BlockStmt.CompileMSIR` emit, push and pop them at the C path's points. |
| B8 | `QualifyExpr` `LValueMSIR` + `SubByteStoreMSIR` | **Fixed.** Base designator evaluated twice for sub-byte stores (three times under INC): `a[f()].bits := x` called `f` twice (confirmed by test, also for packed array elements and bit-field WITH). Designators with no byte address now have one visitor, `bitLocMSIR` (replacing `storeMSIR` and the exported `QualifyExpr.BitFieldBaseMSIR`), which evaluates the base once and returns an `MSIRBitLoc.T`; assignment, INC/DEC, reads and WITH all go through `MSIRBuilder.ExtractBitLoc`/`InsertBitLoc`. `LValueMSIR` now decides "no byte address" before evaluating anything. Nested packed records (`a[i].f.b`, `f: BITS 13 FOR RECORD`) and WITH over packed elements work as a result. |
| B9 | m3core `runtime/common/m3makefile` | **Fixed.** The ABI guard keyed on `"MSIRObj"` only, so an MSIRAsm-built m3core defined the CG marker while its objects referenced the MSIR one, and could not link. It now keys on both MSIR modes, matching `Target.BackendMSIRSet`. |
| B10 | `Variable.m3` `StoreInitMSIR` / `ForceInitMSIR` | **Fixed.** Initializer stores widened a narrower value with ZExt whatever its sign. Not observed in practice (initializer values arrive at machine width), but wrong for a signed value. Now `CoerceToMSIR` (SExt for signed kinds); the duplicate in `ForceInitMSIR` went with that procedure, which had no callers. |
| B11 | `Variable.AddLocalMSIR` | **Fixed.** MSIR set `t.indirect := FALSE` on a WITH alias it bound by value; the C walk reads that field (`Split`, `LoadLValue`) and compiles nested procedures after the MSIR walk. MSIR no longer writes it: the varMap entry records the by-value binding. Rule (adjudicated): the MSIR walk reads front-end `Value`/`Variable` state but never changes it.  **Superseded (Tony, 2026-12-13).**  The rule's reason was the C walk reading the same fields in the same compilation; since 6b.4 there is one walk, so it has lapsed.  As master's variables carry their `cg_var`, values carry their own MSIR handles and lowering state, and MSIRBuilder's maps keyed by `Variable.T` go (D23).  **Closed (D23 step 4, 2026-12-13):** a `Variable.T` holds its `cg_var`, and the builder binds and reads the handle, never the node. |
| B12 | `Procedure.m3` | **Fixed.** Three copies of the capture computation, and GenBody's retry omitted `CaptureOwnScopeInits`. One `NestedCaptures(p)` now serves `PreRegisterNestedCaptures`, `GenBodyMSIR` and the retry. |
| B13 | `Procedure.FilterOwnScope` | **Fixed.** Only p's own scope and its outermost block were filtered from p's captures, so a local of an inner block (or a FOR or WITH variable) used by a procedure declared there became a spurious capture parameter of p, and calls to p were miscompiled. The filter now keeps only variables whose scope encloses p (`Scope.Encloses`). |
| B14 | `Inc.m3`/`Dec.m3` `CompileMSIR`, `AssignStmt` sub-byte path | **Fixed.** No range check on INC/DEC (any designator) or on a sub-byte assignment, where the CG path checks the new value against the designator's bounds. INC and DEC now share `Dec.UpdateMSIR`, which computes at INTEGER/LONGINT width (widening by the designator's sign, since a `[0..255]` field's storage type can be a signed i8) and calls `CheckExpr.EmitBoundsMSIR` exactly where CG emits `Check_lo`/`Check_hi`. |
| B15 | `Procedure.PreRegisterScopeCapturesMSIR` | **Fixed.** Capture pre-registration covered only the procedures declared directly in a scope, not those in its inner blocks, so a procedure P calling a block-local Q missed Q's captures: P got an outer variable that Q writes by value. Pre-registration now covers every procedure declared within the scope at any depth (`Scope.Within`). |
| B16 | `QualifyExpr` / `MethodExpr` | **Fixed.** A method used as a procedure value (`T.m`, a qualify expression, or its folded `MethodExpr`) was unsupported, so the procedure abandoned. `MethodExpr.LoadMSIR` now loads T's binding from its typecell's defaultMethods table, as `Compile` does, including an opaque holder's run-time method offset; `MethodExpr.compileMSIR`, `QualifyExpr.CompileMSIR` and the static-call path share it. |
| B17 | `MSIRBuilder.Abandon` / `MSIRToM3CG.Lowerable` | **Fixed.** An abandoned procedure is emitted as an `unreachable` stub, and `@M3msircg` still lowered the unit, so the program failed at run time where the C code was correct, and the ladder counted the unit as lowered. Abandon now marks the module incomplete, so the unit falls back to C. |
| B18 | `CaseStmt.CompileMSIR` | **Fixed.** MSIR flattened and collapsed `p.tree` in place; in the parallel mode the C walk could then compile a nested procedure's CASE from the rewritten tree. MSIR now works on its own sorted, collapsed copy (`SortedCopy`). |
| B19 | write-barrier container | **Fixed** (with review 2c). The global pending container leaked between designators: `SUBARRAY(pq.heap^, 1, n) := e` (libm3 `PQueue.mg:94`) dirtied `pq` (left over from evaluating `pq.heap`) instead of the array receiving the references, a missed barrier; and a store through `p^` for a traced `p` dirtied nothing (e.g. `SUBARRAY(new_sp^, ...) := ...` in Pickle). `DerefExpr` now reports `p` as the container, as the C path's `PrepLV` does. Across libm3, only `gc.dirty` operands change (11 modules). |
| B20 | `SubscriptExpr` (3 sites) `ClearAbandoned` | **Fixed.** These tried the base as an lvalue and, if that abandoned, cleared the abandon and retried it as a value; since B17 the module was already marked incomplete, and one site returned a silent NIL when the base had no lvalue. Now a NIL lvalue falls back to the value path, an abandon propagates, and `ClearAbandoned` is gone: an abandon is final. |
| B21 | `ReturnStmt.CompileMSIR` | **Fixed.** `RETURN e` did not range-check `e` against a subrange or enumeration result type: `RETURN hi - lo` from a `CARDINAL` procedure returned a negative number where the C path faults (Compile checks via `Marker.EmitReturn` -> `AssignStmt.DoEmit`). Found by comparing link information (O17 (B)). `Check` now records the result type on the statement and `CompileMSIR` checks against it; a stopgap, replaced by D29a step 1: `ReturnStmt.CompileMSIR` now asks `Marker.ReturnVar`. |
| B22 | `NilChkExpr.CompileMSIR` | **Fixed.** MSIR dropped the explicit NIL check that `Compile` emits when a reference is used at an unknown offset or beyond the first readable page (`Target.First_readable_addr`), relying on a hardware fault. On macOS the low 4 GB are unmapped, so a NIL dereference still crashed (as a segmentation fault rather than the runtime error); on targets that map memory above the first page it could read or write memory silently. Found by comparing link information (O17 (B)): the C build imports `ReportFault` where MSIR did not. |
| B23 | `QualifyExpr.LValueMSIR` (object field), `MSIRBuilder` indirect calls | **Fixed.** Two more explicit NIL checks the C path makes and MSIR did not: before loading an object field whose offset is known only at run time (an opaque supertype; `Compile` calls `Check_nil` before `OTC_dataOffset`), and, under `Host.doProcChk`, before an indirect call (`CG.Gen_Call_indirect`), now `MSIRBuilder.CheckCallee` in `EmitCallIndirect`, `EmitMethodCall` and `EmitClosureCall` (which read the closure marker through a NIL pointer first). |
| B24 | `Formal.EmitArgMSIR` (VALUE scalar) | **Fixed.** A VALUE argument was not range-checked against a subrange formal: `Card (-3)` for a `CARDINAL` formal passed -3, where `GenOrdinal` faults (libm3 `LowPerfTool` passes an INTEGER file descriptor to a C `int`). Now checked with `CheckExpr.EmitChecksMSIR`. Found by comparing link information. |
| B25 | `CheckExpr.EmitChecksMSIR` | **Fixed.** It took the bounds of the unfolded expression, so `RETURN -1` from a `[-1..1]` procedure (libm3 `Point.Compare`) got a needless range check; `EmitChecks` folds first (`Expr.ConstValue`). Harmless (extra checks only), found by comparing link information. |
| B26 | `AssignStmt.CompileMSIR`, `MSIRBuilder.LookupVarRaw` | **Fixed.** Barriers MSIR emitted where the C path does not: a write barrier on a store whose value cannot hold a traced reference (`wr.buff := NIL`; `Compile` passes `traced := rhs_info.isTraced`), and a read barrier on a captured local of an enclosing procedure (stack storage; `NamedExpr.Compile` barriers only global or indirect variables). Both rules now follow the C path's. Harmless (extra barriers only), found by comparing link information. |
| B27 | `MSIRBuilder.EmitClosureCall` | **Fixed.** Under `Host.doProcChk` the procedure pointer was NIL-checked twice (once for the closure test, again in the direct path's `EmitCallIndirect`), and the closure path checked its shim pointer, which is never NIL. One check now, before the closure test. |
| B28 | `SubscriptExpr.LValueMSIR`, `BitLocElemMSIR`; `Subarray.LValueMSIR` | **Fixed.** Under `Host.doRangeChk`, C checks an open-array subscript against the dope's size (`Check_index`, SubscriptOutOfRange) and a SUBARRAY's start+len against the source's length (`Check_hi`, ValueOutOfRange). MSIR did neither, so out-of-range stores and loads went through. Found from the `ReportFault` differences in m3front's .m3x parity. `CheckIndexMSIR` now checks every open-array subscript (full, partial and packed, and constant open arrays held as fixed arrays); `CheckRangeMSIR` checks SUBARRAY of a fixed, open or constant open source. |
| B29 | `AssignStmt.EmitRTCheckMSIR` | **Fixed.** C checks a value assigned to a typed location through one dispatcher (`AssignStmt.DoEmit`/`EmitRTCheck`): an ordinal's range, a reference's implicit NARROW, a nested procedure's assignability. MSIR hand-rolled the range check at some sites only, so it never narrowed on assignment, initialization, RETURN or RAISE, and skipped the range check on initializers and RAISE arguments. Found from m3front's missing `CheckIsType` imports (O17 parity). `EmitRTCheckMSIR` mirrors `EmitRTCheck`'s dispatch and is called where C calls it: AssignStmt, Variable initialization, ReturnStmt, RaiseStmt. VALUE arguments were already narrowed (Formal wraps them in a NarrowExpr). |
| B30 | `builtinWord` Extract, Insert, LeftShift/RightShift, LeftRotate/RightRotate | **Fixed.** C range-checks the bit operands of these Word and Long builtins: Extract and Insert need CARDINAL `i` and `n` with `i + n` at most the word size, and the shifts and rotates need `n` in `[0..Size-1]` (ValueOutOfRange). MSIR emitted none of these checks, so an out-of-range operand returned garbage (the shifts masked `n` to its low bits). Found from the `ReportFault` imports of m3core's `Word` and `Long` (O17 parity). `CheckBitsMSIR` (Extract, Insert) and `EmitChecksMSIR` on `n` (shifts, rotates) now make C's checks. |
| B31 | `Formal.GenValueOpenArgMSIR` | **Fixed** (decided by Tony, 2026-11-23: follow C).  A VALUE open-array argument of run-time size was copied with a dynamic `alloca` at the call site; C copies it to the traced heap (`Variable.CopyOpenArray`, `RTHooks.AllocateOpenArray`).  The stack copy could overflow a forked thread's small stack (4096 words by default), and a dynamic `alloca` is freed only when the caller returns, so a call in a loop grew the stack on every iteration.  `Variable.CopyOpenArrayMSIR` now makes C's heap copy; copies of static size stay on the stack, as in C.  An array constructor of run-time shape follows the same rule (B109).  It left one .m3x difference in m3front: C also took the heap path for an *empty* array constructor (`Formal.PrepArg` tested `actStaticSize > 0`), e.g. the default `methods := ARRAY OF TEXT{}` of `MSIR.NewTypeDesc`.  Fixed in C instead (#1342, also on msir): an empty actual is static.  m3front's .m3x now matches C's. |
| B32 | `MSIRBuilder.AggByteSize` | **Fixed.** Found by running MSIRObj m3tests at `-O3` (p280: records passed by value from misaligned and short packed fields came back as garbage).  Storing a record or array value into a wider packed field (`BITS 23 FOR RECORD c1, c2: CHAR END`) spills it and reassembles its bytes, clamped to the value's size; but `AggByteSize` added a struct's last field offset, which `MSIR.Field` gives in bits, as bytes, so the clamp never applied and the spill was read past its end.  Unoptimised the extra byte was whatever the stack held; at `-O3` LLVM treats the out-of-bounds read as undefined.  The offset is now converted from bits. |
| B33 | `ArrayExpr.ConstEltMSIR` (m3-libs/sgml) | **Fixed.**  The compiler crashed (NIL dereference in `addInsn`) compiling sgml in MSIRObj mode.  Found by the std-package parity run (2026-11-26).  sgml's `SymSet` is a constant array of multi-word sets; its elements were compiled with `SetExpr.CompileMSIR`, which builds a multi-word set from set intrinsics, and a global's initializer has no block for them.  A set element now takes SetExpr's pure literal (`GenLiteralMSIR`, `[N x i64]` words), as `Constant.DeclareGlobalMSIR` already did for a single set constant; the array's element type is the literal's (M3's stride, where `i192` would pad to 32 bytes), and an element address is retyped to the set's wide integer.  m3test p319. |
| B34 | nested procedure result as an lvalue (caltech-other/simplegrid `SimpleGrid.Rectify`; m3-libs/arithmetic `Interpolation.mg` `CubicHermite.InterpolatePiece`) | **Fixed.**  "lvalue of nested proc result not yet supported in MSIR": `UserProc.LValueMSIR` gave up on the address of a nested procedure's result, e.g. `Rect()` passed to a READONLY formal.  A nested call now takes the method and indirect path: `CompileMSIR` (which passes the captures) and a spill to an alloca.  Both packages build.  m3test p320. |
| B35 | `BuildClosureValue` (caltech-other/magic `MagCell.FlatMapAll.Recurse`) | **Fixed.**  A nested procedure used as a value (passed, not called) did not give its captures to the procedure enclosing it, so a variable only it used (`args`, from two levels out) was missing when its closure was built.  `ProcExpr` now propagates them, as `NamedExpr.NoteCapture` does.  m3test p326. |
| B36 | statement in m3-libs/deepcopy `DeepCopy.Copy` | **Fixed.**  `<*DEBUG*>` had no MSIR lowering ("unsupported statement"), so a procedure containing one was abandoned.  `DebugStmt.CompileMSIRStmt` does as `Compile`: with `Host.doDebugs`, the messages as an open array in the frame passed to `RTHooks.DebugMsg (module, line, msgs)`, under the condition if any.  m3test p325. |
| B37 | m3-comm/udp `UDPPosix.Len` | **Fixed.**  `LOOPHOLE (cstr^, CHAR)` loaded the designator at its own 8-bit width, so comparing it with `'\000'` (an ordinal at machine width) failed verification.  An ordinal LOOPHOLE now takes the bits at the destination's storage width and extends to its compute width (`LoopholeExpr.CompileMSIRWide`). |
| B38 | m3-sys/cm3ide `Default.Init` | **Fixed** by B47: `cm3ide` compiles under MSIR. |
| B39 | m3-ui/webvbt `HTMLParser` module body | **Fixed.**  `FOR i := FIRST (Element.T) TO LAST (Element.T) DO EVAL tags.put (Element.Strings[i], i) END`: a FOR variable whose address is taken keeps its storage-width slot (`AddLocalMSIR`), but `ForStmt` stored its machine-width counter there (and over a byte-sized type could have wrapped).  The counter is now a separate wide slot, copied narrowed into the variable each iteration; and an enumeration actual that is not a designator is fitted to a READONLY formal's width.  m3test p327. |
| B40 | caltech-parser/cit_util `LRVector` | **Fixed.**  Open-array equality of LONGREAL elements emitted `icmp` on doubles.  As `CompileTest`, a float element now compares as a float (`fcmp oeq`). |
| B41 | caltech-other/boxes `GridPointSetRoutines` | **Fixed** by B42 (same cause: a constant array of imported procedures, `Sorter = ARRAY Dim OF Comparer {ComparX, ComparY}`); a reproducer of the pattern compiles and runs under MSIR. |
| B42 | m3-sys/m3cgcat `Main` | **Fixed.**  `CONST Inhale = ARRAY OF Inhale_t {M3CG_BinRd.Inhale, M3CG_Rd.Inhale}`: MSIRToLLVM declared external procedures used by calls and global initializers but not those in constant arrays.  `CollectExterns` now scans the module's constant arrays. |
| B43 | m3-tools/m3tk `M3CParse` | **Fixed.**  A constant record holding a multi-word set: the struct type declares the field `i256`, but the constant gave it as its `[4 x i64]` words.  MSIRToLLVM writes such a field as one hexadecimal integer literal (`i256 u0x...`). |
| B44 | `SetExpr.CompileMSIR` (one-word set ranges) | **Fixed.**  Found writing p320.  A one-word set constructor with a non-constant range, `Small {0 .. h}`, ran to the top of the set: its upper mask was an arithmetic shift right of all ones, chosen to match the C back end, which had the same bug (M3C emitted M3CG's logical `shift_right` as C's signed `>>`; fixed on master, #1386, m3test p321).  The mask now uses `ILShr`, as the multi-word path does. |
| B45 | m3test p034 (aggregate `=` of records with padding) | **Fixed.**  MSIR compared records and arrays byte by byte whatever their layout; field stores never write padding, and LLVM leaves a struct value's padding undefined, so equal records could differ there.  `EqualExpr.EqualBlockMSIR` now does as C's `CompileTest`: `memcmp` for a solid component, field by field and element by element otherwise. |
| B46 | m3-tools/m3tk `M3CExpValue.Eval` | **Fixed.**  ISTYPE yielded an `i1` where BOOLEAN expressions yield machine width, so comparing it with another BOOLEAN failed verification.  `IsType` widens its result as `=` and `#` do. |
| B47 | caltech-parser/cit_util `IntSetBits.Delete` | **Fixed.**  Reading a WITH alias of a packed element (`WITH d = a[i]`, `a: ARRAY OF BITS 8 FOR BOOLEAN`) loaded the alias type's width (`i1`) through a pointer to the storage (`i8`).  `LookupVarRaw` loads at the storage width and fits to the alias's value type. |
| B48 | m3tests c064 | **Fixed.**  NIL stored into a traced field (`x.y := NIL`, `y: REF INTEGER`) was retyped to the slot's element type: a `gc_slot T` holds a `gc_ref T`, but its element type is `T`, so it became `store i64 null`, which llc rejects.  AssignStmt retypes NIL to `gc_ref T` for a `gc_slot`.  Found when the c tests (master #1409) first ran through MSIR. |
| B49 | m3tests c017 | **Fixed.**  TYPECASE's "unreachable case" and "unreachable ELSE in TYPECASE" warnings were given only by `TypeCaseStmt.Compile`, so the compiler's output depended on the path.  `CompileMSIR` gives them at the same points. |
| B51 | m3tests p333 | **Fixed.**  `CheckExpr.EmitChecks` warns "Value out of range--low/high" when a value's bounds lie wholly outside the checked range; `EmitChecksMSIR` made the same check silently, so p333 printed a warning fewer through MSIR, and its expected output recorded MSIR's.  `EmitChecksMSIR` warns under the same conditions. |
| B50 | m3tests p314 `Nested` | **Fixed (design agreed with Tony, option (a)).**  A nested procedure that wrote through a packed WITH alias (`WITH w = outs[1].f`, a 13-bit field not on a byte) could not capture it: captures pass a variable's address or value, and a bit-field alias (B47) has neither.  When a nested procedure uses such an alias (`Variable.IsUpLevel`), `BindVarBitField` stores the run-time parts of its location, base and idx, in a two-word view slot and records the alias with its static parts (bitOff, width, type, containerBits) in a module-level table.  The capture passes the view's address: one parameter per captured variable, as before.  The nested procedure's prologue rebinds the alias from the view with the recorded static parts, so the existing `ExtractBitField`/`ExtractBitFieldDyn` paths serve it, and `MSIRBitLoc` gains only the `view` field.  Read-only scalar aliases, which were captured by value, now go by view too, so every captured bit-field alias is handled one way.  New test p336: a packed field and a dynamic packed element, by direct call, closure, two levels down, and read-only. |

#### 2. Abstraction violations by theme

##### 2a. Node internals exported for MSIR (expressions)
- `QualifyExpr.i3`: `LhsExpr`, `MethodSlotBase`, `ObjTypeMethod`, `MethodHolder` hand out
  `lhsExpr`/`holder`/`objType`; `UserProc` rebuilds vtable/default-method dispatch from them.
  Fix: a QualifyExpr operation returning the resolved callee and receiver.  **Done.**
- `ArrayExpr.i3`: `EltCount`/`Elt` let MSIRBuilder walk constructor elements and
  re-implement "repeat last element" (`MSIRBuilder.m3:2320-2650`).  Fix: move into
  `ArrayExpr.genLiteralMSIR`/`compileLValueMSIR`; drop the accessors.  **Done.**
- `TextExpr`: MSIR literals call `SetUID` (CG global-data allocation); `MSIREmit`
  iterates the CG literal table via `LiteralCount`/`LiteralExpr`.  **Done**:
  `TextExpr.CompileMSIR` adds the literal to the MSIR module itself
  (`MSIR.ModuleAddTextLit`, which now deduplicates equal literals), so the CG
  table is the C walk's alone; the transfer and the two accessors are gone.
- Sub-byte stores dispatched by probing four modules in turn (`AssignStmt`, `Inc`,
  `Dec`) instead of an Expr method; `EmitUseFailureMSIR` likewise.  Fix: ExprRep
  methods `storeMSIR`, `checkUseFailureMSIR`.  **Done**; `storeMSIR` has since
  become `bitLocMSIR` (B8), which also serves reads, INC/DEC and WITH.
- `RecordExpr.TryConstFieldMSIR` / `TryCompileConstMSIR` duplicate `genLiteralMSIR`.  **Done.**

##### 2b. Per-type behaviour re-implemented outside TypeRep (types/values)
- Default initialisation: `RecordType.GenInitMSIR`/`GenInitArrayMSIR` (also handling
  arrays and scalar subranges), `Variable.GenScalarInitMSIR`, `ObjectType.GenInitProcMSIR`,
  `RefType.GenInitProcMSIR`.  Divergences B3, B4.  Fix: `initValueMSIR` method on
  `TypeRep.T`, overridden per type constructor, dispatched via `Type.InitValueMSIR`.
- Typecells: built in parallel by ObjectType, RefType and MSIRBuilder; brand lost (B1);
  `ObjectType.m3:1063` invents a `dataOffset` CG leaves to RTLinker.  Fix: one
  backend-neutral typecell description per type constructor, consumed by both.
  **Done** (`Typecell.T`; see Progress).
- `RefMapBytes`/`RefPickleDescBytes` in MSIRBuilder duplicate RefType's.  **Done.**

##### 2c. Two-way layering between front end and MSIR layer
- Type, RefType, ObjectType, RecordType, UserProc, Variable, Formal, Procedure,
  Revelation and Module import MSIRBuilder/MSIREmit, while MSIRBuilder imports
  Variable, Formal, Procedure, RefType, ArrayExpr, RecordExpr and keeps maps keyed
  by `Variable.T`/`Procedure`.
- Capture results live in the builder and are read back by front-end analysis
  (`UserProc.Capture` -> `MSIRBuilder.GetProcCaptures`; `NamedExpr.m3:470`).
  **Done**: a nested procedure's captures live on its `Procedure.T`
  (`Procedure.Captures`); the front end passes them to
  `MSIRBuilder.EmitNestedCall` and `BuildClosureValue`, and the builder's
  `captureMap`, `RegisterCaptures`, `GetProcCaptures` and fixpoint flag are
  gone.  As before, a procedure's list is fixed once its body is compiled.
  libm3 and m3quake MSIR are byte-identical before and after.
- `MSIRBuilder.SetRefInitProcGen` callback guards a cycle that doesn't exist
  (MSIRBuilder already imports RefType).  **Gone** with 2b.
- Global side channel `SetPendingContainer`/`TakePendingContainer` between lvalues
  and Assign/With.  **Done**: `compileLValueMSIR (VAR container)` returns the
  heap object holding the lvalue, `Expr.HeapLValueMSIR` hands it to the stores
  that need it (assignment, VAR arguments, atomics, WITH), a WITH alias's comes
  from `MSIRBuilder.VarContainer`, and the global with its save/restore and
  "discard stale" calls is gone.  Fixed B19 on the way.

##### 2d. MSIR depends on the CG pass (overlaps O17)
- `BlockStmt.CompileMSIR` calls `Scope.InitValues`, re-running `LangInit`/`UserInit`
  and CG `Tracer.EmitPending`; `Variable` patches this with `msirInitDone`.
- Hook points inside CG emission: `Variable.Declare:1007`, `Revelation.GenList:610`,
  `Type.GenCells:878` (+ `GenCellsMSIR` scan), `Module.BuildImportLink:1225`.
- Mode detection by side effect: `p.cg_proc # NIL` (`Procedure.GenBody:913`) and
  `M3CG_DoNothing.New` returning NIL procs as a signal; `M3CG_Check` special-cases
  `M3CG_DoNothing`; Builder bypasses `M3Backend.Open`; the driver imports
  `MSIREmit.SetLLOutPath` instead of using the front-end environment.
- `Revelation.AddInheritedMSIR`/`GenCellsMSIR` re-emit interface content in the
  module unit because "the module .ll overwrites the interface .ll": a file-naming
  problem patched in front-end semantics.

##### 2e. Runtime (RT0) layout written out by hand
- `MSIRToLLVM.m3:3316` `OTC_defaultMethods_BYTES = 136` (64-bit literal next to
  `M3RT.OTC_methodOffset`); `MSIR.i3:509` `MI_nFields = 13` vs front end's
  `M3RT.MI_SIZE`; field tables `:3038-3108`, `:3897-3918`; `RH_*` offsets `:7-11`;
  exception descriptor `{i64, ptr, i64}` (`:4602`); open-array dope in
  `Formal.m3:1557,1772`, `RefType.m3:429`; method dispatch in `UserProc:331`.
- `M3C.m3:3163` third copy of the stack-walker target list (use `Target.Has_stack_walker`).
- **Done** under D24 (`db7908eb1d`): the field tables are checked against `M3RT`
  once per run, the remaining offsets and sizes come from `M3RT`, and M3C uses
  `Target.Has_stack_walker`.

#### 3. Clutter on the public branch

- 7 Claude session transcripts (~1.6 MB) at the repo root, `m3-sys/cm3/`,
  `m3-sys/msir/`, `m3-sys/msir/test/` (checked: no emails, credentials, Defence
  names or mail-tool use; only a generic Claude Code API-key warning).  **Done**
  (no longer tracked).
- `m3-sys/msir/test/smoke/smoke-realrt` (1.2 MB binary).  **Done** (no longer tracked).
- 33 editor backups `*.~<sha>~` across m3front.  **Done** (the last tracked one,
  `m3middle/src/Target.m3.~f10c3866f4~`, removed).
- Dead code: `Variable.BitSize`, `Variable.ForceInitMSIR`, `ObjectType.FillOwnMethodNames`,
  `SetExpr.GetWordBitMask`, `TextExpr.IsTextExpr`, `Variable.m3:1632` (`IF FALSE AND`),
  `Expr.TaCaptureLV`/`TabCaptureLV`; stale comments (MSIREmit env var, ExprRep note).
  **Done**, with `MSIRBuilder.EmitIndirectGlobalInit` (a no-op with no callers).
  `TaCaptureLV`/`TabCaptureLV` stay: they are ExprRep's default `captureLV`
  methods.
- `CG.m3:3597` `Index_bits` change and `TFloat` precision change alter the C backend
  and belong in separate, upstreamable commits.

#### 4. Judged fine

ExprRep/StmtRep additions (dispatch methods only); CallExpr method registration;
CompareExpr/EqualExpr moving to a local `Op` enum (reduces CG coupling); narrow
queries (`EnumType.EltList`, `ObjectType.FieldList`, `RefType.ReduceToRef`,
`M3WString.GetChar`); `CaptureAnalysis` using `Variable.IsUpLevel`; GC/type maps via
`Type.GenMap`/`GenDesc`; `Target.i3` additions; MSIRObj/MSIRAsm fitting Builder's
mode structure; `MSIRToLLVM.Module(forRuntime)`; verifier/printer use only the API;
ABI marker design.

### CG coverage audit (2026-11-29)

Asked before D25 step 6b deletes the CG walk: is there anything the CG walk
produces that MSIR → M3CG does not?  Four probes, on `msir-6a` (step 6a,
MSIR → M3CG the default for every M3CG backend), ARM64_DARWIN, C mode:

1. *Op mix.*  14 packages (m3core, libm3, set, sysutils, m3middle, m3linker,
   m3quake, m3front, m3back, msir, tcp, netobj, sgml, m3tk) built twice with
   `@M3m3cgtext`, once through the CG walk (`@M3nomsircg`) and once through
   MSIR, and the M3CG op counts compared.  1,957 units each way.
2. *Method inventory.*  Every M3CG_Ops method the front end calls, against
   what MSIRToM3CG calls.
3. *Abandon sites.*  The 183 places MSIRBuilder and the front end's MSIR
   emitters give up on a unit (56 "unsupported", 31 internal guards; the
   rest are type or shape mismatches that should not arise).
4. *Probes.*  Small programs for constructs the inventory flagged: address
   constants, LOOPHOLE to an open array, packed subscripts and objects, array
   shape assignment and return, VALUE formals, big packed arrays, LONGINT
   CASE and FOR, WIDECHAR CASE, wide SET constants in records.  All lower and
   run correctly except where noted below.

**Op mix.**  MSIR emits 5.36M ops against CG's 2.62M (×2.05).  Ops the CG
walk emits that MSIRToM3CG never does:

| Group | Ops (CG count) | Meaning |
|---|---|---|
| Type declarations | `declare_formal` 95k, `declare_proctype` 49k, `declare_typename` 43k, `declare_field` 34k, `declare_enum_elt` 30k, `declare_method` 14k, `declare_opaque` 14k, `declare_record` 8k, `declare_indirect` 8k, `declare_pointer`, `declare_subrange`, `declare_open_array`, `declare_enum`, `declare_array`, `declare_packed`, `declare_set`, `declare_raises`, `reveal_opaque`, `declare_exception` | **Gap (B52).**  `Type.Compile`'s output.  M3C uses it for C type names and debug info; m3cc for DWARF. |
| Checks | `check_nil` 15k, `check_index` 5k, `check_lo`/`check_hi`/`check_range` 6.6k, `check_eq` | Not a gap: MSIR makes checks explicit (D19); they reach M3CG as compares, branches and runtime-error calls. |
| Control | `case_jump` 776, `if_ge`/`if_gt`/`if_le`/`if_lt` 8k | Not a gap.  CASE and TYPECASE reach M3CG as `case_jump` where the CG walk makes one (B54, done 2026-12-06). |
| Stack shuffles | `swap`, `pop`, `pop_struct`, `pop_static_link`, `load_static_link` | Not a gap: SSA values live in locals, and nested procedures are lambda-lifted (D15). |
| Bit ops | `insert*`, `extract`, `extract_n`, `shift`, `rotate_*`, `not`, `min`, `max` | Not a gap: expressed with `and`/`or`/shifts or `extract_mn`. |
| Units and blocks | `import_unit` 13k, `export_unit` 2k, `set_runtime_proc` 6.5k, `begin_block`/`end_block` 5.8k, `note_procedure_origin` | `import_unit`/`export_unit` are link information, which MSIR records through the same backend-neutral pass (D29).  `set_runtime_proc` and blocks only affect debug info and C scoping. |

Ops only MSIRToM3CG emits: `set_range` 171, `set_intersection` 1.  Largest
shifts among shared ops: `declare_local` ×22 (735k against 34k, while
`declare_temp` falls from 42k to 0.6k: every SSA value becomes a local),
`jump` ×14, `add_offset` ×40, `load_address` ×11, `eq` ×68.

**Size and time.**  The C that M3C writes from MSIR is about 2.3× larger in
code lines (m3middle's Target.m3: 5,779 against 2,499 lines), and it declares
no C enums where the CG output declares 202.  Building m3core, libm3,
m3middle and m3front takes 37% longer (223 s against 163 s).  Both come from
one local per SSA value and from the missing type declarations, so they
belong with B52 and B53.

**Bugs found and fixed** (in `f9935a8d2d` on `msir-6a`):
- M3CG_Tee did not forward the `ex_stack` ops (`start_try`, `end_try`,
  `invoke_*`, `landing_pad`) and passed `case_jump`'s labels unmapped; once the
  MSIR replay's label counter differs from the recording's, M3C gets undeclared
  goto targets.  The missing EH ops are a latent bug on master too.
- `MSIRBuilder.PackConstBits` divided by zero for 64-bit fields on 32-bit hosts
  (I386_LINUX, m3core's LongRealRep).
- A wide SET constant inside a record or array constant crashed InitConst and
  StoreConstAt (NIL element type; m3tk's M3CParse).  m3tests p342.
- Object link procedures were not qualified by the unit, and M3C gives them
  external linkage, so two m3tk units defined the same symbol.

**Gaps that must close before step 6b** (6b deletes the CG walk, so nothing
can fall back to it):
- **B52. Type declarations.**  MSIRToM3CG emits none of `Type.Compile`'s
  `declare_*` ops.  Behaviour is unaffected, but M3C's C types and the debug
  information are.  Either MSIRToM3CG regenerates them from MSIR's types
  (which carry the names, fields and enum labels, since MSIRToLLVM uses them
  for DWARF), or the front end's `Type.Compile` walk runs on as part of the
  backend-neutral pass.  Decide which.
  **Done (2026-11-30): MSIRToM3CG rebuilds them** (Tony's choice).  The
  debug types now carry what M3CG needs beyond DWARF: a subrange's bounds
  and base (`DbgSetSubrange`), a REF's tracedness and brand (`DbgSetRef`,
  from `RefType.Detail`), and a per-type sequence number (`DbgSeq`).
  `DeclareTypes` gathers the debug types of every local and VALUE formal
  (a formal's is on the alloca it is spilled to) and what they reach, and
  declares a type only if it can be described completely, settled to a
  fixpoint: a record whose fields all can, an array whose element can; a
  REF always, pointing at ADDRESS if its target cannot.  It emits
  `declare_enum`/`_elt`, `declare_subrange`, `declare_record`/`_field`,
  `declare_pointer`, `declare_array` (with a synthesized index subrange),
  `declare_packed` for a field narrower than its type (M3C lays out a bit
  field only from a packed type; an array of sub-byte elements is left
  undeclared) and `declare_typename`, each UID once (one source type can reach MSIR
  as two debug types); builtin UIDs pass through.  A local gets its
  type's UID only if the sizes agree (ordinal locals are widened to a
  word, so they stay untyped); a formal only if it is a scalar (records
  travel by address or as words); both get the C name M3C uses,
  `Module__Type`, through the `typename` argument, since M3C ignores
  `declare_typename`.  `@M3nomsirtypes` turns it off.  Not rebuilt:
  objects, opaque types, sets, packed types, procedure types and open
  arrays, which become ADDRESS or stay untyped as before; nor an array of
  2^28 or more elements or 2^30 or more bytes (the ARRAY [0..LAST
  (INTEGER)] behind an UNTRACED REF, which MSVC rejects: p269).  The UID
  constants are written as signed 32-bit values, so msir still compiles
  on a 32-bit host.
  Results (ARM64_DARWIN, strict): m3tests 487/487, every unit lowered;
  m3core, libm3, m3middle and m3front self-build; 206 s against the CG
  walk's 156 s (208 s before B52, so no cost).  m3middle's C has 78 enums
  (CG walk 101, before 0) and 3,280 parameters named `Module__Type`
  (CG walk 5,655).  m3core and libm3 also compile for I386_NT through the
  integrated back end, which ignores most declarations.
- **B53. Packed record equality.**  `EqualExpr` builds `rec.eq.fail` and
  `rec.eq.merge` blocks that stay empty for some packed records; verification
  fails and the unit falls back to the CG walk (in strict mode it is fatal).
  **Fixed (`d1e7658ba0`):** MSIR compares components off byte boundaries
  as raw bits (`EqualBitsMSIR`); the CG walk could not compile some of
  these either, fixed on master in #1471.  m3tests p343.
- **B54. CASE jump tables.**  CASE lowers to compare chains; MSIR needs a
  switch op, lowered to `case_jump` here and `switch` in LLVM.  Performance
  only.  **Done (2026-12-06, `86bcfe627f`):** `Op.Case`, a terminator
  named for the construct (an op takes its Modula-3 name; LLVM's names
  are for plumbing with no Modula-3 counterpart; three older ops were
  renamed to match after B54: `Trunc` to `INarrow`, which no longer reads
  as Modula-3's `TRUNC`; `GepByte` to `PtrAddDyn`, `ADDRESS + INTEGER`;
  and `IURem` to `IUMod`, `Word.Mod`): a value, the selector's
  bounds, a default block, and sorted, disjoint label ranges, each with
  its block and source line.  The verifier checks the operand kind, the
  ranges and every edge.  `CaseStmt.CompileMSIR` builds one per CASE from
  the uncollapsed labels.  MSIRToM3CG lowers it as `CaseStmt` does: a
  `case_jump` table where `CaseStmt.ShouldBeIndexed` would choose one (at
  least 8 tests; a range of at most 256, or else at least 5% dense),
  range-checked against the selector's bounds; otherwise compares
  collapsed into ranges, each at its label's line.  TYPECASE becomes
  `case_jump` on `ScanTypecase`'s result, as `TypeCaseStmt` compiles it.
  MSIRToLLVM lowers `case` to `switch`, listing each value of a narrow
  range; a range of 64 or more values (including one so wide that
  `hi - lo` overflows) is tested first with a pair of compares.  Built with
  both walks in one compiler, before 6b.2 removes the CG walk, every unit
  of the tree gives the CG walk's tables: 324 `case_jump`s in each, no
  difference.
- **B55. `MaxVarMap = 512`.**  MSIRBuilder's variable map is a fixed array;
  a procedure with more than 512 locals overflows it.  Make it grow.
  **Fixed (`a27629e912`).**  m3tests p344.
- **B56. Coverage (`-Z`).**  The coverage counters exist only in the CG walk,
  so step 6a keeps `-Z` units on it.  Either give MSIR the counters or drop
  `-Z`; check first whether `-Z` works on master at all.  **Resolved by
  D38:** `-Z` did not work on master (M3C declares the table twice); MSIR
  now makes the counters, and the runtime reports them.
- **B57. Checks as M3CG check ops.**  MSIR's `nil_check`, `subscript_check`,
  `range_check`, `shape_check` and `fault` are expanded by
  `MSIRRuntime.Expand` into compares, branches and `ReportFault` calls for
  both back ends, so MSIRToM3CG emits no `check_*` ops.  Lowering them
  directly (`check_nil`, `check_index`, `check_range`/`check_lo`/`check_hi`,
  `check_eq`, `abort`) would shrink the C and let the back ends treat them as
  checks.  Code quality only, like B54; not needed before 6b.
  **Done (2026-11-30):** `MSIRRuntime.Expand` takes a `keep` predicate, and
  MSIRToM3CG keeps the checks a back end can take as they are: every
  `nil_check` (`check_nil`); a `subscript_check` of an index no wider than
  a word (`check_index`); and a `range_check` of such a value against
  constant bounds (`check_range`, or `check_lo`/`check_hi` when one bound
  is the type's extreme; unsigned only at word width).  `shape_check`,
  `fault` and the rest are still expanded.  m3middle's C shrinks by 7%
  (24.6 MB to 23.0 MB).  `@M3nomsirchecks` expands everything, as before.
- **B58. Calling conventions (found by the 6a CI run, 2026-11-29).**
  `ProcSetCallingConvention` was set by nothing and MSIRToM3CG passed
  `Target.DefaultCall` everywhere (A7), so on I386_NT every `<*WINAPI*>`
  procedure lost `__stdcall`: m3core's own link failed on undecorated names
  (`_GetModuleFileNameA`).  Earlier I386_NT checks had sent only m3tests
  through MSIR.  **Fixed:** the front end sets the convention from the
  procedure type (`MSIRBuilder.CallConvOf`, `SetCallConv`) on procedures it
  defines or imports and on indirect calls (`BuildCallIndirect`'s `cc`,
  `InsnCallConv`); MSIRToM3CG passes it to `declare_procedure`,
  `import_procedure`, `start_call_indirect` and `call_indirect`/
  `invoke_indirect`.  Checked by cross-compiling m3core for I386_NT: the C
  from MSIR declares `GetModuleFileNameA` and `RTSignal.RuntimeFilter`
  `__stdcall`, as the CG walk's does.
- **B59. Frame size: expression trees in MSIRToM3CG (2026-11-30).**
  MSIRToM3CG gave every SSA value its own local, so frames were several
  times the CG walk's: `Builder.GetLibraries.Recurse`, which recurses once
  per unit, took 1,568 bytes against 144 at `-O0`, and cm3 overflowed
  Windows' 1 MB stack building libm3 on AMD64_NT (reported by CI as an
  access violation).  **Fixed:** a value used once, later in its own
  block, by an operand its user's lowering pushes exactly once, is
  generated where it is pushed and stays on the M3CG stack (`ChooseDeferred`,
  `DeferrableOps`, `PushesOnce`).  Only pure instructions move, and only
  past nothing impure; `@M3nomsirtrees` turns it off.  Results:
  `Recurse` 1,568 -> 688 bytes (160 at `-O1`, where the C compiler packs
  locals anyway); the AMD64_NT build of m3core, libm3 and tcp passes on a
  Windows VM; self-build of m3core, libm3, m3middle and m3front 208 s
  against the CG walk's 170 s (was 223 s against 163 s); strict m3tests
  487/487.  m3middle's C is still 1.47 times the CG walk's: what remains
  is call results (not moved: a call cannot pass memory reads) and
  aggregate temporaries, which the front end gives one `alloca` each and
  never reuses (the CG walk frees them at each statement).  Both are
  left until there is a reason (frame size at `-O0` on Windows was the
  reason here).  Exposed one latent bug: `Word.Extract`/`Insert`'s mask
  shifted by the word width when `n = 0` (selected away, but undefined in
  C, and clang rejected it once constant: p137); the count is now masked.
- **B60. Runtime hooks for the integrated back end (2026-11-30).**  M3x86
  calls `ReportFault` from its fault paths and finds it through
  `set_runtime_proc`, which the CG walk issues for every hook it looks up
  and MSIRToM3CG issued for none.  **Fixed:** MSIRToM3CG declares every
  bound hook with `set_runtime_proc`, and `MSIRRuntime.Hooks` binds
  `ReportFault` wherever MSIRToM3CG may emit `abort` (an `unreachable`, a
  `raise`, an EH scope).
- **B61. MSIR -> M3CG -> the integrated x86 back end.**  First reached on
  2026-11-30 (earlier runs failed before it: the link.exe PATH, then B58,
  then B60).  Cross-compiling m3core for I386_NT in mode 0 on ARM64_DARWIN
  reproduces each failure; the MSIR stream exercises operand shapes the
  CG walk rarely produced, and found latent M3x86 bugs:
  - `M3x86.zero` took a copy of its address operand before moving it into
    a register (`store_ind` asserted);
  - `Codex86.binOp1` asserted that a register source's `mvar` is 4 bytes,
    which is false for half of a split 64-bit operand (Grisu.m3);
  - `Stackx86.find`'s `anytemp` case indexed `reguse` with `in[...]` for
    `to[...]` (a subscript fault in Long.m3);
  - chains of 64-bit values left on the stack leak a register pair entry
    (SimFP.Times: a 64-bit load, shift and add of an immediate), so B59
    no longer defers a value wider than the target's word.
  With these, all 294 of m3core's Modula-3 units compile for I386_NT
  (mode 0, strict) on the Mac; the C files need cl.exe.  The first three
  are master bugs too.  `@M3msircgtrace` names each procedure as
  MSIRToM3CG starts it, for bisecting such failures.
  The CI run on `986c5959dd` then got through m3core and stopped in
  libm3 (Lex.m3): `M3x86.set_singleton` asserted that the element is not
  an immediate, which the CG walk never pushes but MSIRToM3CG does.  The
  assertion recorded an assumption, not a requirement: `find` loads an
  immediate into a register like any operand, so it is gone.  m3core and
  libm3 now compile for I386_NT (mode 0, strict) on the Mac.
  The next run compiled libm3 but could not link it: m3core.dll exported
  none of 212 procedures.  mklib exports only symbols whose COFF type is
  "function", and NTObjFile marks a procedure so only if it has a first
  source line, which it takes from the last `set_source_line` before
  `begin_procedure`.  The CG walk gives every procedure its line first;
  MSIRToM3CG emitted lines only from instructions, so each unit's first
  procedure, its binder and its link procedures had none.  **Fixed:**
  `StartLine` emits the procedure's line (1 for a binder or link
  procedure) before `begin_procedure`.

- **B62. NEW of an object whose fields start at a run-time offset
  (2026-11-30, found by the full-tree build).**  `GenObjectMSIR` handled a
  field initializer whose object's field offset is known only at run time
  (an opaque supertype whose size "magic" cannot find) by using offset 0:
  the comment said "will be wrong for dynamic inheritance", and it neither
  abandoned nor loaded the offset.  m3tk's `M3CId.NewId`
  (`NEW (T, atom := atom_g)`, `T` revealed as a subtype of the opaque
  `M3CHash.Id`) wrote `atom` over the hash table's private fields, so
  stubgen built through MSIR could not parse `List.ig` and the m3-ui build
  stopped at zeus.  **Fixed:** load `dataOffset` from the typecell, as
  `GenObject` does and as MSIR's field access already did.  m3tests p346
  (B compiled before A, so magic cannot find A's size).  stubgen built
  wholly through MSIR now writes the same stubs as the CG walk's.

- **B63. Argument order on the integrated back end (2026-11-30).**  With
  B61's fixes, I386_NT integrated built the whole compiler, but the new
  cm3.exe died at startup (`RTType.FindSlot` from `AddTypecell`, `m` NIL).
  The integrated back end's calling convention has `args_left_to_right =
  FALSE`: M3x86 pushes each `pop_param` as it comes, and the CG walk passes
  arguments last first (`UserProc`'s `EmitRightToLeft`).  MSIRToM3CG
  passed them first to last everywhere, and the hidden result parameter
  first whenever `results_on_left`, where the CG walk passes it first only
  when `args_left_to_right = results_on_left`.  **Fixed:** every call with
  more than one argument (direct, indirect, TYPECASE's scan, the block read
  barrier, `sigsetjmp`) passes its arguments through `PassArgList`, which
  applies the target's order, and the result goes by `ResultBeforeArgs`.
  The C and gcc back ends are unchanged (both left to right).

- **B64. Module globals captured by nested procedures (2026-11-30, found
  by the full-tree build).**  The full tree (232 packages, 7,185 units)
  lowered every unit but one: juno-2's `JunoAssemble`, where a nested
  procedure's `INC (loc, 2)` (a module global) hit "cannot store to
  by-value formal".  `Scope.LookUp` marks a global up_level when a
  procedure uses it, and `NamedExpr` and `VarExpr` noted every up_level
  variable as a capture; the transitive paths already skipped globals.  A
  global read but not written in a nested procedure was passed to it as a
  value: a stale copy if anything changed the global meanwhile, silently
  (p347: 101 for 111).  **Fixed:** `CaptureAnalysis.Note` ignores module
  globals, which every procedure reaches directly.  The abandon message
  now names the variable.

- **B65. A value left on the M3CG stack across a hidden call (2026-11-30,
  I386_NT integrated m3tests).**  M3x86 makes some M3CG ops calls
  (`set_compare` calls memcmp or set_lt; set union and friends, `copy_n`,
  64-bit multiply, divide and shifts call helpers) and assumes, as the CG
  walk guarantees, that nothing else is on the stack across a call.  B59's
  expression trees left one set comparison's result on the stack while the
  next was computed: `a < b`, which MSIR builds as `(a + b = b) AND
  (a # b)`, gave TRUE for sets that are not subsets (p053, 9 checks).
  **Fixed:** a comparison of sets wider than a word is never deferred; the
  other call-making ops already were not (aggregates, or wider than a word
  on 32-bit targets).

- **B66. A negative add_offset (2026-11-30, the new AMD64_LINUX gcc job).**
  cm3cg reads `add_offset`'s operand as unsigned (`get_uint` asserts), and
  MSIRToM3CG lowered a `PtrAdd` of -8 (a heap object's header, for
  TYPECODE) to `add_offset -8`, which M3C and M3x86 accept: cm3cg failed on
  libm3's BuiltinSpecials2.  **Fixed:** `AddOffset` emits a negative offset
  as `index_address` by the constant.  A scan of the M3CG for m3core,
  libm3, m3front and m3tk (1,674 units) finds no other negative operand
  where cm3cg reads an unsigned one.

- **B67. 64-bit values moved through a local's address (2026-11-30,
  I386_NT integrated).**  Six float tests (p040, p092, p173, p309, p334,
  p337) failed Grisu's assertion.  A copy of Grisu in a test program,
  bisected on the VM, pointed at SimFP and IEEE, where a LONGINT stored in
  and read back from a local came back with one 32-bit half in both halves
  (`123456789abcdef0` read as `1234567812345678`).  MSIRToM3CG accessed
  allocas as `load_address v; load_indirect`/`store_indirect`, where the
  CG walk uses `load v`/`store v`; the integrated back end mishandles the
  64-bit indirect form from a local's address (latent: the CG walk never
  emits it).  **Fixed:** a scalar load or store through an alloca's address
  uses `load`/`store` on its local (`AllocaVar`), which is also better code
  everywhere.  The M3x86 defect itself is still to be found.

- **B68. 64-bit register pairs in the integrated back end (2026-11-30).**
  Two failures with LONGINT on I386_NT integrated:
  - `-OverflowChk` (p338): `OverflowFlag` built each check as one deep
    chain of 64-bit values on the M3CG stack, up to four at once, which
    exhausted M3x86's registers and broke its bookkeeping (`Stackx86.swap`
    asserted).  **Fixed:** for values wider than a word the checks go
    through temps, at most two on the stack at once, as the CG walk's do.
  - After B67, compiling Grisu.RoundWeed crashed in `Stackx86.swapreg`.
    `find`, loading a 64-bit operand whose high half was still cached in a
    register and whose low half was not, could choose that same register
    for the low half, then tried to swap the halves with a register
    number of -1.  **Fixed in M3x86** (latent on master): the low half's
    register excludes the one holding the high half, and the swap is
    skipped when a half is in no register.  m3core and libm3 cross-compile
    for I386_NT (mode 0, strict) again.

- **B69. Float < and <= with a NaN on the integrated back end
  (2026-11-30).**  After B67, p116b's `Unordered` and `Differs` gave TRUE
  for a NaN.  M3x86 maps a float comparison to the unsigned flags, which
  are right for an unordered operand only if the x87 compare reverses the
  operands for < and <= and not for > and >=; whether it does depends on
  where the operands are (on the FP stack or in memory).  The CG walk
  emits `a < b` as `b > a` (`load b; load a; gt`), which M3x86 gets right
  for its operands; MSIRToM3CG emitted `lt`.  **Fixed:** < and <= are
  emitted as > and >= with the operands swapped, as the CG walk does.
  M3x86's dependence on operand placement remains (latent on master).

- **B70. No stack probes in M3x86 (2026-11-30).**  p159 died with an
  access violation at the first push of its main body, whose MSIR frame is
  94 KB (fifteen 6 KB set temporaries; the CG walk works on the heap sets
  in place).  Windows grows a thread's stack through its guard page, so a
  frame of a page or more has to be touched a page at a time, as MSVC's
  `__chkstk` does; M3x86's prologue was a single `sub esp, frame`.
  **Fixed in M3x86** (latent on master, for any large local): for a frame
  of 4 KB or more, `end_procedure` patches the prologue's `sub` into a jump
  to a stub after the procedure that probes each page and jumps back.
  MSIR's large set temporaries remain (code quality).

- **B71. Byte copies through ESI or EDI in M3x86 (2026-11-30).**  p277's
  packed open-array constructor came out with only its first byte copied.
  `inline_copy` takes any free register for its moves; for a copy in
  bytes (`copy 6 Word.8`, which MSIR emits for packed data and the CG walk
  seldom does) ESI or EDI has no byte form, and the encoding names DH or
  BH, so the wrong byte is stored.  **Fixed in M3x86** (latent on master):
  a byte copy takes its register from `RegistersForByteOperations`, as
  `compare` does.

- **B72. if_true and if_false on non-BOOLEANs (2026-11-30, the gcc job).**
  The compiler built through MSIR and m3cc aborted compiling tcp on the
  collector's `NOT Gray (h)` in `CheckStoreTraced`, from `M3ID.Add`.
  m3cc converts `if_true`/`if_false`'s operand to a one-bit boolean,
  testing only its low bit; MSIRToM3CG tested the read barrier's gray bit
  (`and 16_400000; if_false`) and the write barrier's dirty bit that way, so
  the read barrier never ran and a gray object reached the write barrier.
  M3C and M3x86 test the whole value.  The CG walk passes `if_true` and
  `if_false` only BOOLEANs.  **Fixed:** the barriers' bit tests, the
  binder's mode and the `setjmp` result compare with 0 (`IfZero`,
  `IfNonZero`); `if_true`/`if_false` remain only for BOOLEANs (`Select`,
  `CondBr`).

- **B73. Object types in M3CG (2026-11-30).**  B52 left objects and
  opaque types undeclared, so their variables were untyped in M3C's C.
  M3C turns `declare_object` into a pointer to a struct of the object's
  own fields (`T<uid>_fields`); it ignores `declare_method`, makes
  `declare_opaque` an ADDRESS, ignores `reveal_opaque`, and ignores the
  CG walk's typeid -1 record for a module's globals, so objects are the
  only one of those that changes M3C's output.  **Done:** the front end
  records on an object's debug type what the CG walk's
  `ObjectType.Compiler` passes `declare_object` (`ObjectType.Detail`:
  supertype, brand, tracedness, field size and offsets; `DbgSetObject`),
  and MSIRToM3CG declares an object type whose supertype is ROOT, UNTRACED
  ROOT or itself declared, and whose fields' types are, with its own
  fields and no methods.  The structs and their UIDs match the CG walk's.
  The globals record and opaque types are not rebuilt: M3C would not use
  them (m3cc's -g debug information would).

- **B74. Diagnostics only the CG walk made (found by 6b.1, 2026-11-30).**
  Some warnings, and one fault, come from the CG walk's code generation
  rather than from type checking.  While the walk ran (6a), it reported
  them and the MSIR walk's warnings were muted; with the walk off (6b.1)
  they were lost.  Every `Error.*` call outside type checking and the MSIR
  procedures was listed and probed with and without the walk.  Lost:
  "function may not return a value" (`Procedure.GenBody`), "result of
  NUMBER too large" (`Number.Compile`; MSIR abandoned the unit instead),
  SUBARRAY's three bounds warnings for a fixed array (`Subarray.PrepLV`)
  and "passing nested procedure to external procedure"
  (`Formal.GenClosure`).  And a function that fell off its end faulted
  with UnhandledException (MSIR's `unreachable`) instead of
  NoReturnValue.  **Fixed:** `Procedure.EndBodyMSIR` (both `GenBody` and
  `GenBodyMSIR`) warns, and faults with NoReturnValue under
  `Host.doReturnChk`, where the body falls through by its statements'
  outcomes.  The CG walk went by what `Stmt.Compile` returned, and the
  static outcomes (`Stmt.GetOutcome`, all the MSIR walk has) differed from
  it in one statement: `<*ASSERT FALSE*>`, whose `Compile` returns no
  outcome and whose `GetOutcome` said FallThrough.  All 216 differences
  logged over nine packages and m3tests come from that, so MSIR also lost
  "unreachable statement" after one, and warned that p269's generics,
  which end a function with one, might not return.  `AssertStmt.Check`
  now records a constant-FALSE condition and `GetOutcome` agrees with
  `Compile`; `NumberMSIR` warns and checks
  LAST(INTEGER) against 0, as `Compile`; `Subarray.WarnRangeMSIR`;
  `Formal.EmitArgMSIR` takes the callee, as `EmitArg`, and warns.  The
  others are the same both ways or caught by type checking first.  m3tests
  p350 (its expected output from the CG walk; `<*ASSERT FALSE*>` too).

**Review of 6b.1 (2026-11-30).**  Tony asked for a review of `c12c4502ee`
before 6b.2.  It asked what removing the fallback could break without a
test noticing, and checked each against a build with the CG walk
(`@M3nomsircg`): link information (`.m3x`, per unit, for m3core, libm3,
m3middle and m3front), the driver's paths after an error, and give-up
sites that legal source reaches.  Sound: procedure bodies are skipped
under `M3CG_DoNothing`, global initializers reach the back end as static
data, and the three *Known Limitations* below (NEW with keyword
arguments, `<*TRACE*>`, open arrays by value at partial depth) compile
and run the same both ways, so that list is stale.  Found: B75 to B77.
The whole tree built both ways, and the give-up sites probed: *Audit of
the MSIR walk against the CG walk*, below.

- **B75. An error at code generation ended the build (6b.1).**
  `Builder` closes the back end whether or not the front end compiled
  the unit.  6b.1's `M3Backend.Close` then found no module to lower and
  called `Msg.FatalError`: `cm3` exited at once, with later units not
  compiled and the unit's output neither closed nor removed.  **Fixed:**
  `Close` takes `ok`; after a front-end error it lowers nothing and says
  nothing more.  Also, the side IR file (`sideIRName`, for back ends that
  keep one) was a tee of the front end's stream, now empty of bodies; it
  is a tee of the lowered stream.  The C back end writes none, so that
  part is untested here.

- **B76. A revelation's link record depended on visiting order (latent on
  master).**  `Revelation.Declare` writes a record for each revelation
  that is local or marked used, in one pass over the set.  But declaring
  one can mark another: compiling an object type looks up its
  supertype's revelation (`ObjectType.GetOffsets` → `NoteMagicUse` →
  `Confirm` → `Revelation.LookUp`).  A revelation first used that way was
  recorded only if the pass had not yet gone by it.  m3core's
  `TextLiteral` (`T = TEXT BRANDED OBJECT ...`) uses `TextClass`'s
  revelation of `TEXT` only so: the CG walk's build visits `TextLiteral`'s
  own revelation first and records it, MSIR's visits `TextClass`'s first
  and did not (in MSIRObj mode too, before 6b), so the linker no longer
  checked it.  One unit of about 1,200 compared.  **Fixed:** `Declare`
  repeats until a pass declares nothing new (`List.declared`).

- **B77. An open-array constructor mixing fixed and open elements (a
  miscompile on master).**  With `a: ARRAY [0..2] OF INTEGER` and `r: REF
  ARRAY OF INTEGER`, `ARRAY OF ARRAY OF INTEGER {a, r^}` has a fixed
  element, which gives the constructor's inner dimension a static length,
  and an open one, to be checked against it and copied in.  The CG walk
  (`ArrayExpr.PrepRecurse`, "made static by context from constructor")
  checked the open element's shape and then copied from the address of
  its dope vector, not of its elements: wrong values, silently, in either
  order, on master too (`d68009f48d`, I386_LINUX).  MSIR copied through
  the dope's address as well, as a typed load its verifier rejected (`load
  result type does not match pointer element type`) when the fixed
  element came first; under 6a such a unit fell back to the miscompiling
  walk.  **Fixed:** the CG walk takes `Open_elt_ptr`; MSIR's
  `StaticEltsOfMSIR` makes the same shape checks against the
  constructor's static lengths and loads the elements' address.  m3tests
  p351: 12 constructors and 4 shape errors, the same both ways.  Found by
  the fifth probe of legal source outside the tree, so the give-up sites
  need a wider probe before `@M3nomsircg` goes.

**Audit of the MSIR walk against the CG walk (2026-11-30).**  The review's
two open items, done.

- *The whole tree, both ways* (AMD64_LINUX, `2efbc537f2`, 232 packages
  each way): the compilers' diagnostics are the same but for one package,
  elego/fileinfo, which MSIR could not compile (B78).  67 packages fail
  both ways for want of X11 in the container, so the UI packages are not
  compared.  Link information, 4,418 units: MSIR's records are a superset
  but for nine units' imports (B83).
- *Give-up sites.*  Four independent readers took the 182
  `MSIRBuilder.Abandon` sites and the `*MSIR` procedures around them,
  wrote about 270 small legal programs and ran each through both walks
  with one compiler (`@M3nomsircg` against the default).  About 55 sites
  are reached by legal source; about 105 are unreachable; the rest
  unsure.  Worse than the give-ups: dozens of programs compile through
  MSIR and behave differently, with no diagnostic.  The reports and the
  probes are kept outside the tree (`cm3-msir-audit-2026-11-30`).

What this corrects.  "Every unit lowered, no fallbacks" (the 2026-11-30
full tree, and CI's `units fallen back: 0`) counted only units that
MSIRToM3CG declined.  Under 6a a unit whose MSIR failed verification, or
whose procedure was abandoned, fell back with no line in that log:
elego/fileinfo did, in the tree.  And m3tests passed throughout: it has
no test of a missing check or a stale capture.  The differences are in
MSIR as `msir` has it, not in 6b.1; 6b.1 only turned the give-ups among
them into errors.  MSIR stays the default on `msir` while B81 and B82 are
open (Tony, 2026-12-01).

- **B78. A nested procedure's captures (fixed).**  A scalar that a nested
  procedure only read was captured by value: a snapshot, stale whenever
  the variable changed while the procedure, or a closure of it, was live
  (a sibling wrote it; the outer procedure passed it VAR, or its address,
  with the closure).  Silent.  And a nested procedure that needed such a
  variable's address (a VAR actual of a method call, whose formals
  `UserProc.Capture` did not find; ADR; a WITH alias; LOOPHOLE; a
  READONLY actual) hit "cannot store to by-value formal".  **Fixed:** a
  capture is by value only if the variable's address is never needed
  (the type checker's `need_addr`) and no nested procedure assigns it
  (`Variable.CaptureByRef`), decided per variable in
  `CaptureAnalysis.GetCaptures`, so every capturer agrees.  m3tests p352.

- **B79. Run-time checks MSIR did not make (fixed).**  The CG walk stores
  a value through `AssignStmt.DoEmit`, which checks it; the MSIR walk
  stores by hand at each site and called `AssignStmt.EmitRTCheckMSIR`
  only at some.  Missing, and now made:
  - CASE and TYPECASE with no ELSE fell through when no case matched
    (UnhandledCase, UnhandledTypecase).
  - The elements of array constructors and the fields of record
    constructors and of NEW: an ordinal's range, a reference's NARROW, a
    nested procedure.  `EmitRTCheckMSIR`'s conditional nested-procedure
    case, which was empty, is `MSIRBuilder.EmitClosureFault`.
  - The bounds of a range in a set constructor (single elements were
    checked).
  - An open array where a fixed array goes (an element of a constructor
    of fixed arrays, a record or NEW field, RAISE's argument, RETURN's
    value, a variable's initializer): its dope was copied as if it were
    the elements, with no shape check.
    `AssignStmt.FixedArrayValueMSIR`.
  - `..` in an array constructor re-evaluated the last element for every
    slot it filled; it is evaluated once.
  - An array of zero-size elements: MSIRToM3CG emitted `index_address`
    with size 0, which M3C asserts against.
  m3tests p354, its expected output from the CG walk.

- **B80. Array assignment made no shape check (master, since 2019;
  fixed).**  `fixed := open`, `open := fixed`, `open := open`, RETURN of
  an open array as a fixed result: neither walk compared the shapes
  unless the right side was an array constructor, so the copy read or
  wrote past an array.  `AssignStmt.AssignArray` asks
  `ArrayExpr.ShapeCheckNeeded`, which since the ArrayExpr rework
  (`b81c8db45e`) answered FALSE for anything but a constructor; before it
  the check was unconditional.  **Fixed:** `ShapeCheckNeeded` answers
  TRUE unless the right side is a constructor that checks for itself;
  MSIR's `AssignStmt.EmitShapeChecksMSIR` mirrors
  `GenOpenArrayRTShapeChecks`.  m3tests p353, 9 assignments that match
  and 19 that do not; a PR for master.

- **B84. Open array constants and constructors laid out with no dope
  (fixed).**  A constructor or constant of open array type whose shape is
  static (`CONST Names = ARRAY OF TEXT {...}`, `ARRAY OF INTEGER {n, n +
  1}`) is an MSIR fixed array; nothing holds its lengths.  Each use had to
  notice.  A formal and NUMBER did.  WITH, a subscript that yields a row
  (`K2[i]`), SUBARRAY and equality read the elements as if they were a
  dope: the verifier refused most ("load result type does not match
  pointer element type"), a 2-D constant under SUBARRAY crashed the
  compiler, and `SUBARRAY` of a non-constant constructor compiled and
  faulted at run time.  A by-value actual took its lengths from the MSIR
  type, bytes where the elements are under a byte, and refused an empty
  2-D constant.  **Fixed:** one place knows the layout.
  `ArrayExpr.FlatSizesMSIR` gives the lengths (those Check found for the
  constructor's levels; not `Expr.RepTypeOf`, which fixes a constructor's
  layout and asserts where the MSIR walk has not noted a target type);
  `DopeOverFlatMSIR` builds a dope over the elements;
  `OpenLValueMSIR` is the lvalue of any open array expression as a dope.
  WITH, SUBARRAY and `Formal` use them.  A subscript indexes the elements
  in place (`SubscriptExpr.FlatElemMSIR`) and gives a row its dope, so
  what a subscript yields is laid out as its type says.  This also ends a
  cost: `Names[i]` loaded and stored the whole table to index it.
  m3tests p361.  **Superseded by B115**, which gives every such value a
  dope and removes these procedures.
- **B85. Open arrays of open arrays of elements under a byte (fixed).**
  NEW allocates such an array with its elements side by side across all
  the open dimensions (16 by 3 of `BITS 4 FOR` is 24 bytes), and the CG
  walk addresses element (i, j) at bit (i * n1 + j) * 4.  MSIR gave row i
  its own dope at byte `i * ceil (n1 * 4 / 8)`: where a row does not fill
  its bytes the elements were somewhere else, and the last rows were past
  the end of the object.  Silent, and a write out of bounds.  **Fixed:**
  `SubscriptExpr.OpenChainMSIR` computes the row-major index over the
  outermost array's dope, as `CompileLV` does from its `OMDopeVal`; the
  type checker already refuses a row on its own.  A constructor or
  constant of such a type is still laid out a row to a byte, so seen
  through a dope it is right only if a row fills its bytes; otherwise the
  compiler says so (B82).  m3tests p362.
- **B86. TYPECODE of a tagged reference (fixed).**  A reference with its
  low bit set is not a pointer; the CG walk gives it REFANY's typecode.
  MSIR read a header that is not there.  The runtime answers ISTYPE,
  NARROW and TYPECASE with TYPECODE (`RTType`), so with m3core compiled
  through MSIR all of them crashed on a tagged reference, whichever walk
  compiled the program.  m3tests p364.
- **B87. LOOPHOLE (fixed).**  Of a designator with no byte address (a
  field or element under a byte) it yielded a copy: a WITH alias lost its
  writes, and an assignment or INC was refused.  `LoopholeExpr.BitLocMSIR`
  gives the same bits as the new type, and the builtin's call forwards it
  (`CallExpr.SetMethodBitLocMSIR`).  Of a record to a scalar of its size
  (`LOOPHOLE (r, ADDRESS)`) it relabelled the record value as the scalar,
  which stored a temporary's address; it now loads the record's bits.
  (The CG walk yields the record's address: both are addresses on its
  stack, so the LOOPHOLE is its `Noop`.  That is wrong too.)  Of a value
  to a structure, as a designator (`LOOPHOLE (F (), R).a`), it was
  refused; the value goes in a temporary.  m3tests p365.

The audit's two lists, as they stand (2026-12-01).

- **B81. Wrong values: fixed, but for what is kept or left below.**
  Fixed, beyond B84 to B87: a fixed array compared with an open one, and
  an equality operand evaluated twice (`EqualExpr`: the open-array path is
  taken whichever side is open; an operand's address comes from the value
  already compiled; m3tests p356, p359).  FOR evaluates FROM, TO, BY in
  that order.  `open := open` copies with overlap allowed
  (`MSIRBuilder.EmitMemmoveDyn`).  A constant array of bit-addressed
  elements and a constant packed record with array, record or set fields
  have one recursive bit image (the method `packConst`, through
  `Expr.PackConst`), a set wider than a word included; a
  module-level variable initialized from one is initialized.  An actual
  with no MSIR value is an error, not a call that disappears
  (`Formal.EmitArgMSIR`).  m3tests p360, p363.
  A constant record with an ADDRESS field other than NIL had NIL there:
  `RecordExpr.TryCompileConstMSIR` took a pointer field with no image for
  a null one.  It does so now only for a value that is zero, and an
  address constant has an image (`AddressExpr.GenLiteralMSIR`: its bits as
  a word, which MSIRToM3CG lays out as CG's `Init_int` does, and which
  MSIRToLLVM writes in a pointer member as `inttoptr`).  A global
  with a constant initializer that has no image was left zero, with no
  diagnostic (the CG walk's `ConstInit` takes it as done); it is an error
  now (`Variable.DeclareGlobalMSIR`).  m3tests p367.
  **Kept (Tony, 2026-12-01):** `<*DEBUG cond, msgs*>` evaluates the
  messages only when the condition holds; the CG walk evaluated them
  first, whatever the condition.
  **Floats in records and arrays (fixed in both walks; Tony,
  2026-12-02).**  A record or an array that holds a REAL, a LONGREAL or
  an EXTENDED is compared field by field, the float as a number: 0.0
  equals -0.0, and a NaN equals nothing, itself included (2.6.11).  The
  CG walk did so only where the type has padding and compared one without
  as bits, as SRC 3.6 did; MSIR compared both as bits.  The three types
  are no longer solid (`Type.Info.isSolid`, of which `EqualExpr` is the
  only reader on master; master #1515), and MSIR compares a
  floating-point component with `fcmp` (`EqualExpr.EqualFloatMSIR`).
  m3tests p402.
  **A REAL packed at a bit offset** (`r: BITS 32 FOR REAL` after a field
  of three bits) was stored and read through a conversion of its value:
  1.5 read back as 1.  Its bits are now stored and read
  (`MSIRBuilder.FloatAsBits`, `BitsAsFloat`, from `RhsBits` and
  `BitsToValue`).  Master cannot compile such a field (an internal error
  of CG), so nothing compared the two.  Audit probe `A-flt02`.
  **Kept: MIN and MAX of floats (Tony, 2026-12-02).**  MIN (x, y) is x if
  x <= y and y otherwise; MAX is x if x >= y and y otherwise; on every
  back end, since the comparison and the choice are lowered as written.
  So of 0.0 and -0.0 it is the first operand, and with a NaN the second.
  The language does not say.  The CG walk has no one answer to match:
  `CG.Min` and `CG.Max` let the operands be swapped, and with M3C's
  `a < b ? a : b` the result for a tie or a NaN is the second operand
  when both are variables and something else when one is computed
  (MIN (z, -z) and MIN (-z, z) are both -0.0 there).
  **Closure equality (fixed).**  Two closures were equal to MSIR if they
  were of one nested procedure (`EqualExpr` compared the code), to the CG
  walk if they are also of one frame, so the same nested procedure passed
  from two live activations of its parent compared equal.  A closure's
  environment is built afresh where the closure is, so it had no identity
  to compare.  Now a scope in which a procedure is declared, other than a
  module's, has a hidden variable (`Procedure`'s `frameVar`, made when the
  nested procedure's declaration is parsed), and every closure's
  environment begins with its address: `{address of the frame variable,
  capture 0, ...}`.  The shim reads the captures from the second slot.
  The address stands for the activation, as the CG walk's frame pointer
  does, whether or not the procedure captures anything of it.  A procedure
  that uses a nested procedure as a value from outside the scope it is
  declared in captures the variable by reference, as it does any variable
  it uses from an enclosing procedure (`Procedure.Capture`), so the
  address reaches wherever such a closure is
  built; a procedure that only calls it captures nothing more
  (`UserProc.Capture`).  `MSIRBuilder.ProcIdentity` gives a procedure
  value's code and that address (NIL if it is no closure), and two values
  are equal if both are.  Calls are as before.  A direct call of a nested
  procedure has no new parameter.  Master's test is p376 (#1495), which
  passes; m3tests p387 has the cases it lacks (a procedure that captures
  nothing, closures built in a sibling and deeper, two levels, inner
  blocks).
- **B82. Give-ups that legal source reaches.**  Each is a compile error
  now, none silent.  **Fixed:** a type of size zero with packed elements
  (`MSIRType.ByteArrayFallback` gives `[0 x i8]`; it was the root of about
  twenty sites); a procedure nested 17 deep
  (`MSIRBuilder.GrowContextStack`); `FOR ... BY 0`; INC of and assignment
  to a LOOPHOLE of a packed designator; LOOPHOLE of a value to a
  structure, as a designator; LOOPHOLE to an open array, as a value; an
  ADDRESS constant other than NIL (`NIL + 8`), in code and in a static
  image.
  A field under a byte of an object whose supertype is opaque: the
  fields' offset is known only at run time, and
  `QualifyExpr.BitLocMSIR` refused it; the field's place is now the type
  cell's data offset, in bytes, and then its own bits (m3tests p368).
  A DEBUG pragma in a nested procedure that names outer variables: the
  pragma took no part in capture analysis, so the procedure referred to
  them by names nothing defines, a link error (`DebugStmt.Capture`;
  m3tests p372).
  A constant of a record laid out as bits (it has BITS fields) that
  holds an address (a TEXT, a procedure), alone or as the element of a
  constant array: the record is bytes to MSIR, and a byte cannot hold an
  address the linker fills in.  The constant's image is now a struct of
  the same layout, the bytes around each pointer and the pointers, every
  field of a pointer type having its slot whatever its value, so all
  constants of one type agree (`RecordExpr.TryPackedRecordConstMSIR`;
  both lowerings lay a constant out by its own type where the declared
  one is bytes; m3tests p373).
  A field of an element of a bit-packed array, and a store to an
  element, at an index that is not a constant, of an array held at a bit
  offset (B97); ADR of a packed element (B98); equality of long packed
  arrays, of open arrays of packed elements, and of values of size zero
  or of a size that is not whole bytes (B99); the initial value of a long
  array of elements under a byte (B100); an open array assigned to a
  LOOPHOLE of a reference (B101); a constructor of an open array of open
  arrays of elements under a byte whose rows do not fill their bytes
  (B102).
  **Open:** SUBARRAY of an array of elements under a byte (master's
  compiler fails an assertion on it).  (The atomic operations on ADDRESS
  were listed here; they are word arithmetic now: see "The atomic
  interfaces" below.)
- **B83. Imports only the CG walk records** (the full tree): `RTHooks.
  CheckStoreTraced` in kyacclib's `Sym`; `AllocateOpenArray` in m3tk's
  `M3DepGenFinder` and http's `HTTP`; `Word.And` and four more in m3tk's
  `M3CBackEnd_C`; `ReportFault` in four units (likely B79's checks).
  `Sym` is not a missing barrier: it passes `a.code`, an INTEGER field of
  a traced record, as a VAR actual.  The CG walk dirties the record
  because the record is traced (`DerefExpr.PrepLV`); MSIR dirties only if
  the actual's own type is (`Formal.EmitArgMSIR`), and nothing traced can
  be stored through an INTEGER.  The others are to look at.

**The probes as a regression set.**  The audit's 269 programs are kept
on magpie and run on every change (`score.sh`, about 12 seconds).  The
reference is master with the audit's open PRs applied (`master-ref.sh`,
`score3.sh`), not `@M3nomsircg`: on `msir-6b` the CG walk itself fails
three of them that master passes (a raised imported exception, on
AMD64_LINUX).  Against master itself (master `60e4ce2146`, with #1490
to #1511, all merged here): 225 the same.  Of the other 44, MSIR fails
to build none (it was 15, B82's open list, until B97 to B102); master
fails to build 28 that MSIR builds; 9 fail both ways with different
messages (20 until B104 and #1511: eleven were values of no size, and
are now right both ways); 7 differ in output.  Of those 7: master is
wrong in one (LOOPHOLE between signed and unsigned subranges of one
size), two print addresses, two are the floats left above, one is DEBUG,
and one is the order of evaluation of two actuals (legal either way).
(Three that differed until an earlier merge no longer do: LOOPHOLE of a
record to ADDRESS, #1494; closure equality, #1495 and the change to
MSIR's closures above; and equality of two open arrays of elements under
a byte, which was TRUE on master whatever they held, #1509.)  Three of
the 28 are new with B97:
each fails on master with an internal error of CG ("non-byte-aligned
offset", "UnalignedType"), and MSIR's output has been read against the
source and is right (a field of an element of four bits at a variable
index; a local of 68 bits of four-bit elements; fields and elements of
a record and an array each packed into a byte at a bit offset, through
WITH aliases and by value).  One probe that failed both ways now fails
the same way in both: an array of `BITS 136 FOR` a record that holds a
traced reference, on which master's compiler failed an assertion and
MSIR gave up, is refused by the front end (#1500).

The scoreboard is run after every merge to master, against a reference
rebuilt at the new master, and not only after a change here.  On
2026-12-01 it found two regressions on master that all thirteen jobs of
master's CI had passed, each from a PR of that day made for this audit.
#1497's check that a C struct is as large as its type refused an array
of no elements whose element is larger than a word (`ARRAY [1 .. 0] OF
R`), which gcc had compiled.  #1498 gave a scalar variable its unpacked
size, and a WITH alias of a packed field of a function's result was
still stored at the packed size: `WITH w = F ().s`, `s` a field of five
bits holding -7, read 25.  Each showed as a probe where master's result
changed and MSIR's did not.  Repaired by #1502 and #1501 (m3tests p397
and p396), which also made locals, formals passed by value and
exception arguments of such types right under the C back end.

It also catches a merge that does not build.  Master's #1511 compares
`p.op` with `CG.Cmp.EQ` in `EqualExpr.CompileSolidUnrolled`; here the
operator is the module's own `Op`, and the merge of 2026-12-02 took the
line without a textual conflict.  The front end did not compile on
magpie, the probes ran with the compiler of the run before, and twelve
came back as probes MSIR fails to build.  (The local check had gone on
past the failed rebuild in the same way: its result would have been the
old compiler's.)

ADDRESS arithmetic is modulo the word, and was not under gcc: `hi + 32 <
hi`, with `hi` near the top of the address space, was FALSE.  The MSIR
walk made `ADDRESS + INTEGER` a pointer sum (`gep.byte`), which reaches
M3C as one C expression with the comparison, and gcc takes a pointer sum
not to wrap.  (The CG walk's C stores the sum in a temporary first, which
gcc does not see through.)  `+`, `-`, INC and DEC of an ADDRESS are now
the address's bits plus the offset as integers
(`MSIRBuilder.BuildAddrAdd`); the sums that address fields and elements
stay pointer sums.  m3tests p377.

Addresses are ordered as unsigned words, and the MSIR did not say so:
`CompareExpr` gave `<`, `<=`, `>`, `>=` of two addresses the signed
predicates.  MSIRToM3CG compares pointers as M3CG's `Addr`, which is
unsigned, so the C was right; MSIRToLLVM writes the predicate it is given,
so on the LLVM path `hi + 32 < hi` was FALSE whatever the arithmetic.
p377 found it there.  The predicates for addresses are now the unsigned
ones.

**The probes on the LLVM path, and the probes only MSIR compiles.**  Two
sets of results had no reference.  The scoreboard builds through
MSIRToM3CG and M3C, so MSIRToLLVM had never seen the probes; and of the
24 probes master fails to build, MSIR's output was compared with nothing.
Both were looked at on 2026-12-01: each probe built both ways and
compared (MSIR to C against MSIR to LLVM, on ARM64_DARWIN), and the
output of the 24 read against the language by hand.  Found and fixed:

- **B88. Address comparison on the LLVM path** (the paragraph above).
- **B89. An exception that no handler of a TRY EXCEPT matches (LLVM).**
  The landing pad is a catch of `_M3Exc`, which every Modula-3 exception
  is, so the unwinder's search takes the first frame with a TRY EXCEPT
  for the handler's frame.  With no handler matching and no enclosing pad
  in the frame, MSIREH resumed, and `_Unwind_Resume` from the handler's
  frame lands in the same pad again, for ever.  An exception passing
  through a procedure whose TRY EXCEPT handles others hung the program;
  so did an unhandled one, with no report.  The pad re-raises through the
  runtime (`ResumeRaiseEx`), as FINALLY and LOCK do.  No m3test had an
  exception pass through such a frame.  m3tests p378.
- **B90. Integers of three, five, six and seven bytes** (`BITS 24 FOR
  ...` as a field at a byte, or a variable).  MSIR types the storage
  `i24`, of kind IWide.  Three faults.  (a) A signed value loaded was
  widened by zero, in both lowerings: -2 read 16777214.  The kind says
  nothing of sign.  `MSIR.TIS` marks an odd width signed
  (`IsSignedInt`), `MSIRType.Translate` uses it for a signed ordinal, and
  `MSIRBuilder.CoerceToMSIR` widens by it.  (b) MSIRToLLVM gave a struct
  member of the type the form of a wide set, `[1 x i64]`, so LLVM's
  struct was not the record.  Fields are read in place by byte offset and
  were right; a load or store of the whole record (by value, an
  assignment) moved the wrong bytes.  The member is `[n x i8]`, and a
  load or store of the value is aligned 1.  (c) MSIRToM3CG sized the type
  in a struct as LLVM sizes the integer (four bytes for `i24`) and
  initialized a constant of it as a word: a constant record tripped M3C's
  `offset >= self.current_offset`, or overwrote what follows it (a crash
  in `RTLinker` at startup).  It is its bytes (`Size`, `InitConst`,
  `StoreConstAt`).  m3tests p380, p381.  The CG walk is right for
  `BITS 24 FOR [-8388608 .. 8388607]` and wrong for `BITS 24 FOR
  [-100 .. 100]` outside a record (below, under the CG walk's own bugs).
- **B91. An array constructor of elements a byte or more wide that are
  addressed by bit** (`BITS 12 FOR [0 .. 4095]`, five to a word).
  `ArrayExpr` took its packed path for elements under a byte only, and
  stored these as whole bytes: `A12 {n, 7, ..}` read back 4000 127 1792.
  The test is `ArrayType.EltsAreBitAddressed`.  m3tests p379.  The CG walk
  cannot compile such a constructor (`unaligned word-straddling
  store_indirect`).
- **B92. A store into an array held at a bit offset in a record**
  (`a: BITS 24 FOR ARRAY [0 .. 2] OF CHAR` after a field of four bits;
  `y.a[2] := 'd'`).  The array has no address, `SubscriptExpr.LValueMSIR`
  copies it to a temporary to index it, and the store went to the copy.
  Two changes.  At a constant index the element has a bit location, the
  array's plus the element's offset (`BitLocElemMSIR`), as a field of a
  packed record in a packed record has: assignment, INC, WITH and the
  fields of an element that is a record work.  At any other index the
  copy is still made, to read from, and is marked (`MSIR.MarkCopy`); the
  verifier rejects a store, a `gc.store` or a block store to an address
  derived from a marked temporary.  A write that would be lost is then a
  compile error (B82) by whatever route it comes.  The bit-field readers
  took the type of what they read to be packed (`PackedType.Split`),
  which an element of such an array is not.  m3tests p382.
- **B93. A flat constructor read as a dope.**  Where the actual has fewer
  open dimensions than the formal (`ARRAY OF A3 {a, b}` for `ARRAY OF
  ARRAY OF INTEGER`), `Formal.GenOpenArgMSIR` read the address of the
  elements and the open sizes from the actual's dope, and the constructor
  has none (B84): the first element was taken for the address.  A crash.
  The constructor now has a dope of its own (B115).  m3tests p383.  The CG
  walk cannot compile these calls.

- **B94. A record of whole bytes whose fields are not where their own
  alignment would put them** (`BITS 16 FOR ...` at an odd byte, `BITS 32
  FOR ...` at byte 1).  `MSIRType.TranslateRecord` gave the record a
  struct type, with padding stated up to each field's offset, and each
  lowering lays a struct out for itself: a 16-bit member goes to an even
  byte, so the struct was not the record.  Fields are read in place by
  byte offset and were right.  A constant of the record tripped M3C's
  `offset >= self.current_offset`; lowered to LLVM, a constant or a copy
  of the whole record had its fields in the wrong bytes.  The translation
  now lays the struct out as the lowerings will (`NaturalSize`) and, if
  that is not M3's layout, gives the record as bytes, as it does one with
  a field under a byte.  The CG walk is right here, so this was MSIR's
  alone.  m3tests p384.  (It also lets MSIR compile `BITS 32 FOR REAL` at
  an odd byte, which the CG walk cannot.)

- **B95. M3C's struct for a record with a field packed into three bytes
  was too small.**  Found by MSVC on AMD64_NT, in CI on B89 to B94:
  `error C4739: reference to variable exceeds its storage space`, in
  `RTPacking.IsLazy`, whose local is `RECORD A: CHAR;  B: RECORD F: BITS 24
  FOR CHAR END END`.  M3C gives a packed type its base's C type unless
  its size is 8, 16, 32 or 64 bits (#1483), so `BITS 24 FOR CHAR` was a
  `UCHAR` and the struct six bytes for eight.  MSIRToM3CG declares a local
  with its source type's id only where its own size for the type is the
  type's.  Before B90 it was not, for such a record, and the local was
  declared as so many bytes; B90 made the sizes agree, the struct was
  used, and the store that zeroes the local ran past it.  (Other C
  compilers say nothing; the CG walk declares the same struct for such a
  local, on master too.)  M3C now declares such a field, and an array of
  elements of a width C has no integer for, as bytes, and a structure
  packed into more bits than it has (`BITS 64 FOR RECORD a, b: CHAR END`)
  as the structure and the rest.  After each struct it declares a type
  whose array size is negative if the struct is smaller than the Modula-3
  type, so every C compiler refuses what MSVC refused.  That check found
  the over-packed structure at once, in the CG walk's build of m3core:
  `WinUser.NMHDR` is `BITS (BITSIZE (ADDRESS) * 3 * 8) FOR RECORD ...`,
  192 bytes for 24.  (The `* 8` is a slip in the binding, and makes every
  record with an `NMHDR` in it wrong for Windows; left as it is.)
- **B96. MSIRToM3CG's memory type for an odd width under 32 bits was
  Int64**, for a parameter, a result or a temporary of the type.  Found
  by the integrated back end on I386_NT in the same CI run (p381):
  `M3x86` asserts that a memory type is no wider than the stack type it
  is loaded at, which for an INTEGER there is 32 bits.  It is Int32.

**The fifteen probes MSIR did not compile.**  All were B82's open list:
legal source that master compiles and MSIR refused with a compile error.
All fifteen now compile, and give master's output where master is right.

- **B97. A bit location whose position is not known until run time.**
  A designator with no byte address has a bit location
  (`MSIRBitLoc.T`): a base address and a bit offset; or, for an element
  of a packed array, a base and an index, the position being the index
  times the element's width.  An index could say no more than that, so a
  field of such an element, an element of such an element, and an
  element at a variable index of an array that is itself at a bit offset
  had no location, and each was a compile error (B82, B92).  A location
  is now `bitOff + idx * scale` bits from its base, and its width is
  separate.  A subscript of an array at a location adds its index
  (`SubscriptExpr.ElemOfBitLoc`; two run-time indexes become one, in
  units of the common divisor of their scales), and a field adds its
  offset (`QualifyExpr.BitLocMSIR`).  The value at such a location is
  read and written by `MSIRBuilder.ExtractBitsAt` and `InsertBitsAt`:
  the byte the position falls in, the bit within it, and the bytes the
  value spans put together as a 64-bit integer.  Only the bytes the
  value lies in are touched.  In place of a byte after the last of them
  the last is read again, and written with its own value: the byte after
  the value may not belong to the object.  A value of 58 to 64 bits can
  span nine bytes, and the ninth is handled apart.  Where a unit of the
  index is whole bytes the address is computed and the reader for a
  known offset used.  A record or array of more than 64 bits at a bit
  location is read and written a byte at a time (`ExtractWide`,
  `InsertWide`), and zeroed in three parts (`Type.ZeroMSIR`).  The two
  accessors for an element located by its index alone handled scalars
  only; they return and take a record or an array too (`BitsToValue`,
  `RhsBits`).  The store B92 made an error has a location and is
  compiled.  m3tests p392: 30,000 random reads, writes, INCs and copies
  through every form of designator (a field, an element, a WITH alias, a
  READONLY formal, an alias captured by a nested procedure), on a global
  and on the heap, each checked against a plain copy and against the
  bytes.  Its types keep every scalar within a 32-bit word, as a 32-bit
  target requires.
  The three 32-bit jobs of CI then found p392 wrong there (11,822 of its
  checks): a record or array being stored was made an integer of its
  bytes at the width of an INTEGER, which on a 32-bit target is too
  narrow for one of 33 to 64 bits (`RhsBits`; the C compiler warned of
  the shift).  It is 64 bits where the bytes need it.  Likewise a value
  stored into a field wider than it (`InsertBitField`) is extended to
  the field's width, an INTEGER by its sign.
- **B98. ADR of a designator at a bit location** that is at a whole
  byte (an element of a packed array at a constant index; an element of
  three bytes at any index): the address of that byte
  (`MSIRBuilder.BitLocAddr`).  The front end has already refused the
  designators that cannot be at a byte.  Where the position is not known
  until run time and need not be a whole byte, the check
  `CG.Check_byte_aligned` makes (`UnalignedAddress`).  m3tests p395.
- **B99. Equality of packed values.**  Three compile errors: a record
  or array whose size is not a whole number of bytes (an element of
  twelve bits) or is zero; an array of more than 1024 elements off byte
  boundaries; an open array of elements under a byte.  A value that is
  not whole bytes is compared component by component, its last bits as
  bits (`EqualExpr.EqualRangeMSIR`: whole bytes at a known position with
  memcmp, the rest as integers of up to 56 bits).  An array of elements
  off byte boundaries with no gaps in or between them is one such range.
  With gaps, its elements are compared one at a time, in a loop if there
  are more than eight, each at a position computed from the index.  The
  elements of an open array under a byte lie side by side whatever the
  number of open dimensions, and are compared at index times width; a
  fixed array on the other side, whose rows each start on a byte, is
  compared through a copy with the rows side by side (B102).  m3tests
  p393.
- **B100. The initial value of a long array of elements under a byte**
  (`VAR a: ARRAY [0 .. 299] OF BITS 4 FOR [1 .. 10]`): more than 256
  such elements were a compile error, there being no loop for them.  The
  loop is over groups of elements that are a whole number of bytes
  together (two of four bits, eight of twelve); within a group each
  element is at a known bit offset (`ArrayType.GenInitMSIR`).  p395.
- **B101. An open array assigned to a fixed-array view of a variable
  that is not an array** (`LOOPHOLE (ref, ARRAY [0 .. 7] OF CHAR) :=
  open`).  `AssignStmt` chose the copy by the MSIR type of the
  destination, which is the variable's, and had no case for it.  The
  bytes are copied, as for a destination that is an array.  p395.
- **B102. A dope over rows of elements under a byte.**  B85's flat
  layout starts each row of a constructor or constant on a byte; a dope
  addresses the elements side by side across all its open dimensions.
  Where a row did not fill its bytes the two disagree, and that was a
  compile error.  The dope is now given a copy with the rows side by
  side (`ArrayType.FlatData`), made where the dope is built: for an
  actual, for an element of the constructor, for an equality.  Two
  faults came out with it.  The test for "fills its bytes" took all the
  dimensions below the first together, so three open dimensions with
  rows of twelve bits passed it and were read at the wrong places.  And
  a named constant's row was typed as so many of the element's own type
  with the packed bytes stored in it: for `BITS 1 FOR BOOLEAN` the bytes
  5, 0, 0 went into three `i1` and were 1, 0, 0 (lowered to C), or the
  module did not assemble (lowered to LLVM).  A row is typed as the
  bytes that hold it (`ArrayExpr.ConcreteConstAggType`).  m3tests p394.

- **B103. No traced reference at a bit location.**  B97's subscripts
  would have reached an element of whole bytes that holds a traced
  reference through its array's bit location, and so as bits, with no
  barrier.  That was caught before it was committed: such an element is
  taken from the array's value, as before.  Looking for how a reference
  could be at a bit location at all found two that already were.  The
  field `r` of `BITS 68 FOR RECORD r: REF INTEGER;  n: BITS 4 FOR
  [0 .. 15] END` was stored and loaded a byte at a time, with no write
  barrier and no read barrier (on master M3C fails on the declaration).
  And a field `BITS 64 FOR REF INTEGER`, laid out as a `REF INTEGER`
  is, had no read barrier in either walk: `Expr.LoadNeedsBarrier` asks
  for the class Ref, Object or Opaque, and a packed reference's class
  is Packed.  The front end now refuses `BITS FOR` of a type that is or
  contains a traced reference (#1500, a CM3 restriction as 2.2.5
  provides for; m3tests e043; p031 and p280 packed one, each at its own
  size, and no longer do).  A reference then is always a whole value of
  a reference type: an aligned word that its variable's type says is a
  reference, and in MSIR a `gc_ref`, never some of the bits of
  something else; which an exact account of the references in a frame
  will need too.  The MSIR walk says so where it could be otherwise: a
  field that holds a traced reference, reached through a bit location,
  is a compile error (`QualifyExpr.BitLocMSIR`).  Only an unsafe
  LOOPHOLE of packed storage to such a type can reach it.

- **B104. Values of no size.**  Of the 20 probes that fail both ways,
  every one is a give-up of the MSIR walk on source the CG walk fails on
  too; none is something master compiles.  Eleven of them are values of
  no size (an array of no elements, `RECORD END`) and open arrays of
  such elements: compared, a SUBARRAY taken, an open constructor built of
  them, partly subscripted.  Master reports an internal error of CG for
  the comparisons ("stack underflow in Force"), and for an open array of
  such elements its compiler divides by the element's size and dies
  (SIGFPE on AMD64_LINUX; a failed assertion where division by zero does
  not trap).  MSIR refused each at a test for an element size that is
  not positive, which took no size for an unknown one.  Two values of no
  size are equal, both operands having been evaluated
  (`EqualExpr`); two open arrays of elements of no size are equal when
  their shapes are; a SUBARRAY of such an array is at the array's
  address with its own length (`Subarray`); a row of them is no bytes
  (`SubscriptExpr`, `ArrayExpr`'s open constructor).  The division is in
  code both walks share, `RefType.OpenArraySizes`, which sizes the
  typecell of a `REF ARRAY OF`: elements of no size are no bytes there.
  m3tests p398.  The other nine that fail both ways: five that use the
  atomic interfaces (next), SUBARRAY of an array of elements under a byte
  (an assertion in master's compiler), and three of sub-byte and float
  fields at bit offsets on which master has an internal error or a failed
  assertion.

- **The atomic interfaces (updated 2026-12-13).**  Built again since
  #1624 (master, 2026-12-08): m3core includes `atomic/` when the compiler
  defines `CM3_ATOMICS` and the back end is C, MSIRObj or MSIRAsm (the
  last two here only, `c05e3113e9`).  Since master's #1710, #1711 and
  #1712 (merged into msir 2026-12-14) the gcc, llvm and integrated x86
  back ends implement them too: m3core includes `atomic/` for the modes
  in its `_AtomicBackendModes` when the compiler defines
  `CM3_ATOMICS_ALL_BACKENDS`; on msir those back ends get the operations
  from MSIRToM3CG, and C, MSIRObj and MSIRAsm stay under `CM3_ATOMICS`.
  The interfaces are built-ins, as
  Word is: `M3Front` predefines each `AtomicX`, and the m3core module from
  `Atomic.mg` only satisfies the linker.  M3C implements the six M3CG
  operations with the `__atomic_*_n` builtins (the `_Interlocked`
  intrinsics under MSVC), honouring the order; `compare_exchange` takes
  the expected value by address and writes it back on failure, which is
  what the front end always pushed and what `M3CG_Ops` now says (#1704).
  MSIRToLLVM and MSIRToM3CG both lower `atomic.*` (`c87c196164`), and
  FetchOr, FetchAnd and FetchXor on ADDRESS are word arithmetic
  (`MSIRBuilder.AtomicWord`).  m3tests p418 covers every operation, order
  and instance; p439 (#1704) the read barrier.
  **On master, #1704:** AtomicRefany's Load, Swap and CompareSwap's
  write-back had no read barrier; fixed there, with p439.
  **Merged with #1704 (2026-12-13):** CompareSwap's write-back gets the
  read barrier as master's does: the front end decides
  (`Expr.LoadNeedsBarrier`, D30) and emits a `gc.load` of `expected`
  after the cmpxchg, which both lowerings carry out; MSIRToLLVM's own
  barrier on the write-back, by type, is gone.
  **Parity with master (2026-12-14, the survey's gaps, 2026-12-13):**
  - Load's and Swap's read barriers are the front end's decision too
    (Tony, 2026-12-14): `Load.mg` and `Swap.mg` ask
    `Expr.LoadNeedsBarrier`, as master's Prep does, and record the
    answer on `atomic.load` and `atomic.rmw xchg` as an
    `MSIR.BarrierDecision` (`MSIR.InsnAtomicBarrier`): `Read` (printed
    `barrier`) or `None` (printed `unbarriered`, on a gc_ref result);
    the builders' default is `Undecided`.  The lowerings, and the hook
    lists (`MSIRRuntime.Hooks`, `MSIRToLLVM.ProcHasGcOp`), act only on
    `Read`, not on the result's type, so a local `AtomicRefany.T` gets no
    barrier; they assert that a gc_ref result is never `Undecided`.
  - The audit covers them (Tony, 2026-12-14): `VerifyModule`
    (msir-verify) rejects an atomic read of a gc_ref left `Undecided`,
    and `AuditReadBarriers` (`@M3msirrbaudit`) reports it, as it reports
    a plain load of one from a non-local address with no decision.  As
    for plain loads, either decision is accepted: the verifier checks
    that the front end decided, not what.  Checked by building with
    Load.mg's decision left out: msir-verify reported each
    `AtomicRefany.Load` (local and heap) and the build failed, in
    MSIRObj and C.
  - CompareSwap takes `expected` with `HeapLValueMSIR` and dirties its
    heap object (`gc.dirty`) when the value is traced, as master's
    `CompileLValue (traced := TRUE)`.  Store, Swap and CompareSwap pass
    `var`'s container for the write barrier only when the value is
    traced, as master; before, an `AtomicInteger.T` in the heap got one.
    m3test p443: holders made old by a full collection, a failing
    CompareSwap into each, then allocation until the collector's own
    collections (some partial; `RTCollector.Collect` is always full)
    have run.  Without the dirtying the next scan of a holder follows a
    freed leaf and fails.
  - Fence passes its order (master's `CG.Fence (order)`); MSIRToLLVM
    emits no instruction for Relaxed (LLVM has no `fence monotonic`).
  - `AtomicAlign` (MSIRToLLVM) gives a pointer `Target.Address.bytes`.
  - AtomicRefany's Fetch*, reached only from m3core's module
    AtomicRefany (Check rejects them elsewhere), fault with
    ValueOutOfRange, as master aborts; no word arithmetic on a `gc_ref`.
  **Other back ends:** the integrated x86 back end's operations are wrong
  as written (#39: compare_exchange takes the expected address as the
  value and never writes back, the 64-bit exchange has no retry loop,
  fence asserts outside a call), the gcc back end's cm3cg crashes on
  them, and 32-bit targets other than x86 may need libatomic for 8-byte
  operations.

- **B105. Floats in records and arrays; a REAL packed at a bit offset.**
  Described above, under "Floats in records and arrays".

- **B106. SUBARRAY of elements that are not whole bytes; LOOPHOLE
  between signed and unsigned; the constant -0.0.**
  SUBARRAY of an array of `BITS 4 FOR [0 .. 15]` was refused by MSIR
  whatever its start ("SUBARRAY: non-byte-aligned element"), and the CG
  walk compiles one that starts, by a constant, at a whole byte: source
  that master compiles and runs right did not compile here.  The audit
  had one probe of it, with a start that is a variable, on which master's
  compiler fails an assertion; so the probe failed both ways and showed
  nothing.  The lesson is in the probes: one that fails both ways says
  nothing about the forms beside it that master compiles.
  The subarray is an open array, and its dope holds the address of a
  byte, so its first element has to be at one.  `Subarray.LValueMSIR`
  takes the start in bits, faults unless it is at a whole byte
  (`RuntimeError.UnalignedAddress`, as ADR of such an element does), and
  makes the dope there.  A constant start that is not at a byte is a
  compile-time error (`Subarray.Check`, a CM3 restriction).  The CG walk
  still fails its assertion on a start that is not a constant.  m3tests
  p406, e046; probes `A-sub08`, `A-sub09`.
  LOOPHOLE between two integer types of one size, one with negative
  values and one without (`BITS 8 FOR [-128 .. 127]` to `BITS 8 FOR
  [0 .. 255]`): the result kept the source's extension, so -2 stayed -2
  where its bits are 254.  The CG walk did it for every such value
  (master #1518).  MSIR did it for a variable narrower than a word:
  `LoopholeExpr.CompileMSIRWide` retyped the loaded bits only where
  `MSIR.Equal` said the types differ, and `MSIR.Equal` takes integers of
  one width for the same whatever their sign.  It goes by kind.  m3tests
  p403; probe `C-l03`.
  The constant `-0.0` was 0.0 in both walks: `ReelExpr.Negate` folded it
  as zero less the constant, and a variable or an element initialized to
  it was left as zero bits, -0.0 being equal to 0.0 (master #1519, whose
  `TFloat.Identical` is to come with the merge).  m3tests p404, e047.

Left as on master.  A fixed array whose rows are padded (a variable
`ARRAY [0 .. 1] OF ARRAY [0 .. 2] OF BITS 4 FOR ...`, or the referent
of a `REF ARRAY OF` such rows) passed to a formal with more open
dimensions gets a dope over its own storage and is read at the wrong
places.  B102's copy would be right for a VALUE or READONLY formal and
cannot be for a VAR one; the front end accepts all three.  It is to be
settled on master first.

Left, and legal either way: `ABS (-0.0)` is -0.0 lowered to C (M3C's
`x < 0 ? -x : x`) and 0.0 lowered to LLVM (`fabs`); an uninitialized
local traced at its declaration prints what the stack holds.

After these the two lowerings agree on 261 of the 269 probes.  Of the
other 8, three are the atomic operations, which neither supports and each
refuses in its own words; two print addresses and one a crash report's
pc; two are the pair left above.  (The count is the same after B97 to
B102: the fifteen probes those made compile give one output either way.)
The 28 probes only MSIR compiles, 25 then and three more with B97, have
each been read: all are right.  Both checks are by hand (`probe6l.sh`
and `score6l.sh` on the development machine, against an install whose
runtime was built through MSIRToLLVM); neither is in CI.

Two things in MSIRToLLVM are known to be loose and have not been seen to
matter.  A load or store of a 16- or 32-bit field at an odd byte (B94)
is written with LLVM's default alignment for the type, where `align 1`
is the truth.  A small integer argument to an external C procedure
carries no `signext` or `zeroext`; the value passed is in range of its
type, checked, so its upper bits are in fact its extension.  Further
probes of the word operations at every shift count, of integer
arithmetic at the ends of the range, and of sets of 64 and 200 elements
agree between the two lowerings.

**The review of step 8's expressions** (2026-12-29; findings X1 to X10 of
its inventory).  Rules first, where one was decided:

- **B107. INC and DEC (Tony, 2026-12-29).**  `INC (v, n)` locates `v` once,
  first; then evaluates `n`; then reads `v`, adds and stores.  So what
  `n`'s evaluation stores in `v` is kept (`INC (total, Sum (t))`, `Sum`
  adding to `total` itself), and what it does to a subscript or pointer in
  `v` does not move the update (`INC (a[i], F ())`, `F` changing `i`).
  MSIR read `v` before evaluating `n`; the CG walk kept the first but
  located `a[i]` after `F`.  `Dec.Update`, m3test p482.
- **B108. A BOOLEAN is 0 or 1 (Tony, 2026-12-29).**  BOOLEAN is the
  enumeration `{FALSE, TRUE}`, so MSIR gives it `i1` and nothing allows for
  other values.  C's rule that any non-zero value is true has no place in
  the front end: an EXTERNAL procedure, or C that stores through a
  pointer, must supply 0 or 1 where the interface says BOOLEAN, and one
  that may supply anything else is declared as an integer
  (`Ctypes.int`, WinDef's `BOOL`) and compared with 0.
- **B109. A constructor of run-time shape is built in the traced heap.**
  B31's rule for a VALUE open array, for the same reasons: its size is
  unbounded and it is often made in a loop.  `DynOpenConstructor` used a
  dynamic `alloca`, freed when the procedure returned; nothing in the
  front end uses one now.  The temporary is an ordinary `REF ARRAY OF`,
  dirtied before each element after the first is copied in, as evaluating
  the element may have collected.  m3test p480.  Its rows, if they do not
  fill whole bytes, are copied by bits, side by side (p487; the CG walk
  failed an assertion).
- **B110. Read barriers that D30 calls for and MSIR did not make.**  A
  traced reference seen through a LOOPHOLE as an untraced type was loaded
  at that type, so that neither the load nor its consumer gave it the
  barrier: such an operand is now compiled as a value, by its own node,
  and then reinterpreted (`LoopholeExpr.NeedsBarrier`; also a record
  holding references, which the CG walk missed).  An open array's
  elements copied into a constructor whose first element fixes the shape
  took no block barrier (`ArrayExpr.CompileLV`); nor did those of an open
  array assigned to a fixed one as a record constructor's field, a result
  or a new object's field (`AssignStmt.FixedArrayValue`, which every such
  conversion now goes through).  m3tests p478, p479 and p488
  look at the object's gray bit during a collection.  Left: a component
  selected from a LOOPHOLE used as a designator (`LOOPHOLE (h.f, R).i`)
  is a load of an untraced type and has no barrier, as in the CG walk.
- **B111. Lengths of arrays of elements under a byte.**  Such an array is
  bytes to MSIR, and its MSIR length a number of bytes.  NUMBER, LAST,
  BITSIZE and the subscript check of a constructor that is not constant,
  and `=` of open arrays, took it for the number of elements.
  The number of elements is in the array's dope (B115); the front end must
  not take it from `MSIR.FixedArrayLen`.  m3tests p476, p486.
- **B112. Smaller ones.**  An element of a set constructor was narrowed to
  the set's width before its range check, so `S {257}` was `S {1}`
  (p475).  CompareSwap and IsLockFree yielded an `i1` where BOOLEAN
  expressions yield machine width, as ISTYPE did (B46; p477).
  `<*TRACE*>` did not see VAR actuals or atomic writes (p481).  ADR of a
  variable, field or element holding a traced reference had the slot's
  type, so `RETURN ADR (r.f)` did not compile: it is an ADDRESS (p485).
  `CheckExpr.Guard` took bounds as the host's INTEGER: on a 32-bit
  compiler a LONGINT was checked against 32-bit extremes, or not at all
  against a bound that did not fit; they are target integers (p484), as
  are a LONGINT variable's initial value and a FOR step.  CASE labels are
  still the host's INTEGER.
- **B113. A dereference of NIL whose value is unused.**  `r^` is a checked
  runtime error if r is NIL (2.6.3), whatever becomes of the value: EVAL
  evaluates its expression (2.3.3), and so does an assignment to a
  variable that is never read.  MSIR left the check of a small offset to
  the hardware, but MSIRToM3CG drops a load whose value is not used, and so
  do the C and LLVM optimizers.  The front end now states every
  dereference as a `nil_check` with what it needs (`MSIR.NilNeed`):
  *Always* a test (offset unknown, or beyond the first readable page),
  *Deref*, or *Access* (the reference is itself a LOOPHOLE).
  `MSIRNil.Resolve`, run once in `EndUnit` before any lowering, removes
  those the hardware is sure to make: before anything the program could
  observe there is a store, or a load whose value is used on every path.
  So the lowerings agree, and a used load still costs nothing.
  - A C or LLVM optimizer takes a load to show that its pointer is not
    null, deletes a check that follows, and then deletes the load too.  C
    is therefore compiled with `-fno-delete-null-pointer-checks`
    (`m3back_c_nil`, for MSIRToC's typed C as well), and MSIRToLLVM's
    procedures are `null_pointer_is_valid`.
  - The policy is `Derefs` (Tony, 2026-12-29): also tested is a dereference that reads
    nothing before something the program could observe (WITH, a VAR or
    READONLY actual, ADR, SUBARRAY, a value of no size), so that the error
    is reported there (m3test p490).  Not reported: a value only an
    optimizer finds unused, after inlining or constant propagation, or
    because a later store overwrites it; `All` (`@M3msirnilall`) reports
    that too.  `Loads` (`@M3msirnilloads`) tests only references that have
    a load that may be unused; `None` (`@M3nomsirnil`) is as before.
  - The address of a field through a LOOPHOLE, `ADR (LOOPHOLE (a, T).f)`,
    is never tested when nothing is read, under any policy: unsafe code
    computes offsets and passes C possibly null addresses so.  A reading of
    "as on master", not of the report.
  m3tests p489, p490.
- **B114. MOD of floating-point operands with a large quotient.**
  `x MOD y` is `x - y * FLOOR (x / y)` (report, 2.6.10).  The front end
  takes the floor with `fpfloor`, which LLVM does in floating point, but
  MSIRToC and MSIRToM3CG went through an Int64: `1.0d30 MOD 7.0d0` was
  0 through LLVM and 9.999999999354364d29 in C.  `fpfloor`, `fpceil` and
  `fpround` now give a floating-point integer of any magnitude in every
  lowering.  MSIRToC calls C's `floor`, `ceil` or `trunc`, as its FLOOR,
  CEILING and ROUND did already.  MSIRToM3CG, whose target has only
  conversions to integers, converts what is below 2^63 in magnitude and
  leaves the rest, which is integral already, but for a binary128 EXTENDED
  below 2^112, converted in two parts (`GenRound`).  Under an `fptosi`,
  as FLOOR generates it, they are one conversion as before.  `ModExpr` adds
  0.0 to the floor: FLOOR's result is an INTEGER, so its zero is not
  -0.0.  `TFloat.Mod` folds constants the same way, for a quotient of any
  size, each operation rounded to the operands' type; it computed REAL
  in LONGREAL and rounded once, so constants and variables differed.  A
  quotient that overflows to infinity still gives an infinity or a NaN,
  which is the formula's value; the report allows a method that avoids
  that, and none is used.  m3tests p491.
- **B115. An open array always has a dope.**  B84 left the elements of a
  constant or constructor of open array type with no dope, and every place
  that takes an array had to ask whether it had one.  B93 and B111 are
  places that did not.  Now, as in SRC and on master, an expression whose
  type is an open array is a dope wherever it is used, and only
  `ArrayExpr` knows that it lays out the elements first, flat, to build the
  rows of a larger constructor.  So `IsFlat`, `FlatSizes`, `FlatLength`,
  `DopeOverFlat`, `OpenLValue` and `OpenSize` are no longer exported, nor
  is `Expr.StaticLength` needed.
  - A constant's dope is constant data (`ArrayExpr.ConstDope`), one for
    each use: passed READONLY, a constant is not a designator, so two uses
    of it must not have the same address (p271).
  - The dope costs nothing where its contents are known.
    `MSIR.NoteDope` records them, and `BuildOpenArraySize` and
    `BuildOpenArrayElemAddr` then give the length as a constant and the
    element as a fixed array's, without reading the dope.
  - Found with it: `SET OF [0..190]`, 24 bytes, was 32 bytes apart as an
    element of an open array in LLVM, which rounds an i192 up to its
    alignment (`MSIRToLLVM.EmitOAElemAddr`); a constant with an empty row
    (`ARRAY OF ARRAY OF INTEGER {ARRAY OF INTEGER {}}`) could not be passed
    to a procedure; and a constructor given to a fixed array with padded
    rows failed an assertion (`ArrayExpr.CheckFixedOpenEltPack`).  A
    constructor of two rows of three 4-bit elements, assigned to an open
    array, left its second row at the next byte; p487's expected output had
    the wrong digits, which hid it.
  m3tests p527 and p528.
- **B116. FIRST of an open array did not evaluate it.**  The report
  (2.6.13) has FIRST, LAST and NUMBER evaluate an array argument if it is
  an open array.  FIRST was folded to 0, so `FIRST (F ()^)` did not call F
  and `FIRST (r^)` did not notice that r was NIL.  It is still a constant
  for a name, whose evaluation does nothing.  SRC and master did the same;
  master's NUMBER and LAST also skipped a constructor.  m3tests p529.

- **The CG walk's own bugs the probes found**, on master.  Fixed there:
  B77 (#1477), B76 (#1478), B80 (#1479); `NUMBER` and `LAST` of a
  non-constant open constructor (#1481); equality evaluating an operand
  twice (#1482); M3C's width of a packed integer type (#1483); `..` in a
  nested constructor (#1484).  All are merged here.  Also fixed on master
  and merged here (#1490 to #1495): a global of
  fixed array type whose initial value is an open array constant was
  allocated a dope's space and initialized with a dope
  (`Variable.AllocGlobalVarSpace` and `ArrayExpr.GenLiteral` went by the
  constant's representation, not the variable's type), so it overlapped
  the next global (#1490; `AllocGlobalVarSpace` now gives a dope's space
  only when the variable's own type is an open array; master's
  `GenLiteral` now writes only the elements for a fixed array type, and
  here, where the CG `GenLiteral` is gone, `GenLiteralMSIR` builds the
  image from the variable's fixed array type, so it no longer trips M3C's
  `offset >= self.current_offset`); FOR with a constant zero step and FROM above TO
  ran once (#1491); a subscript of an open constructor (#1492) and an open
  constructor compared with an open array (#1493), both because the
  constructor was not told it is wanted as an open array
  (`ArrayExpr.NoteTargetType`); LOOPHOLE between a structure and an
  address-like scalar of its size, taken for a no-op because both are
  addresses on CG's stack (#1494); two procedure values that are both
  closures always compared unequal, the test of the second having its
  targets the wrong way round (#1495).  A second round, merged on
  2026-12-01 and merged here (#1496 to #1502): `WinUser.NMHDR`'s size;
  M3C's struct for a record with a member whose C type is not its size
  (B95 here was its first form; M3C is now master's), and for an array
  of no elements (#1502); an ordinal packed into more bits than it
  needs, outside a record (#1498, completed by #1501); a signed packed
  field read through an address that is only byte-aligned; `BITS FOR`
  refused for a type that holds a traced reference (#1500, B103).  No
  PR yet, found with
  B97 to B102: equality of two open arrays of elements under a byte is
  TRUE whatever they hold; three internal errors of CG ("non-byte-aligned
  offset") for a field of an element, at a variable index, of a packed
  array of records longer than a word (`a[i].g`, `a: ARRAY [0 .. 9] OF
  BITS 12 FOR RECORD ...`), for a WITH alias of a row at a bit offset
  that a nested procedure captures, and for a constructor of three open
  dimensions of four-bit elements with an element that is not constant;
  SUBARRAY of an array of elements under a byte fails an assertion in
  the compiler.  No PR yet, from before: a fixed array of rows of
  elements under a byte passed as an open array of open arrays (the rows
  are padded, the formal expects them side by side: wrong values, no
  diagnostic); a store through a LOOPHOLE of a packed field to a signed
  type spills into the next field; LOOPHOLE between signed and unsigned
  subranges of one size; the constant
  `-0.0` is +0.0 (in both walks); an ordinal packed into more bits than it
  needs, outside a record or array (`VAR a: BITS 16 FOR [-100 .. 100]`;
  `a := -3` reads 253), as a variable, a formal, a referent or a WITH
  alias: an assignment stores it by the designator's representation type,
  which for a variable is the type less its packing (eight bits), and
  `Variable.Load` loads it at the packed size (sixteen).  A field is
  right.  It is so in d5.12.1 too.  (Fixed on master by #1498: a scalar
  outside a record or an array is its type less any BITS FOR, in size
  and in memory type, as `Expr.RepTypeOf` has it.  MSIR had held such a
  value at the packed width throughout; with #1498 merged the front end
  allocates the variable at the unpacked size, and MSIR follows:
  `Variable.StorageType` and `MSIRType.TranslateVar` give the storage
  type of a variable, a formal, a captured variable, a WITH alias and a
  referent, and INC and DEC go by the designator's representation.
  m3tests p385 here and p390 from master.);
  several compiler assertions (`SUBARRAY`
  of a call or of a constructor, a field of a nested packed record, an
  open array of zero-size elements, `ArrayExpr.m3:838`, a constructor of
  elements of twelve bits (B91), an open constructor of fixed arrays
  passed to a formal with more open dimensions (B93)).  Each to be
  reproduced on master and given its own PR.  #1490 to #1495 were merged
  on 2026-12-01 and are merged here.

A structural note for step 8.  B79 and B80 have one cause: the CG walk
has one procedure that stores a value of a type at a location
(`AssignStmt.DoEmit`), with every check and every array case in it, and
every construct uses it.  The MSIR walk has `AssignStmt.CompileMSIR` for
the statement and stores by hand elsewhere (constructors, NEW, RAISE,
RETURN, initializers), each site choosing its cases by the MSIR types of
the values.  The fixes above add the checks site by site.  The durable
form is an MSIR `DoEmit` that the statement and every other site call.

**Debugging audit (2026-12-02).  Gates 6b.2 (Tony, 2026-12-02).**
6b.2 deletes the CG walk, so MSIRToM3CG becomes the only source of debug
information for the C, gcc and integrated back ends.  One probe
(`Main.m3`, `Opq`: a variable of each type, as a local, a VALUE, VAR and
READONLY formal, a global, an up-level variable of a nested procedure, a
WITH, FOR, TYPECASE and handler binding; a RAISE through three frames; a
second thread) was built by master (CG walk) and by `msir-6b` (MSIR),
and run under lldb (ARM64_DARWIN), gdb 15.1 and m3gdb (AMD64_LINUX).
`-O0` throughout.

| | master | msir-6b |
|---|---|---|
| **C back end** (lldb, gdb) | Every variable typed: enumerations, subranges, sets and records by their typedefs, TEXT, REFANY, typed REF and VAR/READONLY pointers, `_static_link` to the parent's frame type, the WITH alias.  About 10 temporaries per procedure. | Locals of BOOLEAN, CHAR, WIDECHAR, enumeration, subrange, set, TEXT, REFANY and procedure types, and nested records, are raw words (`struct_8_t {a = {108}}`).  About 100 temporaries in one procedure, 50 in the module body.  VALUE formals listed twice (the parameter, then its spill).  VAR/READONLY formals `ADDRESS`.  Up-level variables `__cap_0`..`__cap_2`.  No WITH alias.  `_result` and a second `cl` in a thread's apply.  `next` through declarations goes 72, 73, 72, 73 (master 72, 74, 75, 76). |
| **gcc back end** (m3gdb) | Everything in Modula-3's terms: TEXT contents, objects by field, sets as `{Green}`, records, open arrays, procedure values by name, the WITH alias. | m3gdb: "Debug info for file Main.mc not in stabs format"; it sets no breakpoint in Main and shows nothing.  gdb: nearly every local, `INTEGER` included, is `{<No data fields>}`; about 60 `L_N` temporaries. |
| **Integrated back end** | Procedure names and line numbers only (`NTObjFile`: S_LPROC32/S_GPROC32 and line tables; no types or locals). | Not yet compared: the line tables must match.  (Compared 2026-12-06: see "The 6b.2 gates".) |
| **Both** | Variables are `name_L_N` on the C path, `M3_xxxxxx_name` on gcc's, so lldb and gdb cannot find them by their Modula-3 names; m3gdb can. | Same. |

Backtraces through RAISE, threads, line breakpoints and `finish` work
in every build.  Pre-existing on master: m3gdb 6.4 cannot place a
breakpoint in a position-independent executable (the probe was relinked
`-no-pie`), and an EXTENDED local shows 0 through gcc on AMD64_LINUX.

The C and gcc rows are B52's partial rebuild of type declarations, seen
in a debugger, together with two things B52 did not cover: the
temporaries MSIRToM3CG declares as named locals, and the formals'
spill copies.  To close before 6b.2:

1. Declare every local and formal with its Modula-3 type, ordinals
   included (B52 leaves widened ordinal locals untyped: declare the
   type and let the back end widen), and rebuild the types B52 skips:
   objects, opaque types, sets, packed types, procedure types, open
   arrays.
2. Temporaries: declare them unnamed (as the CG walk's are) or not at
   all, so the debugger lists only source variables.
3. One entry per VALUE formal: the parameter carries the name and type
   and its spill is anonymous, or the reverse.
4. VAR and READONLY formals as typed pointers.
5. Up-level variables under their names: the captures `__cap_N` named
   after the variables (or a frame record, as the CG walk's static link).
6. The WITH alias as a typed pointer.
7. Source lines in declaration order (the ping-pong between lines 72
   and 73).
8. gcc: find why m3gdb does not take MSIR's stabs (the first stab of
   the unit, `set_source_file` or the unit's type stabs), then rerun the
   m3gdb probe.
9. Integrated back end: compare the line tables.

**Progress (2026-12-02, later).**  The principle (Tony): MSIR must say
the true thing, so every back end inherits it, and land as a qualitative
improvement over master, not parity reached by back-end patches.

- *Variables at their declared width.*  An ordinal local or VALUE
  formal had a word-wide slot (`alloca i64` for a BOOLEAN); the CG walk
  declares it at its own size.  `Variable.AddLocalMSIR` and
  `BindFormalMSIR` now give every variable a slot of its storage type
  (`alloca i1`, `word8`, `enum`), as address-taken locals already had;
  `VarMapAdd`/`LookupVar` widen reads, and a FOR loop counts in a
  separate wide slot when its variable's is narrower (B39).  Sites that
  stored a computed value straight into the slot now fit it
  (`MSIRBuilder.FitToSlot`; WITH of a value, p396).  It also removes a
  latent big-endian fault: a word slot passed to a VAR BOOLEAN formal was
  read as its first byte.
- *The globals records* (item 8): `MSIRToM3CG.DeclareGlobalRecords`
  declares the typeid -1 records of the constant and data segments, with
  a field per global, as `Module.GenLinkerInfo` does; the gcc back end
  turns the second into the `MR_zzzzzz` stabs type, and m3gdb, which
  rejected MSIR's units ("not in stabs format"), reads them.
- *Every declared type* (`Tipe.Compile` retains its debug type, under
  its declared name): a unit's types reach the back end whether or not a
  variable has them, as the CG walk's `Type.Compile` declares them
  (RT0's `Typecell`, without which m3gdb prints no object).  A procedure
  type is declared as ADDRESS for now, so a record with a procedure field
  is declarable.
- *Sets*: a set's debug type records its domain (`MSIR.DbgSetSetOf`),
  and MSIRToM3CG declares it (`declare_set`); records holding sets follow.
  TEXT and REFANY (aliases of builtins) get their size, so their type.
- *Opaque types and revelations*: the unit's opaque types and full
  revelations are recorded in the module (`MSIR.ModuleAddOpaque`,
  `ModuleAddReveal`, from `OpaqueType.Compiler` and `Revelation`) and
  declared (`declare_opaque` first, `reveal_opaque` after the types); an
  opaque type keeps its own UID instead of becoming ADDRESS, and every
  revelation's right-hand type is retained, in an interface as in a
  module, as the CG walk's `Type.Compile (t.rhs)` declares it.  Every
  TYPE name is declared, a builtin's too (`Text.T = TEXT`).  m3gdb finds
  TEXT's representation by those names (`Text.T`, `TextLiteral.T`), and
  now prints a TEXT's contents.
- *Formals*: a VAR or READONLY formal is an indirect type to its referent
  (`declare_indirect`, typeid NOT referent, as `Variable.Declare`), so
  m3gdb shows the variable (`rInt = 42`) and M3C a named typed pointer
  (`Main__Pt *`, where master's is a hash name);
  a scalar VALUE formal whose value only fills its slot *is* that slot
  (`SpillOf`), one variable, not the parameter and its copy; an
  aggregate's address parameter is `_param_struct_pointer_x`, as M3C
  names the CG walk's.
- *Up-level variables* (item 5): a lambda-lifted capture is named after
  the captured variable (`c.x`, shown as `x`), and one passed by address
  carries the variable's debug type, so the nested procedure shows the
  outer variables by name: m3gdb `oLocal = 55`, `oPt = RECORD x = 11;
  y = 12; END`; lldb an `INTEGER *` and a `Main__Pt *` through C, and the
  same through LLVM.  Master shows an untyped `_static_link`.

With these, m3gdb on MSIR's gcc output shows what it shows on master's
(locals of every kind but the four below, VAR/READONLY formals by value,
objects, TEXT contents, sets, records, backtraces through RAISE,
threads), and more in a nested procedure.  m3tests: 549/549 through C and
through LLVM on ARM64_DARWIN.

Still open: open arrays (the dope's element type is not in the debug
type; master declares `declare_open_array`), procedure types with their
signatures (master's m3gdb names a procedure value), packed arrays, the
WITH alias (to be described as the variable it names, not given a slot),
the order of line entries through declarations, the constructor
temporaries, and the LLVM path's own findings below.

**Next, after those (Tony, 2026-12-02): DWARF for Modula-3 on the LLVM
path.**  It gates LLVM as the default back end (O23), not 6b.2.  The
LLVM path's DWARF is a C programmer's view: `DW_LANG_C99` (a deliberate
workaround: Apple's lldb shows no variables for `DW_LANG_Modula3`),
subranges as their base integer, sets as bytes, open arrays as an
anonymous dope struct, VAR formals as plain pointers, procedure types
without signatures, no WITH alias, WIDECHAR as `unsigned short`, nothing
for tracedness, brands, exceptions or RAISES.  A pass over MSIRToLLVM's
debug output using what MSIR's debug types now carry: subrange types with
bounds, `DW_TAG_set_type` over the domain (`DbgSetOf`), open arrays as
dynamic arrays whose data location and count are expressions over the
dope (`DbgOpenOf`), VAR/READONLY formals and by-address captures as
`DW_TAG_reference_type`, signatures (`DbgProcSigOf`), the WITH alias as
a location expression, WIDECHAR as a character; and the audit's LLVM
bugs (a formal stale at the entry breakpoint, EXTENDED on AMD64_LINUX,
READONLY records and VALUE open arrays missing).  To check first: which
of these LLVM 22's DIBuilder emits (standalone `DISubrangeType` is
recent).  The language tag stays C99 until lldb can take a Modula-3
plugin (MSIR-ROADMAP.md §3 item 3).

*Done 2027-01-02: what lldb and gdb got wrong.*  `m3-sys/msir/test/run-debug-test.sh`
builds a small program at MSIRObj, stops in it with lldb (Darwin) or gdb and
checks 19 things they show; msir CI runs it with gdb.
- The source file is found: a unit's `DIFile` is the path cm3 was given and
  the directory it ran in.
- A formal is right at the entry breakpoint: everything up to the last store
  of a parameter into its slot has line 0, so the debugger stops after it.
- Every formal is there, VALUE, VAR and READONLY, and every variable of an
  outer procedure, in source order: each has a slot of its own (`%dbg.N`) if
  it is not already in memory.  A `dbg.declare` of a parameter's value is
  lost at the first call.
- Sets of up to a word are enumerations of flags over the domain
  (`Red | Blue`), since gdb cannot print a `DW_TAG_set_type` ("Unhandled type
  code 11").  Larger sets are still words.
- Packed arrays of up to 256 elements are records of bit fields (`[3] = 5`).
  LLVM has a bit stride for arrays only from 21.
- Open arrays are arrays whose data location and count come from the dope
  (gdb).  lldb does not follow them, so on Darwin they are a record of a
  typed `data` pointer and `count`.
- EXTENDED on AMD64_LINUX is a typedef of `_Float128`, the name by which gdb
  knows a 128-bit float from an x87 one.

Still open from the list above: subranges with their bounds (one-byte
integers show a character too), WIDECHAR, signatures, the WITH alias.

*What DWARF cannot say, or says only awkwardly (recorded 2026-12-04).*
The pass above covers what DWARF has tags for.  These have none, and
while a process is live `RTDebug.Format` covers them from the typecode
and typecell (MSIR-ROADMAP.md §3 item 2); a core file has only the
DWARF, so there they show:
- tracedness and brands: no DWARF notion of a collected pointer or a
  brand; at most a vendor annotation, as `m3.uid` is, which lldb ignores;
- dynamic type: the referent's type is the typecode in its header; DWARF
  cannot say "look in the header" (C++ debuggers use vtable symbols, a
  convention outside DWARF);
- partial revelations (`T <: Public`) have no counterpart; a full
  revelation is C's incomplete type completed by name in another unit,
  which works now that names are qualified;
- an object's fields under an opaque supertype lie at a run-time offset
  (the typecell's `dataOffset`): expressible only as a location
  expression for the member offset, as C++ does for virtual bases;
  unchecked what MSIRToLLVM emits for it;
- methods and method suites map only loosely onto C++'s vtable
  description;
- closures (a nested procedure's value) have no form;
- exceptions have no construct; RAISES could use `DW_TAG_thrown_type`;
- structural type equivalence: DWARF types are nominal, hence the fragile
  dedup by name and field count (deferred review item 3).  *To try:*
  DWARF type units keyed by a 64-bit signature, which M3's fingerprints
  are, so that a type is one description however many units use it.

**Also on the agenda (Tony, 2026-12-03): CASE jump tables and SSA values
through M3CG.**
- *CASE jump tables (B54).*  **Done 2026-12-06; see B54.**  CASE
  lowered to a chain of compares, so a
  dense CASE loses master's jump table (`case_jump`, 776 in the tree's
  CG output).  An MSIR switch instruction (value, default, cases as
  ranges to blocks), made by `CaseStmt` and `TypecaseStmt` where they
  now chain compares, lowered to `case_jump` by MSIRToM3CG where the
  labels are dense and to compares where they are not, and to LLVM's
  `switch` by MSIRToLLVM, which chooses for itself.
- *SSA values through M3CG.*  MSIRToM3CG gives every SSA value a local
  of its own (`declare_local` 735k against the CG walk's 34k): the C
  that M3C writes is about 2.3 times larger, building m3core, libm3,
  m3middle and m3front takes about 30% longer (206 s against 156 s,
  2026-11-30), and a debugger lists dozens of temporaries per procedure
  (the debugging audit's item 2).  A value used once, in the block that
  defines it, and not across a call that can raise, can stay on M3CG's
  stack, as the CG walk's do; a value that lives longer needs a temp,
  unnamed and freed when its last use is past (`declare_temp` /
  `free_temp`), so M3C reuses it and a debugger does not list it.  (M3C
  does not reuse a freed temp; MSIRToM3CG shares the slots itself since
  2026-12-21, see the status table.)
  Measure the C size, the build time and the debugger's locals against
  the CG walk before and after.

**Progress (2026-12-03): padded rows of elements under a byte (#1522,
#1559).**  Master's #1522 made it a CM3 restriction to use an array whose
rows of elements under a byte are padded (`ARRAY [0..1] OF ARRAY [0..2]
OF BITS 4 FOR [0..15]`: 12 bits of elements in 16) as an open array of
open arrays, whose rows are side by side: the CG walk read and wrote the
wrong bits.  MSIR does what a copy can do, element by element, so under
MSIR (`ArrayType.PaddedRowsByElement`: MSIR -> M3CG or an MSIR mode of the
LLVM path, and the padded side a fixed array) the restriction is lifted
for `=`/`#`, assignment either way, an initial value, `RETURN`, and a VALUE
parameter either way: the fixed side repacked with its rows side by side
(`ArrayType.FlatData`, which already served `=` and constructors) or
unpacked into its padded rows (`ArrayType.UnflatData`), from
`AssignStmt.CopyPaddedMSIR`, `FixedArrayValueMSIR` (RETURN, RAISE, NEW,
record constructors), `Variable.StoreInitMSIR` and `Formal`'s VALUE
paths.  It stays a restriction for VAR and READONLY formals, which see the
actual's own storage, and where the padded side is itself open (`ARRAY OF
Row`), whose shape is not static: both need a strided dope (#1559).
m3tests p412 (two and three dimensions); p393's comparisons pass again;
e045 expects 7 errors here where master expects 12.  Under `@M3nomsircg`
the restriction is as on master.  m3tests 559/559 through C, 558/559
through LLVM (p411: MSIRToLLVM does not yet pass EXTERNAL records as C
does; for the LLVM pass).

**Scoreboard (2026-12-03, magpie, `aa9dca099f` against master
`657397b850`).**  273 probes: 225 the same, 30 that master cannot build
and MSIR can, 13 that fail both ways (five are the atomics, which m3core
has not built since 2010; C-f01, C-f05 and C-f06 mix VALUE uses, which
MSIR now compiles, with READONLY ones, which stay a restriction under
#1559), and 5 whose output differs, none an MSIR bug:
- A-adr03 and A-adr03b read the first word of an open array's dope, a
  heap address, which differs from run to run in both builds;
- A-flt01: MIN and MAX of floats with a tie or a NaN, as kept
  (2026-12-02);
- C-f09: `Order (g, Bump (), g)`; MSIR evaluates actuals left to right,
  and the order "is undefined" (2.3.2);
- D-debug_stmt: `<*DEBUG*>` messages only when the condition holds, as
  kept (2026-12-01).
The output differences of 2026-12-02 that master's #1541 to #1551
removed (A-eq15, C-l01, C-l03, C-v01, C-v02) are gone.

**Temporaries, first part (2026-12-03; the agenda's "SSA values through
M3CG").**  MSIRToM3CG gave every SSA value a local of its own.  Now:
- a pure instruction whose result nothing uses is not generated, and its
  operands lose that use, to a fixed point (the front end computes many
  element addresses it does not use);
- the unused result of an instruction generated for its effect goes into
  one discard variable per M3CG type per procedure.  **Not `pop`:** the
  gcc back end (m3cc) keeps a call with a result as an expression on its
  stack until something uses it, and `pop` drops it, call and all; M3C
  writes a popped call as a statement.  Popping made `EVAL Cstring.memcpy
  (...)` in `RTLinker.ExpandModuleTable` vanish, and the gcc-built cm3
  faulted at start-up (msir CI, `f1b233467b`); the integrated back end's
  p102 on I386_NT was the same.  A store makes the call a statement in
  every back end.  A `gc.load`'s result keeps its temporary, since its
  read barrier reads it back;
- `PushesOnce` knows that `gc.load`, `gc.store` and the kept checks push
  their operands once, so an address or bound used only there is built
  where it is used;
- an `unwind_to`'s branch arguments count as uses (they did not, which
  the dead-value pass would have taken for no use);
- `@M3nomsirdead` turns the first two off, `@M3msircgstats[=FILE]` counts
  why each remaining value has a temporary.
dbg-audit's `Main.Locals`: unnamed temporaries 64 to 31 (the CG walk has
6).  m3core, libm3 and m3front: 91,151 temporaries to 74,369 (18.4%).
Of the rest, 20% are call results, 17% `gc.load`s (whose barrier needs
the value twice, as the CG walk's does), 10% loads used twice, 9% values
used once but past an impure instruction.  Next: a call's result used
once, by the next instruction, left on the stack (not across another
call: the integrated back end cannot keep values there).

**Stepping through declarations (2026-12-03; the debugging audit's
item 7).**  `next` through `Main.Locals`'s declarations went 72, 73, 72,
73 ... (master 72, 74, 75, 76).  Two causes: `Variable.UserInitMSIR` did
not put the line at the variable's declaration, as `UserInit`'s
`Gen_location` does, so every initializer had the procedure's line or its
VAR's; and a constant stored into a narrow slot (the declared-width
slots) was a sign-extend of an extract, which M3C writes over several C
lines after one `#line`, so a debugger stepped to the continuation lines
as later source lines.  `UserInitMSIR` now sets the line from `DeclLine`,
and `CoerceToMSIR` folds a constant that fits both its type and the
target type.  `next` now goes 72, 74, 75, ... 86, one stop per
declaration; what remains is 87/88 and 89/90, whose initializers are
record and array constructors (lPk, lArr, lArrC, lPkArr): the audit's
item 2, the constructor temporaries, is next.

*The rest is M3C's, not MSIR's (2026-12-04).*  87/88 and 89/90 have the
same cause as the narrow-slot case: lPk's packed fields are an
`m3_insert` of an `m3_extract`, and M3C builds those, as it builds calls,
`m3_div`/`m3_mod`, `m3_min`/`m3_max`, `m3_abs`, compares, xor, set
operations, `memcpy` and range checks, with newlines inside the
expression.  `print` re-emits `#line` only after a piece of output that
ends in a newline, so clang numbers the continuation lines N+1, N+2, ...
and the line table has rows for later source lines inside statement N.
Folding more in MSIR would only hide it, and the CG walk can meet it
too, so the fix is in M3C: each generated expression on one physical
line (branch `m3c-one-line` off master; 25 builders).  With it, `next`
goes 72, 74, 75, ... 99, one stop per declaration.  Constructor
temporaries as such (the audit's item 2) are then only a matter of how
many locals a debugger lists, which is gate 1's.

**The 6b.2 gates (2026-12-06).**  The three gates of 2026-12-02, in the
agreed order, are met; 6b.2's excision is next.

*Gate 1, temporaries (2026-12-04).*  A scalar SSA value whose uses all lie
in its defining block is a `declare_temp`, freed after its last use in
generation order (`49e53af875`), and so are aggregates and wide-set
constants (`23bc6183da`); only values live across blocks keep a
procedure-wide local.  Locals over m3core, libm3 and m3front: 94,244 to
37,983 (the CG walk's 18,805).  The integrated back end reuses a freed
temporary's slot for a later `declare_local` (`get_temp_var`), so a
cross-block value declared lazily, in the middle of the body, could share
a slot with a temporary of a block placed earlier: the MSIR-built cm3
faulted in `QScanner.Init` on I386_NT (msir CI 47252492340).
`DeclareCrossBlock` now declares every cross-block value before any code,
which is M3CG's contract for a body local (`0ae2373c20`).

*Gate 2, stepping order.*  With #1580 (M3C writes each expression on one
line; master `ce0408bb09`, merged into msir-6b at `8d9cf6d593`), `next`
through `Main.Locals` stops once per declaration, in order: 71, 72, 74,
75, ... 99, 101, 102, 108, as master.  Then the fixes found by stepping
out of procedures and through the module body:
- *A procedure's end.*  A procedure that falls off its end returned at
  its last statement's line, so `next` from that statement went straight
  to the caller.  `Procedure.EndBodyMSIR` puts the return at the END
  line, as the CG walk's `Gen_location (p.end_origin)`, after the
  "function may not return a value" warning, which stays where the CG
  walk gives it (p350).  `Module.EmitBody` does the same for the module
  body's END.
- *The module binder.*  MSIRToM3CG makes the module body `M__M_M3` and
  `M_M3` a binder that calls it; the binder had line 1, so stepping out
  of the body stopped at line 1.  It takes the body's return line
  (`ReturnLine`).
- *Nested procedures.*  `GenBodyMSIR` is reached from the parent's scope
  initialization, and `BeginProc` took the procedure's line from the
  scanner, still at the parent's header: `Outer.Inner` began at 135,
  `Outer`'s line, not 137.  `GenBodyMSIR` now sets the scanner to the
  procedure's own origin first, and restores it after.
- *Expanded runtime operations.*  `MSIRRuntime.Expand` builds a NEW's
  allocator call, a check's test and fault, a RAISE and a method lookup
  at expansion time, when the current source line is 0, so their code had
  no line and took the previous one.  Each expansion is now built at the
  line of the instruction it replaces.
- *Allocas* are hoisted to the entry block and carry the line of the
  statement that needed them; MSIRToM3CG set that line for each, though
  an alloca generates no code, so the entry block's first code (line 190's
  NEW) was attributed to line 197, the last alloca's.  An alloca no longer
  sets the line.
- *TYPECASE cases.*  A case's binding (`| RefPt (tc) =>`) had the
  TYPECASE's line; it is now at the case's line, as `CompileCaseBody`'s
  `Gen_location (c.origin)` puts it.  The audit probe's C now has line
  154, the case, which it lacked; m3tests 560/560 through C and through
  MSIRToM3CG.

*Gate 3, the integrated back end's line tables.*  The probe built by
master and by msir-6b with the integrated back end on I386_NT, compared
procedure by procedure (`dumpbin /linenumbers`, COFF line numbers) and by
stepping under cdb.  Stepping through `Main.Locals` and out through the
module body: 71, 72, 74, ... 99, 101, 102, 108, 200, 203, ... 208, 209,
master's sequence less 103 and with the module body's END (209), where
master leaves the body at 208.  The line tables match master's, but for
these, none a defect:
- *Dead EVALs* (103, 120, 131): an EVAL of loads and arithmetic with no
  check generates no code under MSIR, so it has no row; an EVAL with a
  check keeps the check and its line.
- *A VALUE open array* (115, `vOpen`'s line): the CG walk copies it in
  the callee at the formal's line; MSIR copies it at the call, so the
  callee has no code for it.
- *Block placement*: `Bindings`'s rows come in a different address order,
  and `Catcher` has a second 176, because MSIR places handlers and the
  RAISE after the normal path.  Each row has its right line, and the
  debugger steps in execution order.
- *No `M__E_RAISE` helper*: the CG walk makes a raise procedure for each
  exception with an argument; MSIR raises inline.  A breakpoint on the
  runtime's raise serves both.
- *`_MM_M_CRASH`'s line* is the last line set before it in both (24 in
  master, 209 in MSIR); a fault's line is passed to it as an argument.
The repeated first row that some procedures had (72 72, 135 135, 148
148, 168 168) went with the alloca change.  With the TYPECASE change,
`Bindings` has a row for 154, the case, as master does: lines 151 to
156 one row each, where 153 (the TYPECASE) had two and 154 none.


The LLVM path (DWARF from MSIR's debug types) is the best of the three
and is not 6b.2's, but the audit found: a formal read at a procedure's
entry breakpoint shows a stale slot (the breakpoint precedes the spill);
READONLY records and a VALUE open array are missing; an EXTENDED local
on AMD64_LINUX shows 0 (fp128 value, `double` debug type); up-level
variables and the WITH alias are missing; subranges and sets show as
`unsigned char`; internal names (`__dope_1`, `_te545939d`, `_result`)
show; `m3 vRef` on a REF record gives no fields.

**The 6b.2 inventory and plan (2026-12-06).**  An inventory of the CG
walk in m3front, made on `1b7d8c5b00` with a call graph of the front
end's methods and procedures and checked by hand where it was unsure.
- *Size.*  435 procedures, about 9,900 lines, serve only the per-node CG
  walk: exprs about 3,300, stmts 2,000, values 1,500, builtinOps 1,300,
  misc 820 (610 of them in `CG.m3`, 63 procedures), types 510,
  builtinWord 290, builtinAtomic 195, builtinInfo 23.  builtinTypes has
  none (its `compile` methods are types', 6b.3's), and msir/ only the
  flag logic.  About 1,900 more lines are CG code that the module-level
  CG work (6b.3) also calls (an overestimate: `ArrayExpr.PrepRecurse`,
  shared by `Prep` and `GenLiteral`, brings `AssignStmt.DoEmit` in).
- *The walk still runs.*  `M3CG_DoNothing` returns non-NIL procedure
  sentinels, so `cg_proc # NIL` holds and the CG halves of `GenBody` and
  `Module.EmitBody` run in every mode; only their output is discarded.
  The comment at `Procedure.GenBody` saying the CG path is skipped is
  stale for that mode.  The MSIR walk's warnings are muted wherever
  `cg_proc # NIL` (`Procedure.GenBody` and `GenBodyMSIR`, `Module.EmitBody`), which is
  everywhere, so the warnings users see are the CG walk's (B74, wider).
- *`@M3nomsircg`* is read only in `MSIREmit.LowersM3CG`.
  `CaseStmt.ShouldBeIndexed` is the CG walk's alone: MSIRToM3CG has its
  own, and m3-sys/msir imports no m3front interface.
- *What removal needs first.*  (1) About ten errors and two warnings are
  given only by CG code (CaseStmt's "case label too large", InExpr's
  "set too large", `Formal.PrepArg`'s VAR/READONLY alignment checks,
  `Procedure.Load`'s "builtin operation is not a procedure", the
  `Word.Extract`/`Insert` warnings, ...) and move into `Check`.
  (2) `Type.Compile` also records imported types for the linker, reached
  from about 43 CG-walk call sites, so the linker information is
  compared with the walk off, which 6b.1's rehearsal did not cover.
  (3) Module-level code calls per-node CG methods: `GenInitProc` calls
  `Type.InitValue`, `Variable.ConstInit` calls `GenLiteral` and the
  emitting `CheckUseFailure`, `Formal.EmitDeclaration` (reached by the
  MSIR walk through `Value.Declare`) calls `Formal.Compile`, and
  `Exceptionz.EmitBody` keeps its helpers.  (4) `NewMethodList`'s six
  CG parameters (66 calls) and Marker's, with D29a.
- *Decided (Tony, 2026-12-06).*  The CG code that 6b.3's work also calls
  stays until 6b.3.  The integrated LLVM modes (`BackendLlvmSet`), which
  run only the CG walk, become an error with 6b.2; MSIRToLLVM is their
  route later.
- *Order.*  First, one change turns the walk off: the `cg_proc` branches
  no longer run, the MSIR walk's warnings are unmuted, and the CG-only
  diagnostics are in `Check`; it is checked by comparing warnings and
  linker information over m3core, libm3 and m3tests with and without
  it.  Then the dead code goes directory by directory, mechanically.
  Deleting directory by directory with the walk still running would lose
  its warnings piecemeal while the MSIR walk's are muted.
- *Step 1, the walk off (2026-12-07).*  With MSIR enabled, the CG halves
  of `Procedure.GenBody` and `Module.EmitBody` no longer run (including
  the module body's CG-only `Scope.InitValues` and `External.InitGlobals`),
  and the MSIR walk's warnings are not muted; `@M3nomsircg` still runs the
  CG walk alone, as the reference, until its code goes.  Compared with the
  walk on (AMD64_LINUX): m3core's and libm3's compiler output is the same,
  their linker information (`.m3x`) has the same records once its name and
  stamp numbering is resolved (the order of registration differs), and
  m3tests is 560/560.  So `Type.Compile`'s `note_type` (B3 above) records
  nothing that only the CG walk reached.  m3tests has no test of the
  inventory's CG-only errors, so each was probed with both walks: `Check`
  reports an error first for NEW of a non-reference type, a missing
  argument, a set type too large and a packed VAR actual, identically in
  both; "case label too large" cannot be reached (it needs a label after
  `LAST(INTEGER)`); a non-byte-aligned READONLY actual and `Word.Plus` as
  a procedure value compile in both.  The one loss was the
  `Word.Extract`/`Word.Insert` warning "i+n value out of range", which
  their `Check` now gives, as on master (#1597),
  naming `Long` for `Long.Extract` and `Long.Insert`, which shared the
  generics and said "Word." (m3tests p414).  The integrated LLVM modes stop
  with an error when they compile source (cm3 `M3Backend.Open`).  With all
  of this in, m3tests is 561/561 both through M3C and through MSIRToM3CG
  (879 units lowered, none falling back).
- *Step 2, the deletion (2026-12-07).*  Branch msir-6b2, on
  `e7f1250245`: the drivers (`3bc8c6bdf9`: `GenBody` and `EmitBody` keep
  only their MSIR halves, `@M3nomsircg` goes, and `LowersM3CG` is true in
  any mode but MSIR and LLVM); the builtins (`ebcb47a712`, with
  `NewMethodList`'s CG parameters); the statements (`1df9dfc4d0`); the
  values' CG initialization (`168ee3e482`: `LangInit`, `UserInit`,
  `Scope.InitValues`, `ForceInit`, `initPending` and `cgInitDone`, so
  `DoneAtDeclaration` is `initDone`; `Value.compiled`; `Error`'s muting);
  and the expressions (`7d3b28e772`).  About 13,000 lines leave m3front.
- *Option (b) (Tony, 2026-12-07).*  The CG code that module-level work
  also reached (item (3) above) did not wait for 6b.3; its entries were
  cut instead.  A constructor's `checkUseFailure` only reports whether a
  use is a statically detected runtime error (`ConstInit` keeps the
  compile-time error) and `CheckUseFailureMSIR` emits the fault;
  `ConstInit` no longer generates literals; a typecell's init and link
  procedures come from MSIR's TypeDescs (`GenInitProcMSIR`,
  `GenLinkProcMSIR`), which MSIRToM3CG and MSIRToLLVM emit.  So
  `Expr`'s per-node CG methods, `Value.load` and `Type.initValue` went in
  6b.2, with everything they alone reached, and `Jmpbufs`, which counted
  TRYs for the CG walk's jmp_bufs.  `CG.i3`'s wrappers that nothing calls
  now, and `Variable.Declare`'s CG declarations, stay for 6b.3.
- *Initialization economy.*  The CG walk's `initPending` deferred a
  scalar's default when an explicit initializer overwrote it before any
  use (`ForceInit` stored it if a use came first).  The MSIR walk had
  lost this: `AddLocalMSIR` stored the default of every scalar with
  `InitCost > 0`, then the initializer ran.  It does the same as master
  now (task #40): a local with an initializer, not up-level, gets no
  default store (`DefersDefault`); a read of it before its initializer
  (an earlier initializer in its scope, or its own) stores the language
  default there first (`Variable.ForceInitMSIR`, from `NamedExpr`), and
  the initializer's store ends the deferral.  It removes 382 of 11,759
  stores in m3core's MSIR and 705 of 17,715 in libm3's; m3tests pass
  561/561 on both paths.  A read in a variable's own initializer
  (`VAR f: [2..4] := f`) read 0 on master, outside the type: master's
  `UserInit` cleared `initPending` before compiling the initializer, as
  SRC 3.6 did.  #1605 fixes master by noting at type check a use of a
  variable inside its own initializer (`Variable.NoteUse`,
  `initReadsSelf`) and storing the default before that initializer;
  `UserInitMSIR` does the same (task #43).  Task #43 also defers a
  global's default as master does (`LangInitMSIR` sets
  `msirInitPending`): before it, MSIR stored no default for a global with
  a non-constant initializer, so `VAR a := b;  b: [5..9] := Seven ()`
  read 0 where master reads 5.  A global that a procedure reads is
  up-level and never deferred, so only the module body can force one.
  m3tests p415; 562/562 on both paths.  A traced slot then holds
  garbage until its initializer, as on master; that is safe because the
  stack is scanned conservatively.  Precise stack roots would have to
  revisit it on both paths: a frame-wide root map needs each traced slot
  NIL from entry (and from the GC strategy, not as a front-end store the
  optimizer may delete), while liveness-based maps need nothing.
- *Open arrays of sub-byte elements.*  The scoreboard after #40 and #43
  (2026-12-07, run b110 against master `04e7ddb13d`) differed from b109
  in one probe, B-t01: `NEW (REF ARRAY OF BITS 4 FOR [1..10], 5)`.
  Master's compiler, and the MSIR build before 6b.2, fail the C walk's
  assertion `size MOD Target.Byte = 0` (`CG.m3`) on it; with the C walk
  deleted, the MSIR walk compiled it and left the allocator's zeros in
  the elements, outside their type.  `RefType.GenInitProcMSIR` made no
  initialization procedure for sub-byte elements (its comment held the
  case could not be written), and `OpenArrayType.GenInitMSIR` abandoned
  them.  It now loops over the bytes' worth of elements, as
  `ArrayType.GenInitMSIR` does, and initializes those left over under a
  test of the count (task #44, m3tests p416).  B-t01 prints 1 1 1 1 1
  (run b111); CM3 allows only 1, 2 and 4 bits for such elements.
- *Lines inside statements.*  Two origins the deletion left unread
  (`RepeatStmt.e_origin`, `TryStmt.h_origin`) showed that the MSIR walk
  marked no line where the CG walk had marked one inside a statement.
  Stepping with gdb through a probe of each construct (C, AMD64_LINUX):
  an ELSIF's test had the previous THEN branch's line, so `next` showed
  lines that were not run (21 22 24 26 for master's 21 23 25 26); an
  UNTIL test and a FOR's increment had the body's last line.
  `087fc7f699` marks them, a FINALLY's code, LOCK's release (at its END)
  and an EXCEPT handler's entry, as the CG walk did; `next` then stops
  where master's does, with three more stops: the REPEAT, the CASE (its
  switch) and the LOCK's END (the release).  In both, `next` over a call
  that raises loses control (gdb does not follow the unwinding).
- *Diagnostics the deleted code gave.*  Most were already in `Check` (step
  1).  Two were not.  One was `MethodExpr.GenLiteral`'s "CM3
  restriction: default method must be a compile-time constant" for a
  method value as static data (c108).  `2187ad952d` gives it where MSIR wants a method value
  without a procedure to load it in (`GenLiteralMSIR`, and `CompileMSIR`
  for an array element of a global's initializer, which crashed before),
  with the scanner at the global's or constant's declaration.  Probes of a
  global array, a CONST array, a record and a procedure value as
  initializers match master's errors line for line.  A method value in a
  constructor inside a procedure now compiles (master refused it: the CG
  walk built the constant constructor as static data).  The other was
  `Procedure.Load`'s pair for a builtin used as a value ("builtin
  operation is not a procedure", "this predefined procedure cannot be
  passed or assigned").  `38a12de7da` gives them from
  `ProcExpr.CompileMSIR` and loads NIL in the value's place, as the CG
  walk did.  Inside a procedure the errors match master's; for a global's
  initializer (`VAR p := ABS`, `VAR p := Compiler.ThisLine`) master's
  back end crashed before printing them.
- *Result.*  With the fixes above (`087fc7f699`, `82492a33e3`,
  `2187ad952d`, `38a12de7da`), msir-6b2 is 213 files changed, 620 lines
  added and 13,813 deleted under m3-sys.  m3tests on AMD64_LINUX
  (magpie, 2026-12-07): 561/561 through M3C and 561/561 through
  MSIRToM3CG, 879 units lowered, none falling back.

**The 6b.3 inventory and plan (2026-12-08).**  An inventory of the CG
calls left in m3front after 6b.2, made on `8ad5f3a554` with a scan of
every procedure outside `misc/CG.m3` that names a `CG.i3` procedure or
`M3CG` directly, a call graph of the survivors, and a reading of each.
Nothing is deleted yet; this is for approval.
- *Where the calls go.*  In every mode the front end's M3CG stream is
  `M3CG_DoNothing`: `M3Backend.Open` returns it when `LowersM3CG` holds
  (MSIR → M3CG, the default), and `Builder.Pass0_InitCodeGenerator` in
  the MSIR modes.  MSIRToM3CG and MSIRToLLVM build the unit from its MSIR
  module alone.  So nothing the remaining calls emit reaches a back end;
  what matters is their side effects on the front end's own state (below).
  The unit's load map (`Host.load_map`, on by default) is printed as a
  `CG.Comment` in `Module.Compile`, so it is already lost.
- *Size.*  84 procedures outside `CG.m3` still call it: 2,778 lines, 413
  calls.  91 of `CG.i3`'s 175 procedures have a caller; 84 have none, and
  88 of `CG.m3`'s 252 procedures (956 lines) are reachable only from
  those.  By group (lines are of the whole procedures; in most, only
  the CG part goes):

  | Group | Procedures | Lines | On the MSIR path |
  |---|---|---|---|
  | Already dead | `EqualExpr`'s CG comparison (`CompileTest` … `CompileSolid`, 7), `ArrayType.GenIndex`, `Marker.SetLock`/`PopFrame`, `RunTyme.EmitCheckLoadTracedBlock`/`PassBlockParam` | 506 | nothing calls them; their callers went in 6b.2 |
  | The unit | `M3Front.DoCompile` (`CG.Init`), `Module.Compile`/`CompileInterface` (begin/end unit, `export_unit`, `widechar_size`, the load map), `External.GenLinkInfo` (`import_unit`/`export_unit`), `RunTyme.LookUpNewProc` (`set_runtime_proc`) | 170 | MSIRToM3CG's own begin/end unit, `widechar_size`, `set_runtime_proc` |
  | Global data | `Module.DeclareGlobalData`/`LoadGlobalAddr`, `Variable.Declare`/`ConstInit`, `Constant.Declarer`/`ConstInit`, `M3String`/`M3WString.Init_chars`, `ESet.Declare`/`EmitNames`, `Exceptionz.Declarer`/`LoadSelf` | 423 | the data and constant segments, globals at the front end's offsets (`DeclareGlobalsMSIR`), text literals, RAISES lists, exception descriptors (`EmitExc`) |
  | Types | `Type.GenCells`/`GenCellPtrs`/`LoadInfo`, `RefType` and `ObjectType` typecells and method suites, eleven types' `Compiler` methods (the `declare_*` type information), `Brand.Compile`, `TipeDesc.Emit`, `TipeMap.Emit`, `Tipe.Compile`, `Field`/`Formal.EmitDeclaration` | 588 | TypeDescs (`GenCellsMSIR`, `InitTypecellMSIR`, `GenInitProcMSIR`, `GenLinkProcMSIR`); MSIRToM3CG's `DeclareTypes`/`EmitType` |
  | Revelations, coverage | `Revelation.GenList`/`DeclareRevelation`, `Coverage.GenerateTables` | 176 | full revelations (`AddRevelation`, `EmitRevs`), `GenerateTablesMSIR`; partial revelations: nothing (gap 2) |
  | Procedures | `ProcBody.EmitAll`/`EmitBody` (the RT0.ProcInfo table), `Procedure.ImportProc`/`DeclareResult`/`Declarer`, `GenBody`'s begin/end procedure, `StartCall`/`EmitCall`/`EmitValueCall`, `Scope.Enter`/`Exit` (begin/end block), `TryFinStmt.EmitDecl`, `Marker.EmitScopeTable`/`EmitExceptionTest`/`CaptureResult`, `Exceptionz.DeclareRaiseProc`/`EmitBody` | 596 | `DeclareProc`, the proc-info table, `PushRaisesFrame`; the try-scope table and the `_RAISE` procedures have no counterpart and no reader |
  | Linking, module body | `Module.EmitDecl`/`EmitBody` (their CG halves), `BuildImportLink`, `GenLinkerInfo`, `BinderDeclareParam` | 184 | `EmitModuleInfo`, `EmitImports`, `GenBinder`, `GenLinkProcs` |
  | Not code generation | `CG.GCD` (`Subarray`/`Qualify`/`SubscriptExprAlign`), the `M3CG.RuntimeError` type (`Adr.CompileMSIR`, `MSIRBuilder.CheckCallee`) | 135 | stay; `GCD` leaves `CG.m3` with 6b.4 |

- *Gaps: what the CG half writes that the MSIR path does not.*  Two are
  bugs on msir today, independent of 6b.3:
  1. *An exception's `implicit` flag.*  `Exceptionz.Declarer` stores
     `ORD (t.implicit)` at `M3RT.ED_implicit`; MSIR's descriptor has no
     such field (`EmitExc` writes the uid and name, MSIRToLLVM a 0).
     `RuntimeError.E` is `<*IMPLICIT*>`, and under `ex_frame`
     `RTExFrame` lets an implicit exception through a RAISES frame
     (`ScopeKind.Raises`/`RaisesNone`) and blocks any other the clause
     does not list.  MSIRToM3CG pushes those frames (`PushRaisesFrame`),
     so on an `ex_frame` target a runtime error raised inside a
     procedure whose RAISES clause is enforced is reported as blocked,
     where master lets it reach a handler.
  2. *Partial revelations.*  `GenList (eq := FALSE)` builds
     `RT0.ModuleInfo.partial_rev`, which `RTLinker.VerifyModuleTypes`
     checks at startup (`RTTypeSRC.VerifyPartialRevelation`).  MSIR
     records only full revelations, so a program built on msir never
     makes that check.

  Not gaps, because nothing reads them: `ModuleInfo.try_scopes`
  (`Marker.EmitScopeTable`; RT0 says `RTExStack.Scope`, and nothing in
  m3core reads it); the `<Exc>_RAISE` procedures and the descriptor slot
  after `ED_SIZE` that points at one (only the CG walk's RAISE called
  them).  To check, not assumed: the operations MSIRToM3CG never emits
  (`import_unit`, `export_unit`, `begin_block`, `end_block`,
  `declare_exception`, `declare_method`, `declare_override`,
  `note_procedure_origin`).  M3C ignores them; the integrated x86 and
  gcc back ends may use some for debug information, which the debugging
  audit's comparisons should cover before 6b.3 ends.
- *What removal needs first.*
  (1) *Allocation.*  User globals get their offsets at type check
  (`Module.SetGlobals`, `Variable.AllocGlobalVarSpace`) and MSIR places
  them there; a VAR's fingerprint includes its offset (`AddFPTag`,
  `@offset`).  The CG halves' `Module.Allocate` calls (proc info,
  typecells, brands, method lists, revelations, import records, constant
  images, ...) come at compile time, after `SetGlobals`, and MSIRToM3CG
  lays out its own items after the globals, so dropping them should
  change only the front end's own segment sizes; step 1 confirms it.
  `Constant`'s MSIR half calls `SetGlobals` itself.
  (2) *Version stamps.*  `Value.Declare` notes a stamp when
  `t.declare ()` returns TRUE, and the declare methods (`Variable.Declare`,
  `Procedure.Declarer`, `Constant.Declarer`, `Exceptionz.Declarer`) both
  emit the CG declarations and decide that.  They split into a predicate
  that stays and a CG part that goes; `Value.Declare` keeps the stamp
  and `t.declared`, and `Scope.Enter` keeps calling it.
  (3) *State the MSIR half reads.*  `Variable.ConstInit` sets
  `initDone`, allocates the constant image (`initStatic`,
  `initAllocated`) and gives the compile-time error "Variable's initial
  value contains runtime assignability failure(s)"; those stay.  The
  procedure scheduling (`ProcBody.Schedule`, `EmitAll`, `EmitBody`)
  drives `GenBody`'s MSIR half and `Module.EmitBody`'s, and stays without
  the proc-info table.  `cg_proc` is non-NIL everywhere (DoNothing's
  sentinel) and is read by `ProcBody.EmitAll`, `Module.EmitDecl`/
  `EmitBody`/`GenLinkerInfo`, `Procedure` and `TryFinStmt`; each test
  goes with the CG code it guards, or becomes the MSIR condition it
  stands for.
  (4) *Link notes* (O17 (B)) inside procedures that lose their CG part
  stay where they are: `Type.Compile`'s `note_type`,
  `OpaqueType.Compiler`'s `note_opaque`, `DeclareRevelation`'s
  `note_revelation`, `CompileInterface`'s `note_interface_use` and
  `note_generic_use`, `Module.Compile`'s `note_unit`.
  (5) *Diagnostics.*  The scan finds no other error in the CG parts:
  `Variable.ConstInit`'s stays (3), and `M3Front.DoCompile`'s file-name
  warning is not CG's.  Step 1 probes each group with both walks, as
  6b.2's did.
  (6) *6b.4.*  `CG.i3`'s types (`CG.Var`, `CG.Proc`, `CG.Type`, ...)
  remain as field and parameter types across the front end
  (`cg_type` alone has 271 uses, and MSIR reads it); they become
  `M3CG`'s with 6b.4, when `M3Front` stops taking an `M3CG.T` and
  `CG.m3` goes.
- *Order.*
  0. Gaps 1 and 2, on msir, each with an m3test (gap 1 needs an
     `ex_frame` target: I386_LINUX or AMD64_NT).
  1. The walk off, as 6b.2's step 1: the module-level CG parts stop
     running behind one switch, keeping allocation, stamps, `initDone`,
     link notes and the scheduling.  Verified on magpie: generated C and
     `.m3x` of m3core, libm3 and the std packages unchanged with and
     without it (AMD64_LINUX, and I386_LINUX for `ex_frame`), m3tests
     through M3C and through MSIRToM3CG.
  2. The deletion, by group, each commit building and passing m3tests:
     the already dead (506 lines, then `CG.m3`'s 956), types, values,
     misc, the unit.  About 2,100 lines of module-level procedures lose
     their CG parts.
  3. 6b.4: `CG.m3`'s remaining wrappers, `M3Front` without `M3CG.T`.
- *Decisions.*
  1. Fix gaps 1 and 2 before 6b.3, as msir bugs, each its own commit.
     Recommended: yes.
  2. Delete the already-dead group now, as 6b.2's remainder.
     Recommended: yes, as 6b.3's first commit.
  3. Debug-only declarations (the types' `Compiler` methods,
     `Formal`/`Field.EmitDeclaration`, begin/end block,
     `declare_exception`, `declare_method`): MSIRToM3CG's `DeclareTypes`
     covers what M3C uses.  For the integrated x86 and gcc back ends,
     either MSIRToM3CG emits what they use, or their debug information
     differs.  Recommended: compare first, with the debugging audit's
     method, and emit what they actually use.
     *Corrected in step 1:* these declarations are not debug-only.  21
     of `CG.m3`'s wrappers (`Import_unit`, `Export_unit`, the
     `Declare_*` type, field, formal, method and override declarations,
     `Declare_opaque`, `Reveal_opaque`) also feed `WebInfo`, which writes
     the package's `.M3WEB`, shipped and read by cm3ide's BrowserDB and
     m3browser; and `WebInfo.Declare_method`/`Declare_override` evaluate
     the default procedure (`UserProc.IsProcedureLiteral`), which marks
     it used, so the unit's version stamps and type notes depend on them
     too.  See step 1.
  4. The load map, already lost: drop it, or print one from MSIRToM3CG,
     which now decides the layout.  Recommended: drop; it was a comment
     in the generated code.
  5. `try_scopes` and the `_RAISE` procedures: drop without replacement,
     leaving RT0's field NIL.  Recommended: yes; removing the field from
     RT0 is a runtime change for master, later.
  6. The declare methods: a "needs a version stamp" predicate, or keep
     the methods with empty CG parts.  Recommended: the predicate.
- *Decided (Tony, 2026-12-08).*  All six as recommended: gaps 1 and 2
  first, as msir bugs, each its own commit with an m3test; the
  already-dead group is 6b.3's first deletion commit; for the integrated
  x86 and gcc back ends, compare what they use of the declarations
  MSIRToM3CG never emits, then emit that from MSIRToM3CG; the load map
  goes; `try_scopes` and the `_RAISE` procedures go, RT0's field left
  NIL; the declare methods become a "needs a version stamp" predicate.
- *Step 0, the gaps (2026-12-08).*  Branch msir-6b3.  `554f80367e`: an
  MSIR exception descriptor records `<*IMPLICIT*>`
  (`Exceptionz.IsImplicit`), and MSIRToM3CG and MSIRToLLVM write it at
  `ED_implicit`; m3tests p420.  `29b833000a`: MSIR records partial
  revelations too, MSIRToM3CG fills `MI_part_rev` and MSIRToLLVM emits
  `_M3_part_rev`; m3tests r011, whose partial revelation contradicts the
  full one, stops at startup as on master.  Each test fails on msir
  before its fix and passes after it and with master's compiler.
  - *The `ex_frame` target.*  I386_LINUX with the C back end uses C++ EH
    since #1585, so it is no longer an `ex_frame` target.  The `ex_frame`
    checks use AMD64_LINUX through the gcc back end
    (`M3_BACKEND_MODE = "ExternalAssembly"`, known failures in
    `AMD64_LINUX-msircg-gcc`).  There p420 stops before the fix with
    `Exception "Main.Imp" not in RAISES list`.
  - *On `ex_stack` neither is read.*  No `ex_stack` target checks a RAISES
    clause at run time: master's `Procedure.StartRaises` gives the frame
    no size when there is a stack walker, MSIRToM3CG pushes a RAISES
    frame only under `ex_frame`, MSIRToLLVM pushes none, and `RTExStack`
    has no RAISES handling.  So the descriptor's implicit flag is written
    but not read there, and an exception that escapes a RAISES clause is
    not reported, on master as on msir.
- *Step 1, the walk off (2026-12-08).*  `CG.ModuleWork ()` is FALSE
  unless `@M3cgmodule` is given; the module-level CG parts run only when
  it holds.  Allocation that MSIR reads (`SetGlobals`), version stamps,
  `initDone`, the link notes and the procedure scheduling run either way.
  The first comparison, on the merged tree with the walk off and on
  (AMD64_LINUX, M3C and the gcc back end), found the generated C the
  same as a multiset of lines but in a different order in a few hundred
  files, with padding fields (`L_n`) renumbered, and m3core's `.m3x`
  missing 13 `RTHeap` records.  Two causes, two decisions, and the step
  in two commits:
  - *Revelation order.*  `Revelation`'s iterator walked a checked set in
    hash-bucket order, keyed by `OpaqueType.UID`, an M3ID number.  The
    M3ID table is global to the cm3 run, and the walk's `M3ID.Add` calls
    shift every later number, so with the walk off `DeclareRevelation`
    ran in a different order; that changed `ModuleRetainDbgType`'s
    order and so MSIRToM3CG's type order and its `L_n` numbering.  Bisected
    with an instrumented compiler (the first unit whose revelation order
    differs, then the M3ID numbers).  On master the same order depends on
    the units compiled earlier in the run, so a clean build and an
    incremental one give `.m3x` files with the `R`/`O` records in a
    different order: branch `revelation-decl-order`, for master, with a
    demonstration.  A second, separate cause of build-history-dependent
    link information (state left by earlier units in the run, seen in
    m3tk) is written up as an issue for master.
  - *WebInfo* (the `RTHeap` records).  `WebInfo.Declare_method` and
    `Declare_override` evaluate the default procedure
    (`UserProc.IsProcedureLiteral` → `Expr.ConstValue`), which marks it
    used, so with the walk off `RTHeap`'s default methods got no version
    stamps (`i`) or type notes (`t`).  The 21 wrappers that feed WebInfo
    (decision 3, corrected) also produce the shipped `.M3WEB`.
  - *Decided (Tony, 2026-12-08).*  (a) No separate MSIR declaration
    phase: `Module.EmitDecl`/`EmitBody` without their CG halves already
    are the MSIR path's declaration and body phases (they may take
    `EmitDeclMSIR`/`EmitBodyMSIR`-style names when step 2 deletes the CG
    parts).  (b) Keep `.M3WEB`: the front end feeds WebInfo itself at the
    21 sites, walk on or off.  In step 1 the wrappers skip only their
    `cg.*` call when the walk is off, and the walk-off paths make the
    calls the walk made for WebInfo (`Declare_indirect` for indirect
    variables, constants, exceptions and large results;
    `Declare_formal`; `Import_unit`/`Export_unit`).  In step 2 the types'
    `Compiler` methods keep a declaration part that only feeds WebInfo.
    Done means `.M3WEB` and the `RTHeap` records are byte-identical with
    the walk on and off.  (c) Step 1 in two commits: *1a*, revelations in
    declaration order, with the walk on; *1b*, the walk off,
    byte-identical to 1a.
  - *1a, verified* (magpie, AMD64_LINUX).  Against msir (step 0) on M3C,
    1,630 files of C, `.m3x` and `.mx`: 1,500 identical; 125 only
    reordered (105 C files, 94 of them m3tk's; two `.mx`; 18 `.m3x` with
    the same records); 4 C files reordered with `L_n` renumbered (m3tk,
    sgml); and m3front's own `.m3x` (`Revelation.Set` has a new field).  Through the gcc back
    end, 1,704 files: 1,511 identical; 20 reordered (`.M3WEB`s and an
    `.mx`) and 18 `.m3x` with the same records; 153 `.mc`/`.ic`
    (m3tk, netobj, arithmetic, sgml and a few others) that, printed by
    `m3cgcat`, are the same lines reordered, except `M3CLex`, whose two
    local subrange type ids swap; and m3front's `.m3x` and `.M3WEB`.  m3tests through M3C: 565
    tests, 0 failing, through MSIRToM3CG (`ci-m3cg`) and plain; through
    the gcc back end 565 tests, 1 failing, the known failure, through
    MSIRToM3CG and plain.  The audit scoreboard: 273 probes, 273
    SAME, as on msir.
  - *1b, verified* (magpie, AMD64_LINUX, M3C and the gcc back end).
    The walk off and on (`@M3cgmodule`) give byte-identical C (`.mc`/
    `.ic` for gcc), `.m3x`, `.mx` and `.M3WEB` across the tree (1,688
    files for M3C, 1,704 for gcc, sgml included), and the same 14
    diagnostics.  The front packages (m3core, libm3, set, sysutils,
    m3middle, m3objfile, m3linker, m3back, msir, m3cggen, m3quake,
    m3front, m3cgcat, mklib, cm3), built both ways with the new compiler:
    code, `.m3x` (m3core's 13 `RTHeap` records among them), `.mx` and
    `.M3WEB` byte-identical.  1b's tree with the walk off against 1a's:
    byte-identical except m3front's own `.m3x` and `.M3WEB`, whose
    source differs.  m3tests: 565 tests through M3C, 0 failing, through
    MSIRToM3CG and plain; through the gcc back end 565, 1 failing, the
    known failure, both ways.
- *Step 2, the deletion (2026-12-08).*  Five commits on msir-6b3, each
  building and passing m3tests: the CG code nothing called
  (`073dadce5f`); the types' declarations (`0eca0cc263`); the values'
  (`e94faa381a`); the module's tables (`5f898af4a4`); and the unit
  (`edf465c6e4`).  Together they delete 7,891 lines and add 291.  The
  front end now emits no M3CG at all and `@M3cgmodule` is gone.  `CG`
  keeps only the M3CG types its clients still name (`RuntimeError`,
  `Type`, `Var`, `Label`, `CallingConvention`, …), an opaque `Val`, and
  `GCD`: 87 lines, down from 5,122.
  - *Types.*  The eleven types' `Compiler` methods, `Tipe.Compile`,
    `Field`/`Formal.EmitDeclaration`, `ESet`'s raises lists and
    `Revelation`'s `Reveal_opaque` now call `WebInfo` directly, as
    decision (b) planned.  The 21 `CG` wrappers that fed WebInfo are
    gone.  `WebInfo.Declare_indirect` replaces `CG.Declare_indirect`: it keeps a
    per-unit table, writes the `Q` record the first time, and returns
    the indirect's id.  `ObjectType.Compiler` keeps `GetOffsets (p,
    TRUE)` for the offsets' link notes (`FindMagic`).  The typecells'
    CG halves are deleted, along with `Brand.Compile`, the method-list
    emitters and `FillMethods`.
  - *Values.*  The declare methods of `Variable`, `Constant`,
    `Exceptionz` and `Procedure` keep only what the MSIR path needs from
    declaring a value:
    - the types' link notes (`Type.Compile`);
    - an indirect's type for WebInfo;
    - the global storage (`SetGlobals`) and, for a zeroed global,
      `initDone`;
    - for a procedure, its formals the first time the unit names it.

    `Procedure.NoteName` replaces `CG.NoteProcName`.  Each method still
    returns TRUE when the value's uses need a version stamp.  So decision
    6's "predicate" is a predicate with these recording side effects,
    not a pure one: what declaring a value records has to happen
    somewhere, and these methods are where it happens.  Also deleted:
    the `_RAISE` procedures (decision 5; RT0's field stays NIL), the
    constants' `const_init`, and the variables' CG state.
  - *Tables.*  MSIRToM3CG and MSIRToLLVM build the unit's tables, so the
    front end's CG versions go: the RT0.ProcInfo table, the try-scope
    table, the coverage table, the global type map, the typecell
    pointers, the type-descriptor and exception-list emitters, the
    string initializers, and `GenLinkerInfo`'s CG half.  Also gone: the
    CG halves of `Scope.Enter` (`Scope.Exit` itself goes) and
    `TryFinStmt`'s handler declaration.  `RunTyme` notes a runtime hook
    used with `Procedure.NoteUsedMSIR` (`CGName` goes).
  - *The unit.*  `M3Front.DoCompile` calls
    `Host.env.init_code_generator` where `CG.Init` did, because the
    builder opens the unit's object file and back end there; the M3CG
    stream it returns is unused.  `Module.Compile` loses begin/end unit,
    the widechar size, the segments and the body's declaration.  The
    module body's procedures take MSIR names (decision (a)):
    `EmitDeclMSIR` does nothing (`MSIRBuilder.BeginModuleInit` declares
    it) and `EmitBodyMSIR` compiles it.  An import link is only
    registered with MSIR (`NoteImportLink`).  The load map goes
    (decision 4): `Module.Allocate` loses its tag and id, and
    `-load_map` is accepted and ignored.  `Revelation.Declare` returns
    nothing and `GenList` feeds MSIR only.  External's and the
    interface's unit records go to WebInfo directly.
  - *What stays for later* (Tony, 2026-12-09).
    1. *The declare methods* stay as they are.  `declare ()` returns
       "needs a version stamp" and also records the link notes,
       `WebInfo.Declare_indirect` and `initDone`.  A later change could split
       the BOOLEAN out as a pure `needs_stamp ()`.  The pattern is
       inherited from master's `ValueRep.declare (): BOOLEAN`, and step
       2's comments on each method say what it records.
    2. *`init_code_generator`* stays for now.  `M3Front.DoCompile` calls
       the hook only because the builder opens the unit's object file
       and back end there.  Moving that into the driver is a later
       clean-up.
    3. *Procedure-level vestiges.*  `Marker`'s frames still carry CG
       labels, variables and `e_set`, and its `Push*` procedures take
       them.  Some unused CG-typed fields remain elsewhere.  (Step 3
       removes the `CG.Val` fields, since `Val` has no `M3CG`
       counterpart.)
  - *Verified* (magpie, AMD64_LINUX, M3C and the gcc back end), each
    commit against step 1's walk-off build (1b):
    - The tree's C (`.mc`/`.ic` for gcc), `.m3x`, `.mx` and `.M3WEB`
      are byte-identical except m3front's own `.m3x` and `.M3WEB`.
    - The front packages built with the new compiler are byte-identical
      except m3front's own files.
    - The diagnostics are the same.
    - m3tests: 565 tests through M3C, 0 failing, through MSIRToM3CG
      (`ci-m3cg`: 888 units lowered, none falling back) and plain;
      through the gcc back end 565, 1 failing, the known failure, both
      ways.

    The audit scoreboard on the last commit: 273 probes, 273 SAME.  So removing the
    walk's `M3ID.Add` calls (load-map names, procedure names) changed
    nothing else: since 1a, nothing in the output depends on M3ID
    numbering.
- *Step 3, 6b.4: `CG` goes (2026-12-09).*  One commit, `07769b65a7`
  (78 files, 330 lines added, 408 deleted).  `misc/CG.i3` and `CG.m3`
  are gone.
  - *The types.*  The front end names the M3CG types directly:
    `CG.RuntimeError`, `Type`, `Var`, `Label`, `Proc`,
    `CallingConvention`, `MemoryOrder`, `TypeUID` and `No_label` become
    `M3CG`'s.
  - *GCD* moves to `Expr`, beside `Alignment`, whose companions use it
    (`SubarrayExprAlign`, `QualifyExprAlign`, `SubscriptExprAlign`).
  - *`CG.Val`* had no `M3CG` counterpart, so its five fields go
    (`ArrayExpr`'s level info, `QualifyExpr.temp`); nothing read them.
  - *Comments* that name master's CG procedures (`CG.Check_byte_aligned`,
    `CG.Copy`, ...) keep those names.
  - *The driver.*  It already hands each unit's MSIR module to
    MSIRToM3CG (`M3Backend`, `MSIREmit.LastModule`) or MSIRToLLVM.
    `M3Front` still takes an `M3CG.T` through `init_code_generator`,
    which stays for now (later list, item 2).
  - *Verified* (magpie, AMD64_LINUX, M3C and the gcc back end), against
    step 1's walk-off build, as step 2 was:
    - The tree's generated code, `.m3x`, `.mx` and `.M3WEB` are
      byte-identical except m3front's own `.m3x` and `.M3WEB`.
    - The front packages are byte-identical except m3front's own files.
    - The diagnostics are the same 14.
    - m3tests through M3C: 565 tests, 0 failing, through MSIRToM3CG (888
      units lowered, none falling back) and plain.  Through gcc: 565, 1
      failing (the known failure), both ways.
    - The audit scoreboard: 273 probes, 273 SAME.
- *Decision 3's comparison (2026-12-09; read-only, for review).*  The
  question: what do the integrated x86 back end (`m3back/src/M3x86.m3`)
  and the gcc back end (`m3cc/gcc/gcc/m3cg/parse.c`, which reads the
  `.mc` file `M3CG_BinWr` writes) do with the M3CG operations
  MSIRToM3CG never emits?  Both back ends run through MSIRToM3CG today.
  msir CI's "AMD64_LINUX gcc" and "I386_NT integrated" jobs use them,
  and after D25 so will master's I386_LINUX gcc and I386_NT integrated
  jobs (`i386_linux.yml`, `i386_nt.yml`).  I386_NT's config defaults to
  the integrated back end (`NT.common`, `M3_BACKEND_MODE = "0"`).
  The operations are the M3CG_Ops methods that MSIRToM3CG.m3 never calls,
  less the instructions it lowers some other way.  Class (a) means
  ignored or a no-op; (b) means used for debug information only; (c)
  means needed for correctness.

  | Operation | Master's front end | x86 | gcc | Class |
  |---|---|---|---|---|
  | `import_unit` | `External.GenLinkInfo` | the `-v` log only (M3x86.m3:369) | ignored (parse.c:3773) | (a) |
  | `export_unit` | `Module.m3`:960 | the log only (M3x86.m3:379) | kept, and written by `end_unit` as the unit's `i` stabs record, the interfaces it exports (parse.c:3778, 3765-3767) | gcc (b) |
  | `begin_block`, `end_block` | `Scope.m3`:242, 276 | `end_block` frees the block's locals' slots for reuse (M3x86.m3:1510-1543) | a `BIND_EXPR`; a local declared inside attaches to the block (parse.c:4813-4837, 4410) | x86: frame size only; gcc (b): the lexical scopes of locals |
  | `declare_exception` | `Exceptionz.m3`:362 | the log only (M3x86.m3:649) | "nothing yet" (parse.c:4296) | (a) |
  | `declare_method` | `ObjectType.m3`:569 | the log only (M3x86.m3:619) | a method entry in the object's stabs record (parse.c:4245) | gcc (b) |
  | `note_procedure_origin` | only under `-unfold_nested_procs` (`Procedure.LangInit`, `TryFinStmt`; master's default is inline, `Host.m3`:27); the msir front end has neither call, and its flags are no-ops (D29) | the log only (M3x86.m3:1545) | `fatal_error` (parse.c:4839) | (a); must not be emitted |
  | `comment` | 14 sites | to the log (M3x86.m3:4489) | no-op (parse.c:6144) | (a) |
  | `init_label` | `Marker.m3`:705, the `try_scopes` table | a label's address in data (M3x86.m3:1144) | the same (parse.c:4588) | (a) once `try_scopes` is gone (decision 5); nothing reads it |
  | `declare_constant` | no caller | | | (a) |
  | `set_error_handler` | `CG.Init` (`CG.m3`:185) | its errors' reporter, for M3x86, Codex86 and Stackx86 (M3x86.m3:306); NIL if never set (M3x86.m3:52) | does not apply (a separate process) | (c), for diagnostics only |

  Findings:
  - *Correctness: nothing.*  MSIRToM3CG's objects declare
    `n_methods` = 0 (`EmitObject`), so gcc's object record is complete
    without `declare_method` (it counts methods down,
    parse.c:4222-4255).  M3C ignores all of these (`M3C.m3`:6752-6773,
    4185, 4226; `init_label` asserts FALSE, 6212).
  - *`set_error_handler` (diagnostics).*  Since the driver began
    lowering MSIR, the front end has passed `Error.Msg` to the
    `M3CG_DoNothing` that `M3Backend.Open` returns (M3Backend.m3:121-128),
    not to the back end that MSIRToM3CG drives.  Step 2 removed even
    that call.  So when the x86 back end hits an internal error (`Err`,
    M3x86.m3:4849, e.g. "Illegal size in copy"), it calls a NIL
    procedure instead of printing the message.  The build fails either
    way, but without the message.  This predates 6b.3.  Proposed fix:
    `M3Backend.Open` gives the back end it creates a handler (the
    driver's `Msg.Error` or the like).  One line, before 6b.3 ends.
  - *Debug information, gcc only.*  Three things are missing from the
    stabs that m3gdb reads:
    - method names in object records (`declare_method`);
    - the list of interfaces a module exports (`export_unit`, the `i`
      record);
    - the lexical block scopes of locals (`begin_block`/`end_block`):
      every local is in the procedure's outermost block.

    The x86 back end writes no debug information from any of them.
    Per decision 3, MSIRToM3CG should emit what gcc uses:
    - `export_unit`, from the module's export list;
    - `declare_method`, from the object's methods (`MSIR.DbgObject`,
      the vtable's method names), with `n_methods` to match.

    Block scopes need lexical scopes in MSIR's debug information, which
    it does not record (its scopes are EH scopes).  That belongs with
    the DWARF work (O23), not 6b.3.  Before emitting, check with m3gdb
    what each adds, as the debugging audit did.
- *The front end's reserved slots* (Tony, 2026-12-09; option (b),
  revised under "one ABI per target", see *Goal: one ABI per target*).
  - *The problem.*  The new load map showed gaps in each unit's global
    data that nothing used.  The front end reserved them at
    `SetGlobals`, and MSIRToM3CG and MSIRToLLVM lay out their own items:
    - a typecell's slot (`Type.AddCell`);
    - an exception's descriptor pointer and descriptor (`Exceptionz`);
    - a structured CONST's address slot and value (`Constant`).  The
      owner wrote the address slot and nothing read it.
  - *The change.*  The front end no longer reserves these slots.  The
    CONST and EXCEPT fingerprints drop the offset; VAR keeps its own,
    since importers reach a VAR at that offset (contract item 1).
  - *The cost.*  Version stamps change for every unit that declares an
    exception or a structured constant, so units built by master's CG
    path no longer link with these.

### Known Limitations

All p0/p1/p2 test-suite procedures now compile without abandons.  The
remaining minor gaps are listed below; they do not affect any conformance test
unless otherwise noted.

- **VALUE open-array formals, partial depth coercion** (`actDepth <
  formDepth`): rare; abandons gracefully.
- **NEW(REF record with keyword args)**: abandons when `NUMBER(ce.args^) > 1`.
- **Tracers** (`<*TRACE*>` pragma): CG-only; MSIR silently omits callbacks.
- **Debug symbols:** *(superseded: phases 3 and 4, composite types and objects, are complete, and the debugger strategy is decided; see `MSIR-ROADMAP.md` §3.)*  Phase 2 summary: `DICompileUnit` / `DIFile` /
  `DISubprogram` per proc with `DW_LANG_Modula3`, `DINamespace` per module,
  `name`/`linkageName` split in DISubprogram, nine `DIBasicType` nodes
  (INTEGER…ADDRESS), `DILocalVariable` + `@llvm.dbg.declare` for alloca-backed
  variables of scalar and pointer types.  `lldb frame variable` shows scalar
  locals (INTEGER, BOOLEAN, REAL, CARDINAL, CHAR, pointer-typed refs).
  Untracked: RECORD/ARRAY/SET/proc-value allocas (btIdx = -1; need Phase 3
  composite types), VAR/READONLY aggregate params (no alloca), per-variable
  declaration lines (all use proc line as fallback).
  LLVM 22 constraint: `DILocalVariable` without `type:` crashes the DWARF
  emitter; fixed by the ADDRESS fallback for pointer kinds and skipping
  unrecognised types entirely.  See `MSIR-ROADMAP.md §3` for the phased plan.

### Key Source Files

| File | Role |
|---|---|
| `m3-sys/msir/src/MSIR.i3/.m3` | IR types, values, ops, builders |
| `m3-sys/msir/src/MSIRToLLVM.m3` | Lowers MSIR → LLVM text IR |
| `m3-sys/msir/src/MSIRPrinter.m3` | Prints `.msir` text |
| `m3-sys/msir/src/MSIRVerifier.m3` | Structural checks |
| `m3-sys/m3front/src/msir/MSIRBuilder.m3` | Per-proc builder state; the per-context bindings of `Var` handles (D15); the unit's procedure list and closure-shim table; `ExtractBitField`/`InsertBitField` shared bitfield helpers |
| `m3-sys/m3front/src/msir/MSIREmit.m3` | Module-level gate; writes `.msir` / `.ll` |
| `m3-sys/m3front/src/stmts/TryStmt.m3` | TRY/EXCEPT EH lowering |
| `m3-sys/m3front/src/stmts/TryFinStmt.m3` | TRY/FINALLY EH lowering |
| `m3-sys/m3front/src/stmts/AssignStmt.m3` | Assignment + open→fixed-array copy |
| `m3-sys/m3front/src/stmts/BlockStmt.m3` | Block scope handling |
| `m3-sys/m3front/src/values/Variable.m3` | All MSIR variable registration |
| `m3-sys/m3front/src/values/Procedure.m3` | `GenBody` (top-level and nested bodies), captures, `Begin` |
| `m3-sys/m3front/src/values/Module.m3` | The unit driver; deferred declarations (`DeferDeclaration`, `EmitDeclarations`), module-init MSIR |
| `m3-sys/m3front/src/types/RefType.m3` | `InitTypecellMSIR` |
| `m3-sys/m3front/src/types/ObjectType.m3` | `InitTypecellMSIR`, vtable |
| `m3-sys/m3front/src/types/Type.m3` | `GenCells` — drives both CG and MSIR init |
| `m3-sys/m3front/src/builtinOps/New.m3` | NEW dispatch (Ref/Object/OpenArray) |
| `m3-sys/m3front/src/builtinOps/Subarray.m3` | SUBARRAY lvalue + rvalue |
| `m3-sys/m3front/src/misc/CaptureAnalysis.i3/.m3` | Up-level variable capture walk |
| `m3-sys/m3front/src/exprs/CallExpr.m3` | `MethodList` dispatch for MSIR + Capture |
| `m3-sys/m3front/src/types/UserProc.m3` | Direct / vtable / nested-lambda calls |
| `m3-sys/m3front/src/values/Formal.m3` | `EmitArgMSIR`, open-array arg coercion |
| `m3-sys/m3front/src/exprs/SubscriptExpr.m3` | `LValueMSIR` with try-first rvalue base |
| `m3-sys/msir/test/smoke/Main.m3` | Comprehensive smoke test |
| `m3-sys/msir/test/smoke/llvm_link_test.c` | 181-check C harness |
| `m3-sys/msir/test/smoke/raise_stub.cpp` | C++ runtime stubs: `RTHooks__Raise`, allocation helpers, and import-chain binder stubs (`Main_I3`, `Thread_I3`, `Fmt_I3`, `IO_I3`, `Text_I3`) that satisfy linker without pulling in `libm3core` |
| `m3-sys/msir/test/run-llvm-link-test.sh` | End-to-end driver |

### Declaration Lifecycle

MSIR declarations are co-located with CG declarations, not in separate passes:

| What | When | Where |
|---|---|---|
| Module globals + exception descs | `Module.Compile`, before type compilation | `Module.DeclareGlobalsMSIR` |
| Type cells (Ref + Object) | `Type.GenCells` in `GenLinkerInfo` | `RefType.InitTypecellMSIR` / `ObjectType.InitTypecellMSIR` |
| Proc formals + locals | `MSIRBuilder.BeginProc` | `Variable.BindFormalMSIR` + `Variable.AddLocalMSIR` |
| Variable initializers | CG-path `Scope.InitValues` | `Variable.UserInit` MSIR blocks fire because `BeginProc` is active |
| Nested proc body | `Procedure.EmitBody` after the parent (`ProcBody.EmitAll`), whatever `-inline_nested_procs` says (D29) | `NestedCaptures` → `GenBody` |

### Lambda-Lifting: Nested Procedures

Each captured up-level variable becomes an explicit `ptr` parameter in the
inner proc's LLVM signature (`%__cap_0`, `%__cap_1`, …).  The outer proc's
captured vars are ordinary allocas whose addresses are passed as capture args.
Multi-level nesting works naturally: inner procs see outer capture params as
their own allocas.

Key routines:
- `Stmt.Capture(body, ca)` — pre-pass recording `(Variable.T, written)` pairs
- `MSIRBuilder.BeginProc(…, captures)` — generates capture params; binds their `Var` handles in the new context
- `MSIRBuilder.RegisterProc(p, proc, caps)` — stores capture list
- `MSIRBuilder.EmitNestedCall(…)` — prepends capture addr args at call sites

Read-only scalar captures are passed by value (LLVM alias analysis benefit);
GcRef captures always pass by pointer (conservative GC stack-scan requirement).

### CallExpr MSIR Dispatch

`CallExpr.m3` dispatches MSIR compilation and capture analysis through its
`MethodList` with no per-kind logic inside `CallExpr` itself.

- `CompilerMSIR = PROCEDURE (t: T): MSIR.Value` — MSIR compilation callback
- `CompilerLValueMSIR = PROCEDURE (t: T): MSIR.Value` — lvalue callback (SUBARRAY)
- `Capturer = PROCEDURE (t: T; ca: CaptureAnalysis.T)` — capture-analysis callback
- `CaptureDefault` — set by `NewMethodList`; scans all args as reads
- Per-builtin callbacks wired in each module's `Initialize`

### Conventions

**NIL**: always `ConstNil(TPtr(TVoid()))`.  Call sites coerce to destination
type (`AssignStmt`, `ReturnStmt`, `EqualExpr`).

**VALUE/READONLY scalar formal widening** (`Variable.BindFormalMSIR`): ordinal
formals (BOOLEAN, CARDINAL, INTEGER, subranges, enums) are widened to
`TI(Target.Integer.size)` before spilling into their alloca slots.  Extension
direction is derived from `Type.GetBounds`: non-negative lower bound → `ZExt`;
negative lower bound → `SExt`.  `MSIRBuilder.CoerceToMSIR` cannot be used here
because `MSIRType.Translate(BOOLEAN)` returns `TI1` (signed), which would
`sext i1 1 to i64 = -1`, corrupting `TRUE`.

**Packed integer return widening/narrowing**: when a procedure's declared return
type differs in width from the expression's MSIR type, `ReturnStmt.CompileMSIR`
coerces before the `ret`:
- Narrower expression → wider result: ZExt (if lower bound ≥ 0) or SExt (< 0),
  determined by `Type.GetBounds` on the expression's M3 type.
- Wider expression → narrower result (e.g. `INTEGER` i64 returned into
  `[-1..+1]` i8): INarrow.
Same-width casts are suppressed in `MSIR.BuildZExt/SExt/INarrow`.

**Compact subrange coercion at store sites**: any `MSIR.BuildStore` that writes
a compact subrange value (e.g. i8 from `foo=[0..255]`) into a wider slot (e.g.
i64) must explicitly coerce.  Three sites require this:
- `Variable.UserInit` global init path (lines ~1142–1165): `initVal` from
  `Expr.CompileMSIR(initExpr)` may be narrower than the global slot type; INarrow
  or ZExt to `MSIR.EltType(MSIR.ValueType(addr))` before `BuildStore`.
- `Variable.UserInit` local init path (lines ~1121–1133): same coercion for
  local variables with constant initializers (e.g. `VS4: S4 := 16_FFFFFFFF`
  where S4=[16_FFFFFFFF..16_FFFFFFFF] → i32 slot, literal is i64).
- `ForStmt.CompileMSIR`: the FROM and LIMIT expressions of a FOR loop whose
  bounds are compact subrange variables (e.g. `x, y: [0..255]` stored as i8)
  must be widened (ZExt/SExt) to the loop variable's INTEGER-width (i64) type
  before storing into the loop counter and limit allocas.

**ICmp operand widening in `CompareExpr.CompileMSIR`**: M3 integer comparison
operands must have equal MSIR types.  Compact subrange operands (i8) compared
with INTEGER (i64) — e.g. `i * i <= Big` where `i: [1..100]` — cause
`icmp sle i8 X, i64 100`, which is invalid LLVM IR.  The fix: after compiling
both operands, if `BitWidth(lv) ≠ BitWidth(rv)`, widen the narrower to the
wider's type using `WidenICmpOp` (a module-level helper).  Use ZExt for unsigned
(W8..W64) types, SExt for signed (I1..I64) types.

**MSIRObj / DoNothing guard in `Module.EmitBody`**: the CG path inside
`EmitBody` (specifically `Stmt.Compile(t.block)`) is guarded by
`IF x.cg_proc # NIL`.  When `M3CG_DoNothing` is the active backend,
`Declare_procedure` returns `NIL`; calling CG procedures like `Declare_temp`
on a DoNothing backend also returns NIL, which triggers `<* ASSERT dopeTempVar # NIL *>`
in `Formal.m3`.  The guard avoids the CG path entirely in MSIRObj mode, where
`Stmt.CompileMSIR` handles the body instead.

**ByteArrayFallback / BITS-N-FOR-T packed fields**: any record or array
whose fields or elements are not byte-aligned is represented as `[N x i1]`
(one i1 slot per bit) by `MSIRType.ByteArrayFallback`.  Reads use
`MSIRBuilder.ExtractBitField(base, bitOff, bitWidth, rawFieldType)` — one
or two `i8` loads, shift + mask, then ZExt/SExt to the field's natural M3
type.  Writes use `MSIRBuilder.InsertBitField(base, bitOff, bitWidth, rhs)`
— read-modify-write on one or two bytes.  Both helpers are exported from
`MSIRBuilder` so `QualifyExpr`, `RecordExpr`, and any future subscriber can
call them without circular imports.  The `i1` sentinel distinguishes
ByteArrayFallback from ordinary `[N x i8]` byte arrays used elsewhere
(e.g. `memcpy` destinations).

**GC write barrier (container protocol)**: `QualifyExpr.LValueMSIR` calls
`MSIRBuilder.SetPendingContainer(baseAddr)` before returning the field GEP;
`AssignStmt.CompileMSIR` calls `TakePendingContainer()` and passes it to
`BuildGcStore`.  Globals return NIL container (no barrier needed).

**TEXT literals**: `TextExpr.P` carries `cgOffset`; a single `LiteralTable`
serves both CG and MSIR.  `MSIREmit.EndUnit` bridges data to `MSIR.Module`.

**READONLY TEXT dispatch**: Text literals have no addressable storage.
When a text literal is passed as a READONLY formal (by-reference), `compileLValueMSIR`
in `TextExpr.m3` spills the literal reference into a local alloca and returns that
address.  Previously `compileLValueMSIR` was missing from `TextExpr.P`'s method table,
so the READONLY path fell through to an assertion failure or wrong-type value.

The virtual dispatch path in `UserProc.CompileMSIR` was separately broken: it called
`Expr.CompileMSIR` for all arguments, ignoring READONLY/VAR modes.  Fixed to iterate
formals and call `Formal.EmitArgMSIR(fv, arg)` so that pass-by-reference semantics are
respected.  `TextExpr.i3` now exports `IsTextExpr`, `LiteralCount`, and `LiteralExpr`
to support `MSIREmit.EndUnit` text-literal registration.

**Module globals (var_map/gc_map)**: embedded as trailing fields of
`@Mod_M3_info` (after 104-byte `RT0.ModuleInfo` header).  gc_map TipeMap
encodes `Ref` ops for traced fields; LLVM aliases preserve mangled names.

**Multi-module opaque-supertype types**: When MODULE overwrites INTERFACE's .ll,
two records registered during interface compilation are LOST:

1. **TypeCell** (`type_cells`): the interface's `full_cells` (via `visible_cells` dedup)
   is skipped for the module by `SetGlobals`.  Fix: `Type.GenCellsMSIR()` walks
   `cur.module_types` directly, bypassing `visible_cells`; called from
   `DeclareGlobalsMSIR` for non-interface modules.

2. **Full revelation** (`full_rev`): inherited revelations (l.local=FALSE) are not
   emitted for the module.  Fix: `Revelation.AddInheritedMSIR(s)` iterates `s`
   and calls `MSIRBuilder.AddRevelation` + `ObjectType.InitTypecellMSIR` for each
   inherited full revelation; called from `DeclareGlobalsMSIR`.

When an OBJECT type extends an **opaque supertype** (mBase < 0 — static method base
offset unknown):

3. **UndefinedMethod at runtime**: `GetObjectTypeInfo` returned early, leaving no
   method names in the TypeDesc → no linkProc → vtable slots left as `UndefinedMethod`.
   Fix: collect own methods at LOCAL indices (0..nLocal-1), set `TypeDesc.dynamicMethOff`,
   emit a dynamic linkProc that reads `OTC_methodOffset` at runtime (set by RTLinker
   from parent's methodSize) and stores each own method at `dm[OTC_methodOffset/AP + j]`.

4. **Field init proc wrong offsets**: `GenInitProcMSIR` used a static fallback
   `dataOff = 8` when `fieldOffset < 0`.  Fix: read `OTC_dataOffset` from the TypeCell
   at runtime (gep %tp + 112, load i64) and use it as the base for field stores.

5. **Dynamic vtable dispatch** (method calls via `QualifyExpr.MethodSlotBase < 0`):
   instead of abandoning, load the holder TypeCell, read `OTC_methodOffset` at runtime,
   compute absolute slot, call indirectly via `EmitCallIndirect`.

**Sibling nested-proc calls — transitive captures**: When a nested proc P0_0
calls a sibling proc Dump0, Dump0 may need outer-scope variables (e.g.
P0's `LVisitNo`) that P0_0 does not directly access.  Lambda-lifting requires
these to be threaded through P0_0's capture parameter list.

Three coordinated changes needed (all in `Procedure.m3` / `NamedExpr.m3` /
`UserProc.m3`):

1. **Two-round `PreRegisterNestedCaptures`** — run the capture pre-registration
   pass twice before `Scope.InitValues` (in `GenBody`) and before
   `CompileNestedBodyMSIR` (in `GenBodyMSIR`).  Round 1 builds direct
   captures; round 2 adds transitive sibling captures using round-1 `captureMap`
   data (otherwise Dump0's caps are not yet known when P0_0's round-1 runs).

2. **Skip module globals in `NoteCapture`** (`NamedExpr.NoteCapture` ELSE branch):
   filter out variables with `t.global = TRUE` when propagating a callee's
   captures.  Module globals are always accessible via `LookupVar`/`LookupVarAddr`
   through `globalMap` without lambda-lifting; adding them as value captures
   shadows `globalMap` lookups and breaks `LookupVarAddr` for VAR-param callers.

3. **Also filter globals in `UserProc.Capture`**: the same rule applies when
   explicitly adding sibling captures for nested calls.  (Since D23,
   `Procedure.CaptureCallee`; the variables' bindings are on their handles.)

Rule: **only non-global (`t.global = FALSE`) stack locals of outer proc scopes**
need to be lambda-lifted through sibling call chains.

**Zero-initialization of solid FixedArray/Struct locals**: `MSIR.ConstZero`
returned NIL for `FixedArray`/`Struct` types (ELSE branch).  When
`Variable.UserInit` tried to zero-initialize `VAR x := ARRAY [N] OF T { 0, .. }`,
it called `ConstZero(TFixedArray(...))` → NIL → store silently skipped.
The alloca started with stack garbage.

Fixes:
- `MSIR.ConstZero`: handle `TypeKind.FixedArray` and `Struct` by returning
  `ConstNil(t)` (the emitter outputs `zeroinitializer` for these types).
- `MSIRToLLVM.LLValStr` (`ConstNil` case): emit `"zeroinitializer"` for
  `FixedArray`/`Struct` types; keep `"null"` for pointer/ref types.
- `Variable.AddLocalMSIR`: also emit an explicit zero-store for solid
  arrays/structs when `InitCost=0` (belt-and-suspenders for block-level vars).

This fixed p140/P26 where `VAR x := ARRAY [0..10] OF BOOLEAN { FALSE, .. }`
left x[3..10] as uninitialized stack garbage.  The root cause was found via
lldb watchpoints: the watchpoint on x[9] fired during C++ exception-runtime
stack unwinding (which wrote registers to the stack), leaving a non-zero
value that survived into the next procedure's stack frame.  The EH control
flow was always correct — the bug was purely in array zero-initialization.

**EXCEPT ELSE + RETURN/EXIT interception**: In CM3 semantics, `EXCEPT ELSE`
catches all exits from the TRY body including RETURN (the C backend stores a
`Return_exception` sentinel in `info.exception`; EXCEPT ELSE detects and swallows
it).  MSIR has no sentinel mechanism: RETURN inside `TRY ... EXCEPT ELSE` would
compile to a direct `ret`, bypassing the handler.

Fix (in `TryStmt.CompileMSIR` when `p.hasElse AND p.handles = NIL`):
1. Allocate `innerSelector` (i32) and `innerRetSlot` (procResultType if non-void).
2. `PushFinallyCleanup(elseDispatch, innerSelector, innerRetSlot)` BEFORE body —
   intercepts RETURN/EXIT exactly as TryFinStmt intercepts them for FINALLY.
3. `PushTryContext(lpad)` for exceptions.
4. The lpad saves the activation ptr, sets `innerSelector = Sel_Exc`, calls
   `__cxa_begin_catch` (owns the exception), then branches to `elseDispatch`.
5. `elseDispatch` compiles the ELSE body, then checks `innerSelector`:
   - `Sel_Exc`: `__cxa_end_catch` (releases owned exception), br merge.
   - Anything else (Sel_Return, Sel_Exit, Sel_Normal): br merge (suppressed).
6. `merge`: execution continues — the ENCLOSING FINALLY's `selector` / `retSlot`
   are untouched, so a pending RETURN 1 from the outer FINALLY still fires.

**LOCK exception re-raise**: The LOCK cleanup must use
`invoke RTHooks__ResumeRaise(actPtr) unwind enclosing` — NOT the LLVM `resume`
instruction — to re-propagate the caught exception to the enclosing handler.

LLVM's `resume` propagates the exception only when executed within an
instruction's exception-table scope (i.e., reachable via an `invoke`'s `unwind`
edge).  Blocks that are reachable only via normal control flow (e.g., a block
following `dispatch.cont.X`) are NOT in any handler's scope: `resume` there
propagates to the function's CALLER instead of the enclosing TRY.

Pattern (mirrors `TryFinStmt.CompileMSIR`):
1. Use `isCleanup := FALSE` (catch-all lpad, not cleanup).
2. Extract actPtr via `__cxa_get_exception_ptr` (do NOT call `__cxa_begin_catch`).
3. In resumeBlk: `invoke RTHooks__ResumeRaise(actPtr) to rcont unwind enclosing`
   where `enclosing = CurrentUnwindBlock()` captured AFTER `PopTryContext()`.
4. If `enclosing = NIL` (no outer try): plain call + unreachable.

**Open←Open bulk copy for multi-depth open arrays**: `AssignStmt.CompileMSIR`
computes `totalElts * EltPack(rhs) / 8` bytes to memcpy.  When the rhs M3 type
has more open dimensions than the MSIR rank (e.g. `ARRAY OF ARRAY OF T`, rank-1
in MSIR but depth-2 in M3), the extra dimensions are absent from the MSIR dope
value.  Load them directly from the raw rhs dope pointer (available via
`Expr.LValueMSIR(rhs)`) at byte offset `apB + k * ipB` for dimension index `k`.
Also use `EltPack(TypeOf(rhs))` (not `lhs`) — the rhs element pack correctly
accounts for any fixed inner dims in the rhs type (e.g. `ARRAY OF ARRAY[0..9] OF T`
has `EltPack = sizeof(T)*10`), while the lhs pack may use a different element structure.

**Aggregate exception arguments**: for exceptions with `ArgByReference = TRUE`
(argument larger than a pointer or a structured type), the argument must be
heap-allocated before calling `RTHooks__Raise`.  A stack alloca becomes a
dangling pointer after C++ exception unwinding destroys the raise frame.
In `RaiseStmt.CompileMSIR`: allocate via `RTHooks__NewTracedRef(typeCell)`,
memcpy the arg, pass the heap pointer.  `typeCell` = `TypeDescValueForRef`
of `REF argType` (= `t.refTipe` in the CG backend's `Exceptionz.DeclareRaiseProc`).

### Cosmetic Issues

- **Unreachable merge blocks**: when all IF branches end with `ret`, the
  `if.merge` block has no predecessors.  Harmless (LLVM DCE removes it).
- **Repeated block label names**: ELSIF chains reuse `if.then`/`if.next`
  hints.  Fix: add counter suffix in `NewBlock`.
