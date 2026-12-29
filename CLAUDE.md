# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What This Repo Is

This is the source tree for [Critical Mass Modula-3](https://github.com/modula3/cm3), a self-hosting Modula-3 compiler and standard library collection. The compiler (`cm3`) is written in Modula-3. Building from source requires a working `cm3` binary (bootstrapped from a release tarball).

---

## Build System: `concierge.py`

`scripts/concierge.py` is the main build tool. All commands are run from the repo root.

```sh
# Upgrade compiler (rebuild m3core → ... → cm3 in correct order)
scripts/concierge.py upgrade

# Upgrade compiler + all libraries
scripts/concierge.py full-upgrade

# Build a specific set of packages
scripts/concierge.py buildship m3core libm3

# Build full distribution tarball
scripts/concierge.py make-dist --target ARM64_DARWIN

# Prepare a bootstrap (C sources for cold-start)
scripts/concierge.py make-bootstrap
```

The legacy shell scripts in `scripts/` (e.g., `do-cm3-front.sh`) wrap `cm3` directly:

```sh
# Build and install the compiler frontend packages
./scripts/do-cm3-front.sh buildglobal

# Package actions: build | buildglobal | buildlocal | buildship | clean | realclean | ship
```

**`cm3 -ship` does NOT overwrite the running `cm3` binary.** After any rebuild of `m3-sys/cm3`, manually copy the binary:

```sh
cp m3-sys/cm3/ARM64_DARWIN/cm3 ~/cm3/bin/cm3
# (substitute your target name for ARM64_DARWIN)
```

---

## Running the Test Suite

```sh
cd m3-sys/m3tests
cm3 -DHTML
```

Results are written to `m3tests-results.xml` (JUnit format).

## Building a Standalone Test Program

Create a directory with your `Main.m3` and an `m3makefile`:

```quake
import("libm3")
implementation("Main")
program("test")
```

Then build and run:

```sh
cd /tmp/mytest
cm3 -build
./ARM64_DARWIN/test   # substitute your target name
```

Key `m3makefile` directives:
- `implementation("Foo")` — declares `Foo.m3` as a module implementation
- `interface("Foo")` — declares `Foo.i3` as an interface
- `import("libm3")` — imports a shipped library package
- `program("name")` — links an executable (note: lowercase; `Program()` has a different signature)

`cm3 -ship` is not needed for standalone test programs — just run the binary directly from the build directory.

---

## Platform Configs (Quake)

Each target has a config file at `m3-sys/cminstall/src/config/<TARGET>`. These are Quake scripts. Key variables:

| Variable | Purpose |
|---|---|
| `M3_BACKEND_MODE` | `"C"` = C code generator, `"MSIRObj"`/`"MSIRAsm"` = LLVM through MSIR (`MSIRObj` is ARM64_DARWIN's default on msir), `"3"` = native x86 assembler |
| `M3_USE_STACK_WALKER` | `TRUE` = use C++ EH (`ex_stack`); unset = use setjmp (`ex_frame`), or `ex_seh` if `M3_EX_SEH` is set |
| `M3_PARALLEL_BACK` | Parallel C compilations (set to `1` under Rosetta to avoid deadlock) |
| `SYSTEM_LIBS{"UNWIND"}` | Link flags for libunwind (empty `[]` on Darwin; needed on Linux) |

**Order matters**: in the ARM64_DARWIN, AMD64_DARWIN and AMD64_LINUX configs, `M3_BACKEND_MODE` and `M3_USE_STACK_WALKER` must be set **before** any `include(...)` calls so guards in included files fire correctly. (I386_LINUX and I386_NT set `M3_USE_STACK_WALKER` after their includes, which give them the back-end mode.) On `AMD64_DARWIN`, `M3_PARALLEL_BACK = 1` must come **after** includes because `AMD64.common` resets it.

---

## Exception Handling: `ex_frame`, `ex_stack` and `ex_seh`

CM3 has three EH implementations, selected by the platform config (`M3_USE_STACK_WALKER`, `M3_EX_SEH`) together with the back end:

- **`ex_frame`** (the default): setjmp/longjmp. Every `TRY` pushes a frame with a `jmp_buf`. Portable, but each protected region costs something on entry. Runtime: `m3-libs/m3core/src/runtime/ex_frame/RTExFrame.m3`.
- **`ex_stack`**: C++ zero-cost EH. Nothing is pushed on entry. M3C emits `try { … } catch (_M3Exc& _m3exc) { … }` around protected regions, and the generated file is compiled as C++ (it is named `.cpp`), so the C++ compiler emits the unwind tables. `RAISE` calls `RTStack__ThrowM3Exc`, which does `throw _M3Exc{act}`; the C++ runtime (libc++abi/libstdc++ with the system unwinder) finds the landing pad. An exception nobody catches reaches `std::terminate`, where m3core's terminate handler reports it through `RTException.ReportUnhandled`. Runtime: `m3-libs/m3core/src/runtime/ex_stack/`.
- **`ex_seh`**: Windows structured exception handling in C, on AMD64_NT and ARM64_NT when `M3_EX_SEH` is set (`-D` or environment), in place of `ex_stack`. MSIRToC writes every unit, with `__try`/`__except`/`__finally` and no C++. Runtime: `m3-libs/m3core/src/runtime/ex_seh/`.

Which configs ask for `ex_stack` (`M3_USE_STACK_WALKER = TRUE`): ARM64_DARWIN, AMD64_DARWIN, ARM64_LINUX, ARM64_NT; AMD64_LINUX with the C or MSIR back ends; S390X_LINUX with the MSIR back ends; AMD64_NT, NT386 and I386_LINUX with the C back end when the compiler has the `cpp_source` builtin.

`-DM3_EX_FRAME`, or `M3_EX_FRAME` set non-empty in the environment (which nested `cm3` runs, concierge and m3tests, also see), makes the ARM64_DARWIN, AMD64_DARWIN, AMD64_LINUX, ARM64_LINUX, I386_LINUX and I386_NT configs `ex_frame` in C mode, for testing MSIRToC's exception handling (MSIR-design O24 step 4; msir CI's `msirc-exframe` job, on AMD64_LINUX and I386_LINUX). It is an error in the LLVM modes.

cm3 decides the model once (`SetupEHModel` in `m3-sys/cm3/src/Builder.m3`) and passes it to quake as `M3_EH_MODEL`; `m3-libs/m3core/src/runtime/m3makefile` then builds `ex_stack/`, `ex_seh/` or `ex_frame/`. Asking for `ex_stack` is an error unless the back end is C or MSIR's LLVM lowering (MSIRObj, MSIRAsm). The native x86 assembler back end does not implement `Start_try`/`End_try`/`Landing_pad`, so it is always `ex_frame`.

`HAS_STACK_WALKER` in the same m3makefile selects the stack walker used for stack dumps (`RTStack`), not the EH model: `walker/` on Windows and Cygwin, and, under `ex_stack`, on AMD64_LINUX, AMD64_DARWIN and ARM64_DARWIN, where it uses libunwind; `unwind_walker/` (`_Unwind_Backtrace`) on other POSIX builds; `no_walker/` stubs elsewhere. On Darwin, libunwind is part of `libSystem.B.dylib` (no extra link flags); AMD64_LINUX links libunwind under `ex_stack` (`SYSTEM_LIBS{"UNWIND"}`), so `libunwind-dev` must be installed.

Direction (MSIR-design.md, A4 as amended 2026-12-09, and O24): the EH model belongs to the target, and every back end on a target uses the same one. On an `ex_stack` target M3C keeps C++ EH until that target moves to `ex_frame`; its known deviation from the language definition there is #1637 (FINALLY and LOCK clauses are treated as handlers).

---

## `EXTENDED` Float Type

`EXTENDED` is `double` (64-bit) on every target except `AMD64_LINUX`, where it is `_Float128` (128-bit). Apple clang does not support `_Float128`.

The target config chooses it with `EXTENDED_FORMAT`: `"binary64"` by default (`cm3cfg.common`), `"binary128"` in `AMD64_LINUX`. These follow it:
- `m3-sys/m3middle/src/Target.m3`: `Target.Extended`, set by `SetExtended` (called from `m3-sys/cm3/src/Builder.m3`)
- `m3-sys/m3middle/src/CTarget.m3`: `ExtendedTypedef`, the typedef in generated C
- `m3-libs/m3core/src/float/IEEE/m3makefile` and `IEEE-le/m3makefile`: `ext128/` for `"binary128"`, else `ext64/`

---

## Key Source Files

| File | Role |
|---|---|
| `m3-sys/m3back/src/M3C.m3` | C code generator backend — generates `.cpp` files from M3CG. Controls `noreturn` and `ex_stack` try/catch emission |
| `m3-sys/m3middle/src/CTarget.m3` | C declarations the C back ends share: the `EXTENDED` typedef, the `_M3Exc` struct, name mangling |
| `m3-sys/m3front/src/stmts/TryStmt.m3` | Compiles `TRY/EXCEPT` to an MSIR `Except` scope; the lowerings turn it into the target's EH model |
| `m3-sys/m3front/src/stmts/TryFinStmt.m3` | Compiles `TRY/FINALLY` to MSIR `Finally` and `FinallyCode` scopes, lowered the same way |
| `m3-libs/m3core/src/runtime/ex_stack/RTExStack.m3` | `ex_stack` raise/resume; activation record must be heap-allocated before throw |
| `m3-libs/m3core/src/runtime/ex_stack/RTExStackImpl.h` | `RTStack__ThrowM3Exc` (`throw _M3Exc{act}`) and the `std::terminate` handler that reports unhandled exceptions |
| `m3-libs/m3core/src/runtime/ex_frame/RTExFrame.m3` | `ex_frame` raise/resume over the per-thread handler-frame list, including the RAISES check |
| `m3-libs/m3core/src/runtime/walker/RTStackC.c` | libunwind stack walker for stack dumps (`unwind_walker/` and `no_walker/` elsewhere) |
| `m3-sys/cminstall/src/config/ARM64_DARWIN` | Platform config for Apple Silicon |
| `m3-sys/cminstall/src/config/AMD64_DARWIN` | Platform config for x86_64 macOS |
| `scripts/version` | Canonical version string (`CM3VERSION`) |
| `scripts/pkginfo.txt` | Topological package order used by concierge |

---

## Bootstrap Tarballs

Bootstrap tarballs (`cm3-boot-<TARGET>-<VERSION>.tar.xz`) contain **pre-compiled `.cpp` or `.c` files** generated from Modula-3 source by a prior compiler (`.cpp` from M3C, `.c` from MSIRToC). The cmake build in `bootstrap/` compiles these files directly — it does **not** regenerate them from `.m3` sources.

The proper workflow to regenerate a bootstrap:
1. Extract old bootstrap, build it with cmake to get a compiler binary.
2. Use that binary with the fixed source tree to compile the packages.
3. Use `scripts/concierge.py make-bootstrap` to emit the new pre-compiled files.
4. Package and ship as a new bootstrap tarball.

If the bootstrap's C or C++ files contain bugs, patching the `.m3` source alone does not fix CI — the bootstrap tarball itself must be regenerated and re-uploaded.

Moving a target from `ex_frame` to `ex_stack` needs no special bootstrap: set `M3_USE_STACK_WALKER = TRUE` in its config and run `scripts/concierge.py full-upgrade`, which builds the compiler twice and rebuilds every library. The back end must be C or MSIR's LLVM lowering, and programs must link with the C++ compiler (`SYSTEM_CXXXC` in `ARM64_LINUX`).

---

## MSIR Development Notes

The `m3-sys/msir` package and `m3-sys/m3front/src/msir/` form the typed-SSA
mid-level IR that the front end emits and the back ends lower (MSIRToLLVM,
MSIRToC and MSIRToM3CG).  See `MSIR-design.md` for architecture decisions,
implementation status, key source files, and known limitations.

### EH Model Requirement

MSIR's LLVM lowering uses the C++ EH personality (`invoke`/`landingpad`/`resume`
with `@__gxx_personality_v0`) exclusively.  It maps to `ex_stack` and cannot
be used with `ex_frame`.  MSIRToC is the reverse: it lowers `ex_frame` and
`ex_seh`, not `ex_stack`.  MSIRToM3CG lowers `ex_stack` and `ex_frame`.
The goal (MSIR-design.md O22, decided 2026-12-04) is no dependence on C's or
C++'s runtimes, only on the OS and the language-neutral unwinder
(`_Unwind_*`, libunwind's `unw_*`, SEH), with a Modula-3 personality.  Don't
add new uses of the C++ runtime or of wrappers such as glibc's `backtrace()`
to m3core or the LLVM path.

### Dumping MSIR

```sh
cm3 '@M3m3front-msir' -build
```

Every mode except the old LLVM back ends goes through MSIR
(`MSIREmit.IsEnabled`).  MSIRObj and MSIRAsm lower it with MSIRToLLVM; the
others with MSIRToM3CG or, in C mode with `M3_MSIRC` or `@M3msirc`, with
MSIRToC.  The flag only adds a dump, `<Module>.msir` in the build directory
for every module compiled.  MSIRObj mode writes that dump anyway, and the
module's LLVM IR as `<Module>.mb`, kept with `-keep`.

### Build Order After Editing MSIR or m3front

```sh
# From the repo root, with ~/cm3/bin on PATH
cd m3-sys/msir    && cm3 -build && cm3 -ship
cd m3-sys/m3front && cm3 -build && cm3 -ship
cd m3-sys/cm3     && cm3 -build
cp m3-sys/cm3/ARM64_DARWIN/cm3 ~/cm3/bin/cm3   # substitute your target
codesign -s - ~/cm3/bin/cm3                     # required on macOS
```

The `cm3` driver links m3front statically; reinstall and re-sign the binary
before the new MSIR code takes effect in compilations.  macOS kills unsigned
binaries with SIGKILL (exit 137) in restricted shell environments.

### End-to-End LLVM Link Test

```sh
# Needs LLVM's llc, and its clang or another C and C++ compiler.  Set
# LLVM_PREFIX if LLVM is not Homebrew's.
bash m3-sys/msir/test/run-llvm-link-test.sh
```

Builds `Main.m3` through MSIRObj (a config chosen with `M3CONFIG`) with
`@M3m3front-msir-standalone`, so that the LLVM IR carries its own type-link
constructor instead of relying on the runtime, then links it with a C harness
and runs its checks, all of which should pass.

---

## Darwin-Specific Notes

- `m3cc` (GCC backend) does not support ARM64_DARWIN: its build stops with "GNU platform is not known", which is harmless. `concierge.py` builds `m3cc` only with `--backend gcc`.
- Cross-compiling from AMD64 to ARM64 requires `export BUILDARGS="-DTARGET=ARM64_DARWIN"` because `uname` under Rosetta returns `x86_64`.
- Once a native ARM64 binary is installed, no `BUILDARGS` override is needed.
- `M3_PARALLEL_BACK = 1` is set in both Darwin configs to prevent `pthread_create` deadlocks under Rosetta 2.
- Cross-build from ARM64 to AMD64: set `export BUILDARGS="-DTARGET=AMD64_DARWIN"` and `export PATH=$HOME/cm3/bin:$PATH` (native ARM64 cm3). The installed `~/cm3-AMD64_DARWIN/bin/cm3.cfg` must set `TARGET = "AMD64_DARWIN"` **unconditionally** (no `if not defined` guard).
