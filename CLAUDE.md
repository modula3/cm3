# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What This Repo Is

This is the source tree for [Critical Mass Modula-3](https://github.com/modula3/cm3), a self-hosting Modula-3 compiler and standard library collection. The compiler (`cm3`) is written in Modula-3. Building from source requires a working `cm3` binary (bootstrapped from a release tarball).

---

## Repository Layout

The tree is divided into package collections:

- **`m3-sys/`** — compiler core: `m3front` (parser/front-end), `m3back` (C code generator), `m3middle` (IR), `m3linker`, `m3quake` (build language), `cm3` (compiler driver), `cminstall` (platform configs)
- **`m3-libs/m3core`** — runtime library (threads, GC, exceptions, float types)
- **`m3-libs/libm3`** — standard library
- **`bootstrap/`** — cmake-based bootstrap tree (pre-compiled `.cpp` files for cold-start builds)
- **`scripts/`** — build orchestration; `concierge.py` is the primary build tool
- **`m3-sys/m3tests/`** — compiler validation test suite

Each package has a `src/m3makefile` written in Quake (cm3's build language). Packages are topologically ordered in `scripts/pkginfo.txt`.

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
| `M3_BACKEND_MODE` | `"C"` = C code generator, `"3"` = native x86 assembler |
| `M3_USE_STACK_WALKER` | `TRUE` = use C++ EH (`ex_stack`); unset = use setjmp (`ex_frame`) |
| `M3_PARALLEL_BACK` | Parallel C compilations (set to `1` under Rosetta to avoid deadlock) |
| `SYSTEM_LIBS{"UNWIND"}` | Link flags for libunwind (empty `[]` on Darwin; needed on Linux) |

**Order matters**: `M3_BACKEND_MODE` and `M3_USE_STACK_WALKER` must be set **before** any `include(...)` calls so guards in included files fire correctly. On `AMD64_DARWIN`, `M3_PARALLEL_BACK = 1` must come **after** includes because `AMD64.common` resets it.

---

## Exception Handling: `ex_frame` vs `ex_stack`

CM3 has two EH implementations, selected by the platform config's `M3_USE_STACK_WALKER` together with the back end:

- **`ex_frame`** (the default): setjmp/longjmp. Every `TRY` pushes a frame with a `jmp_buf`. Portable, but each protected region costs something on entry. Runtime: `m3-libs/m3core/src/runtime/ex_frame/RTExFrame.m3`.
- **`ex_stack`**: C++ zero-cost EH. Nothing is pushed on entry. M3C emits `try { … } catch (_M3Exc& _m3exc) { … }` around protected regions, and the generated file is compiled as C++ (it is named `.cpp`), so the C++ compiler emits the unwind tables. `RAISE` calls `RTStack__ThrowM3Exc`, which does `throw _M3Exc{act}`; the C++ runtime (libc++abi/libstdc++ with the system unwinder) finds the landing pad. An exception nobody catches reaches `std::terminate`, where m3core's terminate handler reports it through `RTException.ReportUnhandled`. Runtime: `m3-libs/m3core/src/runtime/ex_stack/`.

Which configs ask for `ex_stack` (`M3_USE_STACK_WALKER = TRUE`): ARM64_DARWIN, AMD64_DARWIN, ARM64_NT; AMD64_LINUX with the C or MSIR back ends; AMD64_NT, NT386 and I386_LINUX with the C back end when the compiler has the `cpp_source` builtin. The setting must come **before** the `include(...)` calls.

`-DM3_EX_FRAME`, or `M3_EX_FRAME` set non-empty in the environment (which nested `cm3` runs, concierge and m3tests, also see), makes the ARM64_DARWIN, AMD64_DARWIN, AMD64_LINUX, I386_LINUX and I386_NT configs `ex_frame` in C mode, for testing MSIRToC's exception handling (MSIR-design O24 step 4; msir CI's `msirc-exframe` job, on AMD64_LINUX and I386_LINUX). It is an error in the LLVM modes.

m3core then picks its runtime in `m3-libs/m3core/src/runtime/m3makefile`: `M3CORE_EX_STACK` is TRUE when the config asks for it and the back end is C or MSIR's LLVM lowering (MSIRObj, MSIRAsm), and then `ex_stack/` is built; otherwise `ex_frame/` (master retired `ex_stack_llvm/` in #1682). The native x86 assembler back end does not implement `Start_try`/`End_try`/`Landing_pad`, so it is always `ex_frame`.

`HAS_STACK_WALKER` in the same m3makefile no longer selects the EH model. It selects the stack walker used for stack dumps (`RTStack`): `walker/RTStackC.c` (libunwind) on AMD64_LINUX, AMD64_DARWIN and ARM64_DARWIN under `ex_stack`; `unwind_walker/` (`_Unwind_Backtrace`) on other POSIX targets; `no_walker/` stubs elsewhere. On Darwin, libunwind is part of `libSystem.B.dylib` (no extra link flags); AMD64_LINUX links libunwind (`HAS_LIBUNWIND`), so `libunwind-dev` must be installed.

Direction (MSIR-design.md, A4, adopted 2026-12-08): M3C is meant to return to `ex_frame` everywhere, and zero-cost EH to come from MSIR's LLVM lowering. M3C on `ex_stack` is transitional; its known deviation from the language definition is #1637 (FINALLY and LOCK clauses are treated as handlers).

---

## `EXTENDED` Float Type

`EXTENDED` maps to `double` (64-bit) on Darwin (ARM64 and x86_64) and Windows. It maps to `_Float128` (128-bit) only on `AMD64_LINUX`. Apple clang does not support `_Float128`.

This is implemented in:
- `m3-sys/m3back/src/M3C.m3`: C preamble uses `typedef double EXTENDED` for `__aarch64__` and `(defined(__x86_64__) && defined(__APPLE__))`
- `m3-sys/m3middle/src/Target.m3`: `Target.Extended.size` set to 64 bits for ARM64 and `AMD64_DARWIN`
- `m3-libs/m3core/src/float/IEEE/m3makefile` and `IEEE-le/m3makefile`: selects `ext64/` for all targets except `AMD64_LINUX`

---

## Key Source Files

| File | Role |
|---|---|
| `m3-sys/m3back/src/M3C.m3` | C code generator backend — generates `.cpp` files from M3 IR. Controls `noreturn`, `ex_stack` try/catch emission, `EXTENDED` typedef, `_M3Exc` struct |
| `m3-sys/m3front/src/stmts/TryStmt.m3` | Compiles `TRY/EXCEPT`; selects `Compile1` (ex_stack) or `Compile2` (ex_frame) based on `Target.Has_stack_walker` |
| `m3-sys/m3front/src/stmts/TryFinStmt.m3` | Compiles `TRY/FINALLY`; `End_try` placement is critical (must be before the FINALLY body label) |
| `m3-libs/m3core/src/runtime/ex_stack/RTExStack.m3` | `ex_stack` raise/resume; activation record must be heap-allocated before throw |
| `m3-libs/m3core/src/runtime/ex_stack/RTExStackImpl.h` | `RTStack__ThrowM3Exc` (`throw _M3Exc{act}`) and the `std::terminate` handler that reports unhandled exceptions |
| `m3-libs/m3core/src/runtime/ex_frame/RTExFrame.m3` | `ex_frame` raise/resume over the per-thread handler-frame list, including the RAISES check |
| `m3-libs/m3core/src/runtime/walker/RTStackC.c` | libunwind stack walker for stack dumps (`unwind_walker/` and `no_walker/` elsewhere) |
| `m3-sys/cminstall/src/config/ARM64_DARWIN` | Platform config for Apple Silicon |
| `m3-sys/cminstall/src/config/AMD64_DARWIN` | Platform config for x86_64 macOS |
| `scripts/version` | Canonical version string (e.g., `CM3VERSION d5.12.1`) |
| `scripts/pkginfo.txt` | Topological package order used by concierge |

---

## Bootstrap Tarballs

Bootstrap tarballs (`cm3-boot-<TARGET>-<VERSION>.tar.xz`) contain **pre-compiled `.cpp` files** generated from Modula-3 source by a prior compiler. The cmake build in `bootstrap/` compiles these `.cpp` files directly — it does **not** regenerate them from `.m3` sources.

The proper workflow to regenerate a bootstrap:
1. Extract old bootstrap, build it with cmake to get a compiler binary.
2. Use that binary with the fixed source tree to compile the packages.
3. Use `scripts/concierge.py make-bootstrap` to emit the new pre-compiled `.cpp` files.
4. Package and ship as a new bootstrap tarball.

If the bootstrap `.cpp` files contain bugs, patching the `.m3` source alone does not fix CI — the bootstrap tarball itself must be regenerated and re-uploaded.

---

## Two-Phase Bootstrap: Transitioning to `ex_stack`

Enabling `ex_stack` on a target that previously used `ex_frame` requires two build phases because an old compiler binary (with old m3back statically linked) cannot compile `RTExStack.m3`.

### Phase 1 — Build fixed compiler, still using `ex_frame`

1. **Comment out** `M3_USE_STACK_WALKER = TRUE` in the platform config.
2. Using the existing (old) `cm3`, rebuild in dependency order:
   ```sh
   cd m3-libs/m3core   && cm3 -clean && cm3 -build && cm3 -ship
   cd m3-libs/libm3    && cm3 -clean && cm3 -build && cm3 -ship
   cd m3-sys/m3middle  && cm3 -clean && cm3 -build && cm3 -ship
   cd m3-sys/m3linker  && cm3 -clean && cm3 -build && cm3 -ship
   cd m3-sys/m3front   && cm3 -clean && cm3 -build && cm3 -ship
   cd m3-sys/m3quake   && cm3 -clean && cm3 -build && cm3 -ship
   cd m3-sys/m3objfile && cm3 -clean && cm3 -build && cm3 -ship
   cd m3-sys/m3back    && cm3 -clean && cm3 -build && cm3 -ship
   cd m3-sys/cm3       && cm3 -clean && cm3 -build && cm3 -ship
   ```
3. Install the new binary: `cp m3-sys/cm3/<TARGET>/cm3 ~/cm3/bin/cm3`

### Phase 2 — Rebuild with `ex_stack`, using Phase 1 binary

1. **Uncomment** `M3_USE_STACK_WALKER = TRUE` in the platform config.
2. Rebuild in the same order as Phase 1 using the Phase 1 binary.
3. Install: `cp m3-sys/cm3/<TARGET>/cm3 ~/cm3/bin/cm3`

---

## CI Workflows

Workflows live in `.github/workflows/`. The `make-release.yml` fires on `push` to tags matching `d*.*.*`. It:
1. Downloads a bootstrap tarball from the GitHub release matching the tag.
2. Runs `concierge.py upgrade` then `concierge.py make-dist`.
3. Creates a draft release with the resulting distribution tarballs.

Per-target CI (e.g., `arm64_darwin.yml`) is called via `workflow_call` from `integration.yml`. These run `concierge.py full-upgrade` and then `cm3 -DHTML` in `m3-sys/m3tests`.

---

## MSIR Development Notes

The `m3-sys/msir` package and `m3-sys/m3front/src/msir/` form the typed-SSA
mid-level IR layer being built toward LLVM retargeting.  See `MSIR-design.md`
for architecture decisions, implementation status, key source files, and
known limitations.

### EH Model Requirement

MSIR's LLVM lowering uses the C++ EH personality (`invoke`/`landingpad`/`resume`
with `@__gxx_personality_v0`) exclusively.  It maps to `ex_stack` and cannot
be used with `ex_frame`.  That is for now: the goal (MSIR-design.md O22,
decided 2026-12-04) is no dependence on C's or C++'s runtimes, only on the OS
and the language-neutral unwinder (`_Unwind_*`, libunwind's `unw_*`, SEH), with
a Modula-3 personality.  Don't add new uses of the C++ runtime or of wrappers
such as glibc's `backtrace()` to m3core or the LLVM path.  MSIR emission is only valid on `ex_stack` platforms
(ARM64_DARWIN, AMD64_DARWIN, AMD64_LINUX).

### Enabling MSIR Emission

```sh
cm3 '@M3m3front-msir' -build
```

Writes `<Module>.msir` to the build directory for every module compiled in
that invocation.  In C mode the driver lowers MSIR to M3CG (MSIRToM3CG), so
no `.ll` is written; MSIRObj mode (`M3_BACKEND_MODE = "MSIRObj"`) writes the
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
# Requires LLVM clang on PATH (or export LLVM_PREFIX=$(brew --prefix llvm))
bash m3-sys/msir/test/run-llvm-link-test.sh
```

Builds `Main.m3` through MSIRObj (a config chosen with `M3CONFIG`) with
`@M3m3front-msir-standalone`, so that the LLVM IR carries its own type-link
constructor instead of relying on the runtime, then links it with a C harness
and runs 181 checks.  Needs `llc` too.  Current result: **181/181 pass**.

---

## Darwin-Specific Notes

- `m3cc` (GCC backend) always fails on Darwin with "GNU platform is not known" — expected and harmless.
- Cross-compiling from AMD64 to ARM64 requires `export BUILDARGS="-DTARGET=ARM64_DARWIN"` because `uname` under Rosetta returns `x86_64`.
- Once a native ARM64 binary is installed, no `BUILDARGS` override is needed.
- `M3_PARALLEL_BACK = 1` is set in both Darwin configs to prevent `pthread_create` deadlocks under Rosetta 2.
- Cross-build from ARM64 to AMD64: set `export BUILDARGS="-DTARGET=AMD64_DARWIN"` and `export PATH=$HOME/cm3/bin:$PATH` (native ARM64 cm3). The installed `~/cm3-AMD64_DARWIN/bin/cm3.cfg` must set `TARGET = "AMD64_DARWIN"` **unconditionally** (no `if not defined` guard).
