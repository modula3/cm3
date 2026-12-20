# 128-bit EXTENDED on AMD64_LINUX

On AMD64_LINUX, M3C makes EXTENDED a 128-bit float: it emits
`typedef _Float128 EXTENDED;`. That breaks in two ways.

## Problems

1. **C++ compile failure.** M3C output is compiled as C++. g++ < 13 (e.g. g++ 12 on
   Debian 12) and every clang++ reject `_Float128` in C++, so a stock install fails
   while rebuilding m3core.
2. **Wrong EXTENDED size when cross-compiling.** `Target.Extended` starts from the
   compiler's own host size, and `Target.Init` reset it only for targets other than
   AMD64_LINUX. A cm3 built on a host with a 64-bit EXTENDED (e.g. ARM64_DARWIN)
   therefore compiled AMD64_LINUX code with a 64-bit EXTENDED, and m3core's ext128
   LOOPHOLEs failed.

## Changes

| Area | File | Change |
|---|---|---|
| m3middle | `m3-sys/m3middle/src/Target.m3` | Set 128-bit EXTENDED for AMD64_LINUX on any host. |
| m3back | `m3-sys/m3back/src/M3C.m3` | Before the typedef, emit `#if defined(__cplusplus)` / `#define _Float128 __float128` / `#endif`. `__float128` is the same IEEE binary128 type on x86-64, and the type libquadmath uses. This is the real fix. |
| cminstall | `m3-sys/cminstall/src/config/AMD64_LINUX` | Probe `g++` for `_Float128`; if it is missing, add `-D_Float128=__float128` to `SYSTEM_CC` and `SYSTEM_CXXC`. |

The cminstall change stays until a new boot archive exists. The bootstrap and the
first full-upgrade stage run the old M3C, which lacks the mapping. Once a boot
archive carries the m3back fix, the config probe can be removed.

It was removed once the d5.12.3 boot archive carried the mapping. The probe
also broke clang++ on glibc 2.41 and later: their `<bits/floatn.h>` declares
`typedef __float128 _Float128;` for clang as well as for g++ < 13, and the
command-line macro, which comes before every header, made that
`typedef __float128 __float128;`, which clang rejects. g++ accepts it, so g++ 12
on Debian 12 never showed the problem.

`__STDCPP_FLOAT128_T__` would not work as the guard: it is defined only in C++23 mode.

## Verification

- **Probe:** bare `_Float128` fails to compile as C++ on g++ 12 and on every clang++
  tested. With the mapping it compiles on g++ 12, 14 and 16 and on clang++.
- **End-to-end on debian:12 (g++ 12.2), this change alone on top of master:**
  - Bootstrap from the d5.12.0 boot archive. Its C++ predates this fix, so it still
    needs `-DCMAKE_CXX_FLAGS=-D_Float128=__float128`.
  - `concierge.py full-upgrade --backend c` with the change as-is succeeded. A test
    program computing `1.5X0 * 2.0X0` printed `3`, and `BITSIZE(EXTENDED)` printed `128`.
  - With the cminstall probe deleted from the installed config, m3core and libm3 were
    rebuilt (`cm3 -build -keep`) and shipped with the new M3C alone. The same program
    gave the same output.
  - The kept generated C (e.g. `m3core/AMD64_LINUX/ASCII.i3.cpp`) shows the
    `#define _Float128 __float128` guard right before `typedef _Float128 EXTENDED;`.
- **Cross-host, ARM64_DARWIN → AMD64_LINUX:** m3core built with
  `cm3 -build -DTARGET=AMD64_LINUX -DM3_BACKEND_MODE=C -keep` on an ARM64_DARWIN host.
  - master's compiler: 25 `LOOPHOLE: expression's size (64) differs from type's (128)`
    errors in `IEEESpecial.m3` and `ext128/ExtendedFloat.m3`.
  - This change (its m3middle and m3back in cm3): no front-end errors.
  - The generated C++ was compiled with `-c -m64 -fPIC` on Linux:

    | Compiler | master (264 files) | this change (266 files) |
    |---|---|---|
    | g++ 12.2 (debian:12) | 0 compile | all compile |
    | g++ 13.3 (ubuntu:24.04) | all compile | all compile |
    | clang++ 18 (ubuntu:24.04) | 0 compile | all compile |

  This covers a cross-built boot archive. Cross-building and linking whole programs was
  not tested. With a 64-bit-EXTENDED host, FIRST/LAST(EXTENDED) stay limited to the
  host's range.

## Out of scope

The gold-linker fix (`Linux.common` forcing `-fuse-ld=gold`, which fails where
binutils ships without `ld.gold`, e.g. Fedora 44) is unrelated and goes in a
separate change.
