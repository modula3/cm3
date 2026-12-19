#!/bin/sh
# MSIR's convert between integers widens by the SOURCE type's signedness
# (MSIR.BuildConvert; Tony, 2026-12-19).  m3front never emits such a
# convert, so no Modula-3 test reaches it: src/ builds the module by hand,
# one procedure per source type (i1, w8, w32, an enumeration, i8, i32),
# lowers it through MSIRToLLVM, MSIRToC and MSIRToM3CG, and checks that
# each zero-extends the unsigned sources and sign-extends the signed ones;
# and the same for a convert of each to an address (Tony, 2026-12-20).
#
# Prerequisites: cm3 on PATH from an install with m3middle and msir
# shipped, and LLVM's llc in LLVM_PREFIX/bin where the install's default
# mode is MSIRObj.  TARGET defaults to ARM64_DARWIN.

set -e
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
TARGET="${TARGET:-ARM64_DARWIN}"
WORK="${WORK:-$SCRIPT_DIR/work}"
LLVM_PREFIX="${LLVM_PREFIX:-$(brew --prefix llvm 2>/dev/null || echo /usr/local)}"
PATH="$LLVM_PREFIX/bin:$PATH"
rm -rf "${WORK:?}"
mkdir -p "$WORK"
cp -R "$SCRIPT_DIR/src" "$WORK/"
(cd "$WORK/src" && cm3 -build) > "$WORK/build.log" 2>&1 || { cat "$WORK/build.log"; exit 1; }
cd "$WORK"
"./$TARGET/converttest" "$TARGET"
