#!/usr/bin/env bash
# Mixed-back-end link test (MSIR-design, contract item 4, the call
# convention for large values).
#
#   run-mixed.sh LIBMODE PROGMODE
#
# Builds the library unit Mix (lib/) with one back end and the program
# (prog/) with another, the same cm3 throughout, links them against the
# installed runtime, and checks the program's output against expected.out.
# Every call between the two units passes or returns a record, an array or
# a wide set by value: direct calls, procedure values, nested procedures
# passed as closures, methods overridden in the other unit, exceptions
# raised through the other unit's frames, EXTENDED.
#
# Modes, by EH model (the units of one program must share it, and so must
# the installed m3core):
#   ex_stack (AMD64_LINUX, AMD64_DARWIN, ARM64_DARWIN):
#     c        M3C (MSIRToM3CG), stack walker on
#     llvm     MSIRToLLVM (MSIRObj)
#   ex_frame (AMD64_LINUX):
#     c-frame  M3C, stack walker off
#     gcc      MSIRToM3CG -> cm3cg (m3cc)
#
# Each mode's config is a copy of the install's, with M3_BACKEND_MODE and
# M3_USE_STACK_WALKER set before the target config is included (and that
# file's own assignments of them commented out); the config is chosen with
# M3CONFIG.
#
# Environment: CM3_TARGET (required); CM3_INSTALL (default: the install of
# the cm3 on PATH); WORK (scratch, default ./work).  For llvm, llc on PATH.

set -euo pipefail

LIBMODE=${1:?usage: run-mixed.sh LIBMODE PROGMODE}
PROGMODE=${2:?usage: run-mixed.sh LIBMODE PROGMODE}
: "${CM3_TARGET:?}"
HERE=$(cd "$(dirname "$0")" && pwd)
CM3=$(command -v cm3)
INSTALL=${CM3_INSTALL:-$(cd "$(dirname "$CM3")/.." && pwd)}
WORK=${WORK:-$HERE/work}
RUN=$WORK/$LIBMODE-$PROGMODE

# mkcfg MODE: write $WORK/cfg-MODE/cm3.cfg
mkcfg() {
  local mode=$1 dir=$WORK/cfg-$1 bm walker
  case $mode in
    c)       bm=C;                walker=1 ;;
    llvm)    bm=MSIRObj;          walker=1 ;;
    c-frame) bm=C;                walker=0 ;;
    gcc)     bm=ExternalAssembly; walker=0 ;;
    *) echo "unknown mode $mode" >&2; exit 2 ;;
  esac
  mkdir -p "$dir"
  cp -R "$INSTALL/bin/config" "$dir/"
  perl -i -pe 's/^(\s*)((M3_BACKEND_MODE|M3_USE_STACK_WALKER)\s*=)/$1% $2/' \
    "$dir/config/$CM3_TARGET"
  {
    echo "INSTALL_ROOT = \"$INSTALL\""
    echo "SL = \"/\""
    echo "HOST = \"$CM3_TARGET\""
    echo "TARGET = \"$CM3_TARGET\""
    echo "M3_BACKEND_MODE = \"$bm\""
    if [ "$walker" = 1 ]; then echo "M3_USE_STACK_WALKER = TRUE"; fi
    echo "include(\"$dir/config/$CM3_TARGET\")"
  } > "$dir/cm3.cfg"
}

mkcfg "$LIBMODE"
[ "$PROGMODE" = "$LIBMODE" ] || mkcfg "$PROGMODE"

mkdir -p "$RUN"
rm -rf "${RUN:?}/mixlib" "${RUN:?}/prog"
mkdir -p "$RUN/mixlib" "$RUN/prog"
cp -R "$HERE/lib/src" "$RUN/mixlib/"
cp -R "$HERE/prog/src" "$RUN/prog/"
echo "override (\"mixlib\", \"$RUN\")" > "$RUN/prog/src/m3overrides"

echo "=== Mix with $LIBMODE"
(cd "$RUN/mixlib" && M3CONFIG=$WORK/cfg-$LIBMODE/cm3.cfg "$CM3" -build)
echo "=== Main with $PROGMODE"
(cd "$RUN/prog" && M3CONFIG=$WORK/cfg-$PROGMODE/cm3.cfg "$CM3" -override -build)

echo "=== run"
"$RUN/prog/$CM3_TARGET/mixprog" > "$RUN/out" 2>&1
if diff "$HERE/expected.out" "$RUN/out"; then
  echo "PASS $LIBMODE-$PROGMODE"
else
  echo "FAIL $LIBMODE-$PROGMODE"
  exit 1
fi
