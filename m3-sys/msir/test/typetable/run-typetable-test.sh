#!/bin/sh
# O24: MSIR's type table, and a field.addr of the object-data kind.
#
# src/ holds Main and Opq: Main's U is a subtype of Opq.T, which Opq.i3
# declares opaque and Opq.m3 reveals; P is a packed record, A a packed
# array.  Built in MSIRObj mode (where a verifier error is fatal) and in
# C mode with @M3m3front-msir:
# 1. as a program: the builder knows Opq.T's size from Opq.m3 (its opaque
#    "magic"), so U's fields are at known offsets in the object (field.addr
#    ... object); the table has U with data @192 below the opaque Opq.T,
#    and P's packed fields and A's stride 4.  The program prints "7 q 61 9".
# 2. as a library without Opq.m3: Opq.T's size is unknown, so U's fields
#    are reached from the object's data (field.addr ... objdata), and the
#    table has U with data @dyn and its fields from its data.
# 3. verifier/: a program that builds such a module by hand and runs
#    MSIRVerifier on it with its table right and wrong in one way at a
#    time (offset, name, index, missing type, kind, overlap).
#
# Prerequisites: cm3 on PATH from an install of an ex_stack target with
# msir shipped, and LLVM's llc in LLVM_PREFIX/bin.

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
TARGET="${TARGET:-ARM64_DARWIN}"
WORK="${WORK:-$SCRIPT_DIR/work}"
LLVM_PREFIX="${LLVM_PREFIX:-$(brew --prefix llvm 2>/dev/null || echo /usr/local)}"
PATH="$LLVM_PREFIX/bin:$PATH"

CM3=$(command -v cm3)
INSTALL=${CM3_INSTALL:-$(cd "$(dirname "$CM3")/.." && pwd)}
CFG="$WORK/cfg"
rm -rf "${WORK:?}"
mkdir -p "$CFG"
cp -R "$INSTALL/bin/config" "$CFG/"
perl -i -pe 's/^(\s*)((M3_BACKEND_MODE|M3_USE_STACK_WALKER)\s*=)/$1% $2/' \
  "$CFG/config/$TARGET"
mkcfg() {  # mkcfg MODE: a config for back end MODE
  {
    echo "INSTALL_ROOT = \"$INSTALL\""
    echo "SL = \"/\""
    echo "HOST = \"$TARGET\""
    echo "TARGET = \"$TARGET\""
    echo "M3_BACKEND_MODE = \"$1\""
    echo "M3_USE_STACK_WALKER = TRUE"
    echo "include(\"$CFG/config/$TARGET\")"
  } > "$CFG/$1.cfg"
}
mkcfg MSIRObj
mkcfg C

status=0
fail() { echo "FAIL: $*"; status=1; }

# build TAG MODE KIND: build src/ into $WORK/TAG as KIND (program, or
# library without Opq.m3); sets M to its Main.msir
build() {
  tag=$1;  mode=$2;  kind=$3
  rm -rf "$WORK/$tag"; mkdir -p "$WORK/$tag"
  cp -R "$SCRIPT_DIR/src" "$WORK/$tag/"
  if [ "$kind" = library ]; then
    rm "$WORK/$tag/src/Opq.m3"
    printf 'import("libm3")\ninterface("Opq")\nimplementation("Main")\nlibrary("typetable")\n' \
      > "$WORK/$tag/src/m3makefile"
  fi
  (cd "$WORK/$tag/src" && M3CONFIG="$CFG/$mode.cfg" cm3 @M3m3front-msir -build -keep) \
    > "$WORK/$tag/build.log" 2>&1 || { cat "$WORK/$tag/build.log"; fail "$tag: build"; return 1; }
  grep -q "msir-verify" "$WORK/$tag/build.log" && fail "$tag: verifier errors"
  M="$WORK/$tag/$TARGET/Main.msir"
  return 0
}

# U's entry, data offset DATA: sets U and S (U's supertype) to their uids
entry() {
  set -- $(sed -n "s/^type 0x\([0-9a-f]*\) object Main.U, super 0x\([0-9a-f]*\), data @$1\$/\1 \2/p" "$M")
  U=$1;  S=$2
  [ -n "$U" ] || return 1
  grep -q "^type 0x$S object .*, opaque\$" "$M" || fail "$tag: U's supertype 0x$S not opaque in the table"
  return 0
}

program() {
  build prog-$1 $1 program || return
  got=$("$WORK/$tag/$TARGET/typetable") || { fail "$tag: run"; return; }
  [ "$got" = "7 q 61 9" ] || fail "$tag: printed '$got', expected '7 q 61 9'"
  entry 192 || { fail "$tag: no table entry for U with data @192"; return; }
  grep -A2 "^type 0x$U object" "$M" | grep -q '#0 x @192 :64' || fail "$tag: U.x not at @192 :64"
  grep -A2 "^type 0x$U object" "$M" | grep -q '#1 y @256 :8' || fail "$tag: U.y not at @256 :8"
  n=$(grep -c "field.addr .* object 0x$U\." "$M" || true)
  [ "$n" -ge 2 ] || fail "$tag: $n field.addrs in U, expected 2 or more"
  grep -q ' f @0 :3 .* packed' "$M" || fail "$tag: P.f not packed at @0 :3"
  grep -q ' g @3 :5 .* packed' "$M" || fail "$tag: P.g not packed at @3 :5"
  grep -q 'array 10 x .*, stride 4 packed' "$M" || fail "$tag: A's stride 4 not in the table"
  echo "$tag: $got; $n field.addrs in U (0x$U, data @192, below opaque 0x$S)"
}

library() {
  build lib-$1 $1 library || return
  entry dyn || { fail "$tag: no table entry for U with data @dyn"; return; }
  grep -A2 "^type 0x$U object" "$M" | grep -q '#0 x @0 :64' || fail "$tag: U.x not at @0 :64 from U's data"
  grep -A2 "^type 0x$U object" "$M" | grep -q '#1 y @64 :8' || fail "$tag: U.y not at @64 :8 from U's data"
  grep -q "field.addr [^,]*, 0, objdata 0x$U\.x#0" "$M" || fail "$tag: no objdata field.addr of U.x at 0"
  grep -q "field.addr [^,]*, 8, objdata 0x$U\.y#1" "$M" || fail "$tag: no objdata field.addr of U.y at 8"
  n=$(grep -c "field.addr .* objdata 0x$U\." "$M" || true)
  echo "$tag: $n objdata field.addrs in U (0x$U, data @dyn, below opaque 0x$S)"
}

program MSIRObj
program C
library MSIRObj
library C

# the verifier's own checks
rm -rf "$WORK/verifier"; mkdir -p "$WORK/verifier"
cp -R "$SCRIPT_DIR/verifier/src" "$WORK/verifier/"
(cd "$WORK/verifier/src" && M3CONFIG="$CFG/C.cfg" cm3 -build) \
  > "$WORK/verifier/build.log" 2>&1 || { cat "$WORK/verifier/build.log"; fail "verifier: build"; }
"$WORK/verifier/$TARGET/verifytable" || fail "verifier checks"

[ $status = 0 ] && echo "All type-table checks passed."
exit $status
