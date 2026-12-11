#!/bin/sh
# O25: does LLVM use Modula-3's alias information?
#
# Builds src/ through MSIRToLLVM (MSIRObj) with -O, so that opt -O2 runs
# on each module's IR, and reads the optimized IR:
#   - Main (safe): Two stores o.n then p.m, fields of different object
#     types, and returns o.n.  With the alias information the reload is
#     gone (ret i64 1); with @M3m3front-msir-untyped=Main it is back.
#     Elts stores to an element of one reference type's array and reads
#     an element of another's: with the alias information the read is
#     gone (ret i1 true).
#   - Pun (UNSAFE): F does the same with records A and B, but Run views
#     one A as a B by LOOPHOLE, so A and B are punned there; F must reload,
#     and the program prints 2 for it.  G does the same with arrays of two
#     reference types, one array seen as both; it must reload, and the
#     program prints FALSE for it.
# The program prints "15 1 2 2 TRUE FALSE" either way.
#
# Prerequisites: cm3 on PATH from an install of an ex_stack target, and
# LLVM's opt, llc and llvm-dis in LLVM_PREFIX/bin.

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
{
  echo "INSTALL_ROOT = \"$INSTALL\""
  echo "SL = \"/\""
  echo "HOST = \"$TARGET\""
  echo "TARGET = \"$TARGET\""
  echo "M3_BACKEND_MODE = \"MSIRObj\""
  echo "M3_USE_STACK_WALKER = TRUE"
  echo "include(\"$CFG/config/$TARGET\")"
} > "$CFG/cm3.cfg"

status=0
fail() { echo "FAIL: $*"; status=1; }

# body IR NAME: the optimized definition of procedure NAME
body() { llvm-dis "$1" -o - | sed -n "/^define .*@$2(/,/^}/p"; }

# run TAG [cm3 options]: build into $WORK/TAG and check the output
run() {
  tag=$1; shift
  rm -rf "$WORK/$tag"; mkdir -p "$WORK/$tag"
  cp -R "$SCRIPT_DIR/src" "$WORK/$tag/"
  (cd "$WORK/$tag/src" && M3CONFIG="$CFG/cm3.cfg" cm3 "$@" -build -O -keep) \
    > "$WORK/$tag/build.log" 2>&1 || { cat "$WORK/$tag/build.log"; fail "$tag: build"; return; }
  B="$WORK/$tag/$TARGET"
  got=$("$B/tbaa") || { fail "$tag: run"; return; }
  want="15 1 2 2 TRUE FALSE"
  [ "$got" = "$want" ] || fail "$tag: printed '$got', expected '$want'"
  echo "$tag: $got"
}

run typed
B="$WORK/typed/$TARGET"
grep -q '^typed memory' "$B/Main.msir" || fail "Main.msir: no 'typed memory'"
grep -q '^typed memory, punned' "$B/Pun.msir" || fail "Pun.msir: A and B not punned"
grep -q '!tbaa' "$B/Main.mb" || fail "Main.mb: no !tbaa"
body "$B/Main_opt.mb" Main__Two | grep -q 'ret i64 1,' \
  || fail "Main__Two: o.n reloaded after the store to p.m"
body "$B/Pun_opt.mb" Pun__F | grep -q 'load i64' \
  || fail "Pun__F: pa.x not reloaded after the store to pb.y (A, B punned)"
body "$B/Main_opt.mb" Main__Same | grep -q 'load i64' \
  || fail "Main__Same: t1.a not reloaded after the store to t2.a"
body "$B/Main_opt.mb" Main__Elts | grep -q 'ret i1 true' \
  || fail "Main__Elts: bs[1] reloaded after the store to as[2]"
body "$B/Pun_opt.mb" Pun__G | grep -q 'load ptr' \
  || fail "Pun__G: bs[0] not reloaded after the store to as[0] (QA, QB punned)"
grep -q '"any reference"' "$B/Main.mb" || fail "Main.mb: no \"any reference\" node"
grep -q '"ref 0x' "$B/Main.mb" || fail "Main.mb: no reference type's node"

run untyped @M3m3front-msir-untyped=Main
B="$WORK/untyped/$TARGET"
grep -q '!tbaa' "$B/Main.mb" && fail "Main.mb: !tbaa with msir-untyped=Main"
grep -q '^typed memory' "$B/Pun.msir" || fail "Pun.msir: untyped (msir-untyped named Main only)"
body "$B/Main_opt.mb" Main__Two | grep -q 'load i64' \
  || fail "Main__Two: o.n not reloaded without alias information"
body "$B/Main_opt.mb" Main__Elts | grep -q 'load ptr' \
  || fail "Main__Elts: bs[1] not reloaded without alias information"

[ $status = 0 ] && echo "All TBAA checks passed."
exit $status
