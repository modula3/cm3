#!/bin/sh
# Run the MSIR end-to-end LLVM link test.
#
# Steps:
#   1. Build the M3 smoke test through MSIRToLLVM (MSIRObj), keeping the
#      module's LLVM IR, emitted standalone (@M3m3front-msir-standalone:
#      type links set by a constructor, not by the runtime's linker)
#   2. Compile that IR to an object file via LLVM clang
#   3. Link with the C test harness and run
#
# The C backend lowers MSIR to M3CG and writes no .ll, so the build uses a
# config that selects MSIRObj: a copy of the install's, with
# M3_BACKEND_MODE and M3_USE_STACK_WALKER set before the target config is
# included (as mixed/run-mixed.sh does), chosen with M3CONFIG.
#
# Prerequisites:
#   - cm3 on PATH, from an install of an ex_stack target (ARM64_DARWIN,
#     AMD64_DARWIN, AMD64_LINUX)
#   - LLVM's llc, and its clang or else a C and C++ compiler (CC, CXX), in
#     LLVM_PREFIX/bin (e.g. export LLVM_PREFIX=$(brew --prefix llvm))

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
SMOKE_SRC="$SCRIPT_DIR/smoke"
TARGET="${TARGET:-ARM64_DARWIN}"
WORK="${WORK:-$SCRIPT_DIR/work-llvm-link}"
BUILD_DIR="$WORK/smoke/$TARGET"

LLVM_PREFIX="${LLVM_PREFIX:-$(brew --prefix llvm 2>/dev/null || echo /usr/local)}"
LLVM_CLANG="$LLVM_PREFIX/bin/clang"

# The IR is compiled by LLVM's clang, or by llc where there is no clang;
# the harness by CC and CXX (LLVM's clang and clang++, or cc and c++).
if [ -x "$LLVM_CLANG" ]; then
    CC="${CC:-$LLVM_CLANG}"
    CXX="${CXX:-$LLVM_CLANG++}"
elif [ -x "$LLVM_PREFIX/bin/llc" ]; then
    LLVM_CLANG=
    CC="${CC:-cc}"
    CXX="${CXX:-c++}"
else
    echo "error: neither clang nor llc found in $LLVM_PREFIX/bin" >&2
    echo "       Set LLVM_PREFIX to your LLVM install (e.g. brew --prefix llvm)" >&2
    exit 1
fi
PATH="$LLVM_PREFIX/bin:$PATH"   # llc, for the MSIRObj build

CM3=$(command -v cm3)
INSTALL=${CM3_INSTALL:-$(cd "$(dirname "$CM3")/.." && pwd)}
CFG="$WORK/cfg"
rm -rf "${WORK:?}"
mkdir -p "$CFG" "$WORK/smoke/src"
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
cp "$SMOKE_SRC/Main.m3" "$SMOKE_SRC/m3makefile" "$WORK/smoke/src/"

echo "=== Step 1: build M3 smoke test with MSIR emission ==="
(cd "$WORK/smoke" && M3CONFIG="$CFG/cm3.cfg" cm3 '@M3m3front-msir-standalone' -keep -build)

LL="$BUILD_DIR/Main.mb"   # MSIRObj's name for the module's LLVM IR
if [ ! -f "$LL" ]; then
    echo "error: $LL not generated — check that cm3 has MSIR support" >&2
    exit 1
fi

echo ""
echo "=== Step 2: compile $LL via LLVM ==="
OBJ="$BUILD_DIR/Main-llvm.o"
if [ -n "$LLVM_CLANG" ]; then
    "$LLVM_CLANG" -x ir -c "$LL" -o "$OBJ"
else
    llc -filetype=obj -relocation-model=pic "$LL" -o "$OBJ"
fi
echo "compiled: $OBJ"

echo ""
echo "=== Step 3: link and run C test harness ==="
TEST_BIN="$BUILD_DIR/llvm-link-test"
"$CC" -c "$SCRIPT_DIR/smoke/llvm_link_test.c" -o "$BUILD_DIR/llvm_link_test.o"
"$CXX" -c "$SCRIPT_DIR/smoke/raise_stub.cpp" -o "$BUILD_DIR/raise_stub.o"
"$CXX" "$BUILD_DIR/llvm_link_test.o" "$BUILD_DIR/raise_stub.o" "$OBJ" -o "$TEST_BIN"
echo "linked:   $TEST_BIN"
echo ""
"$TEST_BIN"
