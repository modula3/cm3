#!/usr/bin/env bash
# ABI link-guard test (MSIR-design, contract item 4, G6).
#
#   run-guard.sh
#
# The installed m3core defines m3_abi_msir_v2, the marker every
# MSIR-route object (MSIRToLLVM's, and M3C's on the ex_stack targets)
# references.  An object of an older convention references a marker this
# m3core does not define: m3_abi_msir_v1 (MSIRToLLVM before the step) or
# m3_abi_cg_v1 (M3C before it).  Such an object must fail to link, with
# the marker undefined; the same object referencing v2 must link.
#
# Environment: CM3_INSTALL (default: the install of the cm3 on PATH);
# CC (default cc); WORK (scratch, default ./work).

set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
INSTALL=${CM3_INSTALL:-$(cd "$(dirname "$(command -v cm3)")/.." && pwd)}
CC=${CC:-cc}
WORK=${WORK:-$HERE/work}/guard
LIB=$INSTALL/lib/libm3core.a
mkdir -p "$WORK"
status=0

# try SYMBOL EXPECT: link an object referencing SYMBOL against m3core
try() {
  local sym=$1 expect=$2
  printf 'extern char %s;\nchar *volatile p = &%s;\nint main (void) { return *p; }\n' \
    "$sym" "$sym" > "$WORK/$sym.c"
  "$CC" -c "$WORK/$sym.c" -o "$WORK/$sym.o"
  if "$CC" "$WORK/$sym.o" "$LIB" -o "$WORK/$sym.exe" > "$WORK/$sym.log" 2>&1; then
    got=links
  elif grep -q "$sym" "$WORK/$sym.log"; then
    got=undefined
  else
    got="fails otherwise: $(head -3 "$WORK/$sym.log")"
  fi
  if [ "$got" = "$expect" ]; then
    echo "PASS $sym: $got"
  else
    echo "FAIL $sym: expected $expect, got $got"; status=1
  fi
}

try m3_abi_msir_v2 links
try m3_abi_msir_v1 undefined
try m3_abi_cg_v1   undefined
exit $status
