#!/usr/bin/env bash
# check-llvm-target.sh [TARGET ...]: check each target configuration's
# LLVM_TRIPLE and LLVM_DATALAYOUT against the installed LLVM (MSIR-design
# O19).  With no TARGET, every configuration in m3-sys/cminstall/src/config
# that sets LLVM_TRIPLE.
#
# For each: llc must know the triple, and LLVM_DATALAYOUT, where set, must be
# the layout the installed LLVM gives that triple (what opt infers for a
# module with the triple and no layout).  llc replaces a module's layout with
# its target's, but opt keeps the module's, so a stale string in the
# configuration would have opt and llc disagree under -O.  The string can
# change between LLVM versions (s390x gained "-S64" in LLVM 23), so this is
# run with the LLVM the configuration is meant for (CI: msir.yml's).
#
# Uses opt and llc from $LLVM_PREFIX/bin if set, else from PATH.  Exit
# status 1 if any check fails.
set -u
ROOT=$(cd "$(dirname "$0")/../../.." && pwd)
CFGDIR=$ROOT/m3-sys/cminstall/src/config
BIN=${LLVM_PREFIX:+$LLVM_PREFIX/bin/}
OPT=${BIN}opt
LLC=${BIN}llc

# value FILE NAME: the quoted value of an unconditional NAME = "..." line
value() {
  sed -n "s/^[[:space:]]*$2[[:space:]]*=[[:space:]]*\"\([^\"]*\)\".*/\1/p" "$1" | tail -1
}

if [ $# -eq 0 ]; then
  set -- $(grep -s -l '^[[:space:]]*LLVM_TRIPLE[[:space:]]*=' "$CFGDIR"/* | xargs -n1 basename | sort)
fi
"$OPT" --version | sed -n '/version/{p;q;}'
status=0
for t in "$@"; do
  f=$CFGDIR/$t
  [ -f "$f" ] || { echo "$t: no configuration $f"; status=1; continue; }
  triple=$(value "$f" LLVM_TRIPLE)
  dl=$(value "$f" LLVM_DATALAYOUT)
  [ -n "$triple" ] || { echo "$t: LLVM_TRIPLE not set"; status=1; continue; }
  mod="target triple = \"$triple\""
  if ! printf '%s\n' "$mod" | "$LLC" -filetype=obj -o /dev/null - 2>/dev/null; then
    echo "$t: llc does not know the triple $triple"; status=1; continue
  fi
  llvm=$(printf '%s\n' "$mod" | "$OPT" -S -o - - | sed -n 's/^target datalayout = "\(.*\)"$/\1/p')
  if [ -z "$dl" ]; then
    echo "$t: $triple, no LLVM_DATALAYOUT (LLVM's: $llvm)"
  elif [ "$dl" = "$llvm" ]; then
    echo "$t: $triple, layout ok"
  else
    echo "$t: $triple, LLVM_DATALAYOUT differs from the installed LLVM's"
    echo "  config: $dl"
    echo "  LLVM:   $llvm"
    status=1
  fi
done
exit $status
