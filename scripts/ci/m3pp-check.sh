#!/bin/sh
# m3pp check: format a small module and a few sources from the tree, and
# check that formatting m3pp's output again changes nothing.
#
# usage: m3pp-check.sh M3PP
set -eu

[ $# -eq 1 ] || { echo "usage: $0 M3PP" >&2; exit 2; }
M3PP=$1
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
WORK=${WORK:-$(mktemp -d)}
mkdir -p "$WORK"

printf 'MODULE M; BEGIN END M.\n' > "$WORK/M.m3"
"$M3PP" "$WORK/M.m3"

status=0
for f in m3-tools/pp/src/NewFormatter.m3 \
         m3-libs/libm3/src/fmtlex/Fmt.m3 \
         m3-libs/libm3/src/rw/Wr.i3 \
         m3-sys/m3front/src/misc/Scanner.m3 \
         m3-sys/cm3/src/Main.m3; do
  b=$(basename "$f")
  if ! "$M3PP" "$ROOT/$f" > "$WORK/1-$b"; then
    echo "::error::m3pp failed on $f"; status=1; continue
  fi
  if ! "$M3PP" "$WORK/1-$b" > "$WORK/2-$b"; then
    echo "::error::m3pp failed on its own output for $f"; status=1; continue
  fi
  if cmp -s "$WORK/1-$b" "$WORK/2-$b"; then
    echo "ok: $f ($(wc -l < "$WORK/1-$b") lines)"
  else
    echo "::error::formatting m3pp's output for $f again changes it"
    diff "$WORK/1-$b" "$WORK/2-$b" | head -20
    status=1
  fi
done
exit $status
