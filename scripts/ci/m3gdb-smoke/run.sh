#!/bin/sh
# m3gdb smoke test: build a small program with the installed cm3 (the gcc
# back end, which m3gdb reads), stop in it at a line, and check that bt and
# print show an INTEGER, a TEXT, a record and a REF record as Modula-3.
#
# usage: run.sh M3GDB
#
# The program is linked -no-pie: m3gdb (gdb 6.4) does not relocate a PIE's
# breakpoints.  The breakpoint is on a line, not a procedure: a breakpoint on
# a procedure's name stops before its prologue, with the arguments not yet
# stored (an old m3gdb bug).
set -eu

[ $# -eq 1 ] || { echo "usage: $0 M3GDB" >&2; exit 2; }
M3GDB=$(cd "$(dirname "$1")" && pwd)/$(basename "$1")
HERE=$(cd "$(dirname "$0")" && pwd)
WORK=${WORK:-$(mktemp -d)}
mkdir -p "$WORK"

rm -rf "$WORK/src"
cp -R "$HERE/src" "$WORK/src"
cd "$WORK"
cm3 -build -DPOSITION_INDEPENDENT_EXECUTABLE=-no-pie
BUILD=$(dirname "$(ls -d ./*/prog)")
cd "$BUILD"

"$M3GDB" -nx -batch -x "$HERE/cmds.gdb" ./prog > gdb.log 2>&1 || true
cat gdb.log

# One extended regular expression per line of output that must appear.
cat > expect.txt <<'EOF'
^Breakpoint 1, Work \(n=7, .* at \.\./src/Main\.m3:18$
^#1 +0x[0-9a-f]+ in Main \(.*\) at \.\./src/Main\.m3:25$
^\$1 = 7$
^\$2 = \(\*16_[0-9a-f]+\*\) "global text"$
^\$3 = RECORD x = 3; y = 4; +END$
^\$4 = 3$
^\$5 = 16_[0-9a-f]+$
^\$6 = RECORD val = 43; name = 16_[0-9a-f]+; next = 16_[0-9a-f]+; +END$
^\$7 = \(\*16_[0-9a-f]+\*\) "second"$
^\$8 = RECORD val = 42; name = 16_[0-9a-f]+; next = NIL; +END$
^\$9 = 57$
^\$10 = RECORD val = 43; name = 16_[0-9a-f]+; next = 16_[0-9a-f]+; +END$
^\$11 = \(\*16_[0-9a-f]+\*\) "global text"$
^global text 57$
^Value returned is \$12 = 57$
^Program exited normally\.$
EOF

status=0
while IFS= read -r re; do
  if ! grep -E -q -e "$re" gdb.log; then
    echo "::error::m3gdb output has no line matching: $re"
    status=1
  fi
done < expect.txt
[ $status -eq 0 ] && echo "m3gdb smoke test passed"
exit $status
