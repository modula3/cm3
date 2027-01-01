#!/usr/bin/env bash
# run-debug-test.sh: what a debugger sees of a program built through MSIRObj.
#
# Builds debug-info/ unoptimized with the cm3 on PATH, stops in Main.Here with lldb
# (Darwin) or gdb, and checks the source line, the argument and the caller's
# variables against what they must be.  DEBUGGER=lldb or gdb overrides.
set -u
cd "$(dirname "$0")/debug-info" || exit 1
case "$(uname -s)" in Darwin) d=lldb ;; *) d=gdb ;; esac
d=${DEBUGGER:-$d}
command -v "$d" > /dev/null || { echo "run-debug-test: no $d; skipped"; exit 0; }
out=$(mktemp -d) || exit 1
trap 'rm -rf "$out"' EXIT
cp -R src "$out/"
cd "$out" || exit 1
cm3 -build -DM3_BACKEND_MODE=MSIRObj > build.log 2>&1 || { cat build.log; exit 1; }
if grep -i "invalid debug info" build.log; then exit 1; fi
pgm=$(echo */pgm)
if [ "$d" = lldb ]; then
  s="-o up -o 'frame variable' -o continue"
  eval "perl -e 'alarm 60; exec @ARGV' lldb -b -o 'b Main__Here' -o run $s $s $s '$pgm'" > dbg.log 2>&1
else
  for _ in 1 2 3; do printf 'up\ninfo args\ninfo locals\ncontinue\n'; done > cmds
  { echo 'set pagination off'; echo 'break Main__Here'; echo 'run'; cat cmds; } > all
  timeout 60 gdb -batch -x all "$pgm" > dbg.log 2>&1
fi
fail=0
want() {  # NAME LLDB-REGEX GDB-REGEX
  if [ "$d" = lldb ]; then re=$2; else re=$3; fi
  if tr '\n' ' ' < dbg.log | grep -qE -- "$re"; then echo "  ok   $1"
  else echo "  FAIL $1: no $re"; fail=1; fi
}
echo "run-debug-test: $d"
want "source text"           'INC \(hits, n\)'            'INC \(hits, n\)'
want "argument on entry, 1"  'Main__Here\(n=1\)'          'Main__Here \(n=1\)'
want "argument on entry, 3"  'Main__Here\(n=3\)'          'Main__Here \(n=3\)'
want "INTEGER"               ' int = -42'                 ' int = -42'
want "EXTENDED"              ' ext = -3.125'              ' ext = -3.125'
want "enumeration"           ' color = Green'             ' color = Green'
want "set"                   ' set = Red \| Blue'         ' set = \(?Red \| Blue'
want "empty set"             ' none = \{\}'               ' none = \{\}'
want "set of integers"       ' small = 4 \| 9'            ' small = \(?4 \| 9'
want "record"                ' pt = \(x = 7, y = 8\)'     ' pt = \{x = 7, y = 8\}'
want "packed array"          ' nib = .*\[3\] = .\\x05'    ' nib = \{\[0\] = 8 .*\[3\] = 5 '
want "locals in order"       ' int = .* color = .* pt = ' ' int = .* color = .* pt = '
want "VALUE open array"      ' vOpen = \{ +data = 0x[0-9a-f]+ +count = 3' ' vOpen = \{7, 8, 9\}'
want "VAR formal"            ' rInt = 11'                 ' rInt = 11'
want "READONLY record"       ' roPt = \(x = 1, y = 2\)'   ' roPt = \{x = 1, y = 2\}'
want "READONLY array"        ' roArr = .*= 4, .*= 5, .*= 6' ' roArr = \{4, 5, 6\}'
want "READONLY open array"   ' roOpen = \{ +data = 0x[0-9a-f]+ +count = 2' ' roOpen = \{31, 32\}'
want "up-level formal"       ' oFormal = 44'              ' oFormal = 44'
want "up-level local"        ' oLocal = 55'               ' oLocal = 55'
[ $fail = 0 ] || { echo "--- $d:"; cat dbg.log; }
exit $fail
