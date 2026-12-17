#!/bin/sh
# Incremental builds after an interface gains a declaration that a module
# exporting it already has as a private one (issue #1560).  The module
# must be recompiled, so that the result is what a clean build gives.
#
# Each case builds the sources in <case>/s0, makes every file of the
# package old, copies in the changed files of <case>/s1, and builds again;
# the second build must recompile what the change needs, and a third
# build, with nothing changed, must compile nothing (or fail again, where
# the change is an error).
#
#   proc       A.i3 gains Q, which A.m3 defines privately: A.m3 implements it
#   joint      J.i3, exported by M1 and M2, gains Q; M2 defines it
#   joint2     the same, with M1 defining it
#   gen        a generic interface gains Q, which the generic module defines
#   rev        A.i3 loses Q, which A.m3 still defines
#   var        A.i3 gains VAR V, which A.m3 declares: "symbol redefined"
#   const      A.i3 gains CONST C, which A.m3 declares: "symbol redefined"
#   dead       A.i3 gains R, which nobody defines: the link fails
#   joint-none J.i3 gains Q, which neither exporter defines: the same
#
# Usage: run.sh [case...]   (cm3 on PATH, or CM3=/path/to/cm3)
# Run from anywhere; the builds go in a temporary directory.

CM3=${CM3:-cm3}
HERE=$(cd "$(dirname "$0")" && pwd)
CASES=${*:-"proc joint joint2 gen rev var const dead joint-none"}
WORK=$(mktemp -d "${TMPDIR:-/tmp}/new-exports.XXXXXX")
fails=0
X="exported interface changed -> compiling"

# out:  what the program prints after the second build; "link" if the
#       link must fail, "compile" if a compilation must fail
# msgs: what the second build must print, separated by |
expect () {
  case $1 in
    proc)       out=3;       msgs="$X A.m3" ;;
    joint)      out=43;      msgs="$X M1.m3|$X M2.m3" ;;
    joint2)     out=43;      msgs="$X M1.m3|$X M2.m3" ;;
    gen)        out=21;      msgs="$X I.m3" ;;
    rev)        out=1;       msgs="$X A.m3" ;;
    var)        out=compile; msgs="$X A.m3|symbol redefined (V)" ;;
    const)      out=compile; msgs="$X A.m3|symbol redefined (C)" ;;
    dead)       out=link;    msgs="$X A.m3|A.R: is exported, but not implemented" ;;
    joint-none) out=link;    msgs="$X M1.m3|$X M2.m3|J.Q: is exported, but not implemented" ;;
  esac
}

fail () { echo "FAIL $c: $*"; fails=$((fails + 1)); ok=no; }

for c in $CASES; do
  ok=yes
  expect $c
  P=$WORK/$c
  mkdir -p $P/src
  cp $HERE/$c/s0/* $P/src/
  (cd $P/src && $CM3 -build) > $P/build0.log 2>&1 || fail "first build failed (see $P/build0.log)"
  # make the first build's sources and results old, so that the changed
  # files are newer whatever the file system's time resolution
  find $P -type f -exec touch -t 200001010000 {} +
  cp $HERE/$c/s1/* $P/src/
  (cd $P/src && $CM3 -build) > $P/build1.log 2>&1
  rc=$?
  pgm=$(find $P -path $P/src -prune -o -type f \( -name t -o -name t.exe \) -print | head -1)
  case $out in
    link)
      [ $rc -ne 0 ] || fail "second build succeeded; it should fail to link"
      grep -q "incomplete program" $P/build1.log || fail "second build did not fail to link" ;;
    compile)
      [ $rc -ne 0 ] || fail "second build succeeded, and the program printed '$($pgm 2>&1)'; it should fail to compile"
      grep -q "m3front failed compiling" $P/build1.log || fail "second build did not fail to compile" ;;
    *)
      [ $rc -eq 0 ] || fail "second build failed (see $P/build1.log)"
      got=$($pgm 2>&1)
      [ "$got" = "$out" ] || fail "program printed '$got', expected '$out'" ;;
  esac
  echo "$msgs" | tr '|' '\n' | while read -r m; do
    grep -qF "$m" $P/build1.log || echo "missing: $m"
  done > $P/missing
  [ -s $P/missing ] && fail "second build did not print: $(cat $P/missing | tr '\n' ';')"
  (cd $P/src && $CM3 -build) > $P/build2.log 2>&1
  rc=$?
  if [ $out = compile ]; then
    [ $rc -ne 0 ] || fail "the build after it succeeded"
  else
    grep -q "compiling" $P/build2.log && fail "the build after it compiled: $(grep compiling $P/build2.log | tr '\n' ';')"
  fi
  [ $ok = yes ] && echo "ok   $c"
done

if [ $fails -eq 0 ]; then rm -rf $WORK; echo "all passed"; else echo "$fails failed; builds in $WORK"; fi
[ $fails -eq 0 ]
