#!/bin/sh
# MSIRToC's exception handling (O24 step 4): src/ exercises TRY EXCEPT
# (arguments of each kind, ELSE, re-raise, a raise in a handler), TRY
# FINALLY (RETURN and EXIT through FINALLY code, a raise in it replacing
# the outcome), LOCK, RAISES clauses, an exception from a nested
# procedure, and a thread, and checks that variables a TRY changes keep
# their values in the handler or FINALLY code after the longjmp.  It is
# built at -O (the C compiler's -O2) three times, through M3C, with
# @M3msirc, and with @M3msirc @M3msircallvolatile (every local of a
# procedure that calls setjmp volatile), and every program must pass.
# MSIRC=@M3msircstrict selects MSIRToC with no fallback instead of @M3msirc.
#
# MSIRToC lowers exception handling for ex_frame only: run it with
# M3CONFIG naming an ex_frame C configuration (M3_USE_STACK_WALKER not
# set) whose m3core was built ex_frame.  On an ex_stack target the
# @M3msirc build falls back to M3C, which the script reports and accepts
# (and @M3msircstrict is refused).
# CM3ARGS passes more options to cm3 (for example -DSYSTEM_CC=... to
# choose the C compiler).  TARGET defaults to ARM64_DARWIN.

set -e
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
TARGET="${TARGET:-ARM64_DARWIN}"
WORK="${WORK:-$SCRIPT_DIR/work}"
rm -rf "${WORK:?}"
mkdir -p "$WORK"
fail=0
for how in m3c msirc allvolatile; do
  rm -rf "$WORK/src" "${WORK:?}/$TARGET"
  cp -R "$SCRIPT_DIR/src" "$WORK/"
  opt=""
  [ $how = msirc ] && opt="${MSIRC:-@M3msirc} @M3msircverbose"
  [ $how = allvolatile ] && opt="${MSIRC:-@M3msirc} @M3msircallvolatile @M3msircverbose"
  # shellcheck disable=SC2086
  (cd "$WORK/src" && cm3 -build -O $opt $CM3ARGS) > "$WORK/build-$how.log" 2>&1 \
    || { cat "$WORK/build-$how.log"; exit 1; }
  grep 'msir-c:' "$WORK/build-$how.log" || true
  if "$WORK/$TARGET/exframetest"; then
    echo "$how: pass"
  else
    echo "$how: FAIL"; fail=1
  fi
done
exit $fail
