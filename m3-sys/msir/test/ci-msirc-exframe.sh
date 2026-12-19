#!/bin/bash
# MSIRToC's exception handling (MSIR-design O24 step 4) on an ex_frame C
# install.  MSIRToC lowers EH for ex_frame only, and the C configurations
# of the ex_stack targets select ex_frame with M3_EX_FRAME; every package
# must then be built with it (m3linker refuses mixed models, #1681).  Run
# from the repository root with the bootstrap release's cm3 on PATH and
# CM3_TARGET set.
#
#   Build    M3_EX_FRAME=1 concierge upgrade (C backend), tcp (for p204),
#            then m3core and libm3 again with @M3msirc, shipped, so that
#            tests link MSIRToC's units of the runtime with M3C's.
#   EH test  msir/test/ex_frame at -O2: through M3C, with @M3msirc, and with
#            @M3msircallvolatile.
#   Tests    m3tests with every cm3 run with @M3msirc; a unit MSIRToC
#            cannot take falls back to M3C, and is counted.
#
# The run is judged against m3tests/known-failures/$CM3_TARGET-msirc-exframe
# (or $LIST).
set -u
ROOT=$(pwd)
WORK=${WORK:-$ROOT/../msirc-exframe}
export M3_EX_FRAME=1
status=0
log() { printf '\n=== %s ===\n' "$*"; }
fail() { echo "::error::$*"; status=1; }
mkdir -p "$WORK/bin"
PY=${PYTHON:-python3}

log "Build: M3_EX_FRAME=1 concierge upgrade (C backend)"
$PY scripts/concierge.py upgrade --backend c || { fail "upgrade failed"; exit 1; }
$PY scripts/concierge.py buildship --backend c tcp || { fail "tcp failed"; exit 1; }
REAL=$(command -v cm3)
LOGF=$WORK/msirc.log
: > "$LOGF"
for p in m3-libs/m3core m3-libs/libm3; do
  (cd "$p" && "$REAL" -build @M3msirc @M3msircverbose="$LOGF" && "$REAL" -ship) \
    || { fail "$p with @M3msirc failed"; exit 1; }
done
ls "$ROOT/m3-libs/m3core/$CM3_TARGET" | grep -q '^RTExFrame' \
  || { fail "m3core was not built ex_frame"; exit 1; }

log "EH test (msir/test/ex_frame)"
TARGET=$CM3_TARGET WORK="$WORK/ex_frame" bash m3-sys/msir/test/ex_frame/run-ex-frame-test.sh \
  || fail "msir/test/ex_frame failed"

# A cm3 that compiles with @M3msirc and appends each unit's outcome to $LOGF.
cat > "$WORK/bin/cm3" <<W
#!/bin/bash
exec "$REAL" @M3msirc @M3msircverbose="$LOGF" "\$@"
W
chmod +x "$WORK/bin/cm3"

log "m3tests with @M3msirc"
(
  export PATH=$WORK/bin:$PATH
  cd "$ROOT/m3-sys/m3tests"
  python3 "$ROOT/scripts/m3tests-shard.py"
) || true
RES=$ROOT/m3-sys/m3tests/m3tests-results.xml
if [ -f "$RES" ]; then
  python3 "$ROOT/m3-sys/m3tests/check-results.py" "$RES" \
    "$ROOT/m3-sys/m3tests/known-failures/${LIST:-$CM3_TARGET-msirc-exframe}" \
    || fail "m3tests: failures that are not known (see above)"
else
  fail "m3tests: no results file"
fi

log "MSIRToC coverage (runtime and tests)"
echo "units lowered: $(grep -c ' lowered$' "$LOGF")"
echo "units fallen back: $(grep -c ' fallback:' "$LOGF")"
grep ' fallback:' "$LOGF" | sed 's/^msir-c: [^ ]* //' | sort | uniq -c | sort -rn | head -30
exit $status
