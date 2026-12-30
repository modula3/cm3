#!/bin/bash
# MSIRToC's exception handling (MSIR-design O24 step 4) on an ex_frame C
# install.  MSIRToC lowers EH for ex_frame only, and the C configurations
# of the ex_stack targets select ex_frame with M3_EX_FRAME; every package
# must then be built with it (m3linker refuses mixed models, #1681).  Run
# from the repository root with the bootstrap release's cm3 on PATH and
# CM3_TARGET set.
#
#   Build    M3_EX_FRAME=1 concierge upgrade (C backend), tcp and
#            patternmatching (for p204 and p453), with -DM3_MSIRC
#            under @M3msircstrict: the release's cm3 builds M3C's
#            ex_frame C, then the new cm3 MSIRToC's, plain C (O24 step 7d),
#            compiled as C and linked with the C driver.
#   No C++   under @M3msircstrict, cm3, the install's other programs and
#            shared libraries, and the EH test's program link no C++
#            runtime (libstdc++, libc++; ldd or otool -L).
#   Escape   m3core with @M3msircstrict @M3nomsirc, the way back to M3C
#            (O24 step 7a): its C must be a plain C build's, byte for byte.
#   Runtime  m3core and libm3 again through MSIRToC, shipped, so that the
#            tests link MSIRToC's units of the runtime.
#   EH test  msir/test/ex_frame at -O2: through M3C, through MSIRToC, and
#            with @M3msircallvolatile.
#   Tests    m3tests with every cm3 run through MSIRToC.
#
# MSIRToC is selected by $MSIRC, @M3msircstrict unless set: every unit
# lowered, or the build fails with the reasons, so the run enforces zero
# fallbacks.  With MSIRC=@M3msirc a unit MSIRToC cannot take falls back to
# M3C, and is counted.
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
MSIRC=${MSIRC:-@M3msircstrict}

# Strict, the install is MSIRToC's, plain C: no unit falls back to M3C.
UP=()
[ "$MSIRC" = @M3msircstrict ] && UP=(-DM3_MSIRC)
log "Build: M3_EX_FRAME=1 concierge upgrade (C backend) ${UP[*]}"
$PY scripts/concierge.py upgrade --backend c "${UP[@]}" || { fail "upgrade failed"; exit 1; }
$PY scripts/concierge.py buildship --backend c tcp patternmatching "${UP[@]}" || { fail "tcp or patternmatching failed"; exit 1; }
REAL=$(command -v cm3)

# The shared libraries a program loads that are a C++ runtime, if any.
cxxrt() {
  if command -v ldd > /dev/null; then ldd "$1"; else otool -L "$1"; fi \
    | grep -E 'libstdc\+\+|libc\+\+' || true
}
if [ "$MSIRC" = @M3msircstrict ]; then
  log "No C++ runtime in cm3 (plain C)"
  rt=$(cxxrt "$REAL")
  if [ -n "$rt" ]; then fail "cm3 links a C++ runtime: $rt"; else echo "cm3: none"; fi
fi
LOGF=$WORK/msirc.log
: > "$LOGF"

log "Escape to M3C: m3core with $MSIRC @M3nomsirc, as a plain C build"
for how in m3c nomsirc; do
  opt=""
  [ $how = nomsirc ] && opt="$MSIRC @M3nomsirc"
  # shellcheck disable=SC2086
  (cd m3-libs/m3core && rm -rf "$CM3_TARGET" && "$REAL" -build -keep $opt > "$WORK/m3core-$how.log" 2>&1) \
    || { cat "$WORK/m3core-$how.log"; fail "m3core ($how) failed"; exit 1; }
  rm -rf "$WORK/c-$how"; mkdir -p "$WORK/c-$how"
  cp m3-libs/m3core/"$CM3_TARGET"/*.cpp "$WORK/c-$how/"
done
if diff -r "$WORK/c-m3c" "$WORK/c-nomsirc" > "$WORK/nomsirc.diff"; then
  echo "m3core: $(ls "$WORK/c-m3c" | wc -l) C files, identical with @M3nomsirc"
else
  head -40 "$WORK/nomsirc.diff"; fail "@M3nomsirc: m3core's C is not M3C's"
fi

for p in m3-libs/m3core m3-libs/libm3; do
  (cd "$p" && rm -rf "$CM3_TARGET" && "$REAL" -build $MSIRC @M3msircverbose="$LOGF" && "$REAL" -ship) \
    || { fail "$p with $MSIRC failed"; exit 1; }
done
ls "$ROOT/m3-libs/m3core/$CM3_TARGET" | grep -q '^RTExFrame' \
  || { fail "m3core was not built ex_frame"; exit 1; }

log "EH test (msir/test/ex_frame)"
MSIRC=$MSIRC TARGET=$CM3_TARGET WORK="$WORK/ex_frame" bash m3-sys/msir/test/ex_frame/run-ex-frame-test.sh \
  || fail "msir/test/ex_frame failed"

# A cm3 that compiles through MSIRToC and appends each unit's outcome to $LOGF.
cat > "$WORK/bin/cm3" <<W
#!/bin/bash
exec "$REAL" $MSIRC @M3msircverbose="$LOGF" "\$@"
W
chmod +x "$WORK/bin/cm3"

log "m3tests with $MSIRC"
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

if [ "$MSIRC" = @M3msircstrict ]; then
  # m3tests-shard removes the tests' programs with its shards: the
  # programs checked are the install's (cm3, mklib, ...), its shared
  # libraries, and the EH test's last.
  log "No C++ runtime in the install's programs and libraries, and the EH test's (plain C)"
  n=0; bad=0
  for p in "$CM3_INSTALL"/bin/* "$CM3_INSTALL"/lib/*.so* "$CM3_INSTALL"/lib/*.dylib "$WORK/ex_frame/$CM3_TARGET/exframetest"; do
    [ -f "$p" ] && [ ! -L "$p" ] || continue
    file "$p" 2>/dev/null | grep -qE 'ELF|Mach-O' || continue
    n=$((n + 1))
    rt=$(cxxrt "$p")
    [ -n "$rt" ] && { bad=$((bad + 1)); [ $bad -le 5 ] && echo "$p: $rt"; }
  done
  echo "programs and libraries: $n, linking a C++ runtime: $bad"
  [ "$n" -gt 1 ] && [ "$bad" -eq 0 ] || fail "programs or libraries link a C++ runtime (or none was found)"
fi

log "MSIRToC coverage (runtime and tests)"
echo "units lowered: $(grep -c ' lowered$' "$LOGF")"
nfb=$(grep -c ' fallback:' "$LOGF")
echo "units fallen back: $nfb"
grep ' fallback:' "$LOGF" | sed 's/^msir-c: [^ ]* //' | sort | uniq -c | sort -rn | head -30
if [ "$MSIRC" = @M3msircstrict ] && [ "$nfb" -ne 0 ]; then
  fail "units fell back under @M3msircstrict"
fi
exit $status
