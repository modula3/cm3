#!/usr/bin/env bash
# Check that m3linker rejects units of the other exception-handling model.
#
# Run after a full upgrade, with the installed cm3 first on PATH, on an
# ex_stack target (AMD64_LINUX, AMD64_DARWIN, ARM64_DARWIN, ...).  It builds
# a small library and program in a scratch directory and ships nothing.
#
# Units compiled for ex_frame (setjmp/longjmp) cannot be linked with units
# compiled for ex_stack (C++ EH).  cm3 records the model as an "H" line in
# every link file (.m3x), and m3linker rejects a link file of the other
# model.  The installed libraries are ex_stack, so an ex_frame build is made
# with a cm3.cfg that includes the installed one and turns the walker off,
# and a library "built for ex_frame" is made by editing its link file.
#
# Steps (see the design note on the PR):
#   1. a library recorded as ex_frame, a program for ex_stack: error naming it
#   2. a library for ex_stack, a program for ex_frame: error, nothing linked
#      (the first link file read, m3core's or the library's, is named)
#   3. a program for ex_frame against the installed m3core: error naming it
#   4. a package's own link file of the other model: recompiled, and it builds
#   5. a config asking for the walker with a back end other than C: error
#   6. a link file with no H line (from an older cm3): accepted, it links
set -u -o pipefail

cm3=$(command -v cm3) || { echo "cm3 not on PATH"; exit 2; }
cfg=$(dirname "$cm3")/cm3.cfg
[ -f "$cfg" ] || { echo "no $cfg"; exit 2; }
target=$(cm3 -version | sed -n 's/^ *target: *//p')
[ -n "$target" ] || { echo "cannot tell the target from cm3 -version"; exit 2; }

W=$(mktemp -d "${TMPDIR:-/tmp}/eh-model-mix.XXXXXX")
trap 'rm -rf "$W"' EXIT
fail=0
pass () { echo "PASS: $1"; }
bad () { echo "FAIL: $1"; fail=1; }

# The library ehl and the program ehp; ehp finds ehl through m3overrides.
mkdir -p "$W/ehl/src" "$W/ehp/src"
cat > "$W/ehl/src/EhL.i3" <<'M3'
INTERFACE EhL;
EXCEPTION E;
PROCEDURE Raise () RAISES {E};
END EhL.
M3
cat > "$W/ehl/src/EhL.m3" <<'M3'
MODULE EhL;
PROCEDURE Raise () RAISES {E} = BEGIN RAISE E END Raise;
BEGIN END EhL.
M3
printf 'import("m3core")\nModule("EhL")\nlibrary("ehl")\n' > "$W/ehl/src/m3makefile"
cat > "$W/ehp/src/Main.m3" <<'M3'
MODULE Main;
IMPORT EhL;
VAR caught := FALSE;
BEGIN
  TRY EhL.Raise () EXCEPT EhL.E => caught := TRUE END;
  <*ASSERT caught*>
END Main.
M3
printf 'import("m3core")\nimport("ehl")\nimplementation("Main")\nbuild_standalone()\nprogram("ehp")\n' > "$W/ehp/src/m3makefile"
printf 'override("ehl", "%s")\n' "$W" > "$W/ehp/src/m3overrides"

# cm3 reads a cm3.cfg in the current directory before the installed one.
# frame.cfg is the installed config with the walker off (ex_frame);
# badback.cfg asks for the walker with a back end other than C.
printf 'include("%s")\nM3_USE_STACK_WALKER = FALSE\n' "$cfg" > "$W/frame.cfg"
printf 'include("%s")\nM3_USE_STACK_WALKER = TRUE\nM3_BACKEND_MODE = "ExternalAssembly"\n' "$cfg" > "$W/badback.cfg"

build () {  # build <package dir> <cfg or ""> <log>; returns cm3's status
  local d=$1 c=$2 log=$3
  rm -f "$d/cm3.cfg"; [ -n "$c" ] && cp "$c" "$d/cm3.cfg"
  (cd "$d" && cm3 -build -override) > "$log" 2>&1
}
m3x () { echo "$W/ehl/$target/libehl.m3x"; }
set_h () {  # set_h <model or "">: rewrite (or drop) the library's H line
  local f; f=$(m3x)
  grep -v '^H ' "$f" > "$f.new"
  if [ -n "$1" ]; then { head -1 "$f.new"; echo "H $1"; tail -n +2 "$f.new"; } > "$f"; else mv "$f.new" "$f"; fi
  rm -f "$f.new"
}
clean_p () { rm -rf "$W/ehp/$target"; }

# The library, for ex_stack like the installation, and its record.
if build "$W/ehl" "" "$W/l0.log" && grep -qx 'H ex_stack' "$(m3x)"; then
  pass "0. library built for ex_stack, its link file says H ex_stack"
else
  bad "0. library build or its H record"; cat "$W/l0.log"; exit 1
fi

# 1. library recorded as ex_frame, program for ex_stack
set_h ex_frame; clean_p
if build "$W/ehp" "" "$W/p1.log"; then bad "1. linked a library recorded as ex_frame"
elif grep -q "Compiling for ex_stack, but linking to ex_frame: .*ehl" "$W/p1.log"; then pass "1. $(grep -m1 'Compiling for' "$W/p1.log")"
else bad "1. failed without the message"; cat "$W/p1.log"; fi
set_h ex_stack

# 2. library for ex_stack, program for ex_frame
clean_p
if build "$W/ehp" "$W/frame.cfg" "$W/p2.log"; then bad "2. an ex_frame program linked with ex_stack libraries"
elif grep -q "Compiling for ex_frame, but linking to ex_stack" "$W/p2.log"; then pass "2. $(grep -m1 'Compiling for' "$W/p2.log")"
else bad "2. failed without the message"; cat "$W/p2.log"; fi

# 3. program for ex_frame against the installed m3core
clean_p
if build "$W/ehp" "$W/frame.cfg" "$W/p3.log"; then bad "3. linked against an ex_stack m3core"
elif grep -q "Compiling for ex_frame, but linking to ex_stack: .*m3core" "$W/p3.log"; then pass "3. $(grep -m1 'm3core' "$W/p3.log")"
else bad "3. no message naming m3core"; cat "$W/p3.log"; fi

# 4. the library's own link file says ex_frame; rebuilding for ex_stack
#    recompiles it and succeeds
set_h ex_frame
if build "$W/ehl" "" "$W/l4.log" && grep -q "Recompiling for ex_stack, previously ex_frame." "$W/l4.log" \
   && grep -qx 'H ex_stack' "$(m3x)"; then pass "4. $(grep -m1 'Recompiling' "$W/l4.log"), and it built"
else bad "4. own link file of the other model"; cat "$W/l4.log"; fi

# 5. walker with a back end other than C
if build "$W/ehl" "$W/badback.cfg" "$W/l5.log"; then bad "5. accepted the walker with ExternalAssembly"
elif grep -q 'M3_USE_STACK_WALKER.*needs the C back end' "$W/l5.log"; then pass "5. $(grep -m1 'M3_USE_STACK_WALKER' "$W/l5.log" | cut -c1-160)..."
else bad "5. failed without the message"; cat "$W/l5.log"; fi
rm -f "$W/ehl/cm3.cfg"

# 6. a link file with no H line is accepted, and the program runs
build "$W/ehl" "" "$W/l6.log" >/dev/null; set_h ""; clean_p
if build "$W/ehp" "" "$W/p6.log" && "$W/ehp/$target/ehp"; then pass "6. no H line: accepted, linked and ran"
else bad "6. a link file without H"; cat "$W/p6.log"; fi

exit $fail
