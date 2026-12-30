#!/usr/bin/env bash
# S390X_LINUX through MSIRObj (MSIRToLLVM, ex_stack), cross-compiled on an
# AMD64_LINUX host and run under qemu-user (MSIR-design O23).
#
# Starts from an installed AMD64_LINUX cm3 (a bootstrap release) at
# $CM3_INSTALL with $CM3_INSTALL/bin on PATH.  Run from the repository root.
# Needs LLVM's llc and opt (the version msir.yml pins), the s390x cross
# toolchain (s390x-linux-gnu-gcc, -g++; Debian/Ubuntu g++-s390x-linux-gnu,
# which brings the s390x libc under /usr/s390x-linux-gnu), and qemu-user
# registered with binfmt_misc for s390x with the F flag (qemu-user-static,
# or docker/setup-qemu-action), so that an s390x program runs when executed.
#
#   Host     concierge upgrade with the C backend: an AMD64_LINUX cm3 from
#            this tree (its MSIRToLLVM included).
#   Target   a cross configuration for S390X_LINUX in MSIRObj mode (whose
#            configuration then asks for ex_stack), m3core, libm3, tcp and
#            patternmatching built and shipped through it.
#   Tests    m3tests through it, the programs run under qemu-user, judged
#            against known-failures/S390X_LINUX-msir-qemu.
#
# Environment: CM3_INSTALL; optional WORK (scratch, default ../s390x-qemu),
# SHARDS (m3tests shards, default nproc).  Exit status non-zero if a build
# fails or m3tests has a failure not on the list.

set -euo pipefail

: "${CM3_INSTALL:?}"
ROOT=$(pwd)
WORK=${WORK:-$ROOT/../s390x-qemu}
SHARDS=${SHARDS:-$(nproc)}
X=$WORK/xinst
mkdir -p "$WORK/xbin"
el() { echo "$(( $(date +%s) - $1 )) s"; }

t=$(date +%s)
python3 scripts/concierge.py upgrade --backend c > "$WORK/upgrade.log" 2>&1 ||
  { echo "host upgrade FAILED"; tail -40 "$WORK/upgrade.log"; exit 1; }
echo "host compiler: $(cm3 -version 2>&1 | head -1) ($(el $t))"

# The configuration's tools by their plain names: SYSTEM_CC "gcc", the link
# through SYSTEM_CXXXC "g++", the assembler "as".
for x in gcc g++ as ar ranlib ld nm; do
  ln -sf "$(command -v s390x-linux-gnu-$x)" "$WORK/xbin/$x"
done
export PATH=$WORK/xbin:$PATH
export QEMU_LD_PREFIX=${QEMU_LD_PREFIX:-/usr/s390x-linux-gnu}

rm -rf "$X"; mkdir -p "$X/bin"
cp -r "$ROOT/m3-sys/cminstall/src/config" "$X/bin/config"
cat > "$X/bin/cm3.cfg" <<CFG
if not defined("SL") SL = "/" end
HOST = "AMD64_LINUX"
TARGET = "S390X_LINUX"
M3_BACKEND_MODE = "MSIRObj"
LD_PREF = ""
INSTALL_ROOT = "$X"
include("$X/bin/config/S390X_LINUX")
CFG
export M3CONFIG=$X/bin/cm3.cfg

for p in m3-libs/m3core m3-libs/libm3 m3-comm/tcp m3-libs/patternmatching; do
  t=$(date +%s)
  log=$WORK/lib-$(basename $p).log
  (cd "$ROOT/$p" && rm -rf S390X_LINUX && cm3 -build && cm3 -ship) > "$log" 2>&1 ||
    { echo "$p FAILED"; tail -40 "$log"; exit 1; }
  echo "$p for S390X_LINUX (MSIRObj): ok ($(el $t))"
done
ls "$ROOT/m3-libs/m3core/S390X_LINUX" | grep -E '^RTEx(Stack|Frame)\.m3\.o$|^RTStackC\.o$' | tr '\n' ' '
echo

t=$(date +%s)
cd "$ROOT/m3-sys/m3tests"
rm -f m3tests-results.xml
python3 ../../scripts/m3tests-shard.py -j "$SHARDS" > "$WORK/m3tests.log" 2>&1 || true
[ -f m3tests-results.xml ] || { echo "m3tests: no results"; tail -40 "$WORK/m3tests.log"; exit 1; }
echo "m3tests ($(el $t)):"
python3 check-results.py m3tests-results.xml known-failures/S390X_LINUX-msir-qemu
