#!/usr/bin/env python3
"""Run m3tests in parallel shards and merge the results.

usage: m3tests-shard.py [-j N] [CM3 OPTIONS...]

Run from m3-sys/m3tests, in place of "cm3 -DHTML [CM3 OPTIONS...]".  N is
the number of shards (default: the number of CPUs).

The tests are split by their order in src/m3makefile: test k goes to shard
k mod N.  Each shard is a copy of m3-sys/m3tests beside it
(m3-sys/m3tests.sK, so that the relative paths in Test.common still hold)
whose src/m3makefile has the other shards' test calls commented out, and
each runs "cm3 -DHTML" on its own.  Before that, the m3tests package itself
is built here with no tests, because Test.common imports it from
m3-sys/m3tests, not from the shard.

The shards' JUnit results are merged into m3tests-results.xml here, as a
serial "cm3 -DHTML" would write it, so check-results.py works unchanged.
The shards' output is printed shard by shard when all are done, and the
copies are removed.  The exit status is the worst of the shards'.
"""

import os
import re
import shutil
import subprocess
import sys
import time

# Every test call in src/m3makefile, indented if it is inside an "if" (r024,
# POSIX only).
TESTCALL = re.compile(r"^\s*(p_test|c_test|e_test|r_test|x_test|build_flags_test"
                      r"|p_run_flags_test|mixed_portability_test)\s*\(")


def rewrite(src, dst, keep):
    """Copy the m3makefile src to dst, commenting out test call i unless keep(i)."""
    out, i = [], 0
    with open(src, newline="") as f:
        lines = f.read().split("\n")
    for line in lines:
        if TESTCALL.match(line):
            if not keep(i):
                line = "% (another shard) " + line
            i += 1
        out.append(line)
    with open(dst, "w", newline="") as f:
        f.write("\n".join(out))
    return i


def main():
    args = sys.argv[1:]
    n = os.cpu_count() or 2
    if len(args) >= 2 and args[0] == "-j":
        n = int(args[1])
        args = args[2:]
    here = os.getcwd()
    mk = os.path.join("src", "m3makefile")
    if not os.path.isfile(mk):
        sys.exit("m3tests-shard: run this in m3-sys/m3tests")
    cm3 = shutil.which("cm3") or "cm3"
    cmd = [cm3, "-DHTML"] + args
    parent, name = os.path.split(here)
    start = time.time()

    # The m3tests package, with no tests, where Test.common imports it from.
    orig = os.path.join(parent, name + ".m3makefile.orig")
    shutil.copyfile(mk, orig)
    try:
        total = rewrite(orig, mk, lambda i: False)
        r = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        if r.returncode != 0:
            sys.stdout.write(r.stdout.decode(errors="replace"))
            sys.exit(f"m3tests-shard: building the m3tests package failed ({r.returncode})")
    finally:
        shutil.copyfile(orig, mk)
        os.remove(orig)
    n = max(1, min(n, total))
    print(f"m3tests-shard: {total} tests in {n} shards", flush=True)

    shards = []
    for k in range(n):
        d = os.path.join(parent, f"{name}.s{k}")
        shutil.rmtree(d, ignore_errors=True)
        shutil.copytree(here, d, symlinks=True)
        rewrite(mk, os.path.join(d, mk), lambda i, k=k: i % n == k)
        try:
            os.remove(os.path.join(d, "m3tests-results.xml"))
        except OSError:
            pass
        log = open(os.path.join(parent, f"{name}.s{k}.log"), "wb")
        p = subprocess.Popen(cmd, cwd=d, stdout=log, stderr=subprocess.STDOUT)
        shards.append((k, d, log, p))

    status = 0
    pending = {k for k, _, _, _ in shards}
    while pending:
        for k, d, log, p in shards:
            if k in pending and p.poll() is not None:
                pending.discard(k)
                log.close()
                status = max(status, p.returncode)
                print(f"m3tests-shard: shard {k} done, exit {p.returncode}, "
                      f"{int(time.time() - start)} s", flush=True)
        time.sleep(1)

    cases, missing = [], []
    for k, d, log, p in shards:
        logname = os.path.join(parent, f"{name}.s{k}.log")
        print(f"\n===== m3tests-shard: shard {k} of {n} =====", flush=True)
        with open(logname, "rb") as f:
            sys.stdout.write(f.read().decode(errors="replace"))
        os.remove(logname)
        try:
            with open(os.path.join(d, "m3tests-results.xml"), errors="replace") as f:
                cases += re.findall(r"<testcase\b.*?</testcase>\s*", f.read(), re.S)
        except OSError:
            missing.append(k)
        shutil.rmtree(d, ignore_errors=True)

    errors = sum(1 for c in cases if re.search(r"<(failure|error)\b", c))
    with open("m3tests-results.xml", "w") as f:
        f.write(f'<testsuite name="m3tests" tests="{len(cases)}" errors="{errors}">\n')
        f.writelines(cases)
        f.write("</testsuite>\n")
    print(f"\nm3tests-shard: {len(cases)} tests, {errors} failed, in "
          f"{int(time.time() - start)} s with {n} shards", flush=True)
    if missing:
        print(f"m3tests-shard: NO RESULTS from shards {missing}", flush=True)
        status = max(status, 1)
    sys.exit(status)


if __name__ == "__main__":
    main()
