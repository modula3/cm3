#!/usr/bin/env python3
"""Check that m3linker rejects units of the other exception-handling model.

Run after a full upgrade, with the installed cm3 first on PATH, on an
ex_stack target, or on AMD64_NT under ex_seh (M3_EX_SEH set in the
environment, as for the build; "ex_stack" below then reads "ex_seh") (AMD64_LINUX with the C back end, AMD64_DARWIN,
ARM64_DARWIN, ARM64_NT, AMD64_NT with the C back end, ...).  It builds a small library and program in a scratch
directory and ships nothing.

Units compiled for ex_frame (setjmp/longjmp) cannot be linked with units
compiled for ex_stack (C++ EH).  cm3 records the model as an "H" line in
every link file (.m3x), and m3linker rejects a link file of the other model
(#1681).  The installed libraries are ex_stack, so an ex_frame build is made
with a cm3.cfg that includes the installed one and turns the walker off, and
a library "built for ex_frame" is made by editing its link file.

Steps:
  0. the library builds for ex_stack, and its link file says so
  1. a library recorded as ex_frame, a program for ex_stack: error naming it
  2. a library for ex_stack, a program for ex_frame: error, nothing linked
     (the first link file read, m3core's or the library's, is named)
  3. a program for ex_frame against the installed m3core: error naming it
  4. a package's own link file of the other model: recompiled, and it builds
  5. a config asking for the walker with a back end other than C: error
  6. a link file with no H line (from an older cm3): accepted, it links

Exit status: 0 if every step passes, 1 if any fails, 2 if it cannot run.
"""

import os
import re
import shutil
import subprocess
import sys
import tempfile

failed = False


def ok(msg):
    print("PASS: " + msg)


def bad(msg, log=None):
    global failed
    failed = True
    print("FAIL: " + msg)
    if log is not None:
        sys.stdout.write(read(log))


def read(path):
    with open(path, encoding="utf-8", errors="replace", newline="") as f:
        return f.read()


def write(path, text):
    with open(path, "w", encoding="utf-8", newline="") as f:
        f.write(text)


def first_line(log, pattern):
    """The first line of log matching pattern, or None."""
    for line in read(log).splitlines():
        if re.search(pattern, line):
            return line
    return None


def main():
    cm3 = shutil.which("cm3")
    if cm3 is None:
        print("cm3 not on PATH")
        return 2
    cfg = os.path.join(os.path.dirname(cm3), "cm3.cfg")
    if not os.path.isfile(cfg):
        print("no " + cfg)
        return 2
    version = subprocess.run([cm3, "-version"], capture_output=True,
                             text=True).stdout
    m = re.search(r"^\s*target:\s*(\S+)", version, re.M)
    if m is None:
        print("cannot tell the target from cm3 -version")
        return 2
    target = m.group(1)

    with tempfile.TemporaryDirectory(prefix="eh-model-mix.") as w:
        return run(w, cm3, cfg, target)


def run(w, cm3, cfg, target):
    # the installation's model: ex_seh where M3_EX_SEH selects it
    inst = "ex_seh" if os.environ.get("M3_EX_SEH") else "ex_stack"
    ehl = os.path.join(w, "ehl")
    ehp = os.path.join(w, "ehp")
    os.makedirs(os.path.join(ehl, "src"))
    os.makedirs(os.path.join(ehp, "src"))

    # The library ehl and the program ehp; ehp finds ehl through m3overrides.
    write(os.path.join(ehl, "src", "EhL.i3"),
          "INTERFACE EhL;\n"
          "EXCEPTION E;\n"
          "PROCEDURE Raise () RAISES {E};\n"
          "END EhL.\n")
    write(os.path.join(ehl, "src", "EhL.m3"),
          "MODULE EhL;\n"
          "PROCEDURE Raise () RAISES {E} = BEGIN RAISE E END Raise;\n"
          "BEGIN END EhL.\n")
    write(os.path.join(ehl, "src", "m3makefile"),
          'import("m3core")\nModule("EhL")\nlibrary("ehl")\n')
    write(os.path.join(ehp, "src", "Main.m3"),
          "MODULE Main;\n"
          "IMPORT EhL;\n"
          "VAR caught := FALSE;\n"
          "BEGIN\n"
          "  TRY EhL.Raise () EXCEPT EhL.E => caught := TRUE END;\n"
          "  <*ASSERT caught*>\n"
          "END Main.\n")
    write(os.path.join(ehp, "src", "m3makefile"),
          'import("m3core")\nimport("ehl")\nimplementation("Main")\n'
          'build_standalone()\nprogram("ehp")\n')
    write(os.path.join(ehp, "src", "m3overrides"),
          'override("ehl", "%s")\n' % w.replace("\\", "/"))

    # cm3 reads a cm3.cfg in the current directory before the installed
    # one.  frame.cfg is the installed config with the walker off
    # (ex_frame) and the C back end, which a config whose default back end
    # needs the walker (msir's MSIRObj) would otherwise refuse;
    # badback.cfg asks for the walker with a back end other than C.
    inc = cfg.replace("\\", "/")
    frame_cfg = os.path.join(w, "frame.cfg")
    badback_cfg = os.path.join(w, "badback.cfg")
    write(frame_cfg, 'include("%s")\nM3_USE_STACK_WALKER = FALSE\n'
          'M3_EX_SEH = FALSE\nM3_BACKEND_MODE = "C"\n' % inc)
    write(badback_cfg, 'include("%s")\nM3_USE_STACK_WALKER = TRUE\n'
          'M3_BACKEND_MODE = "ExternalAssembly"\n' % inc)

    def build(pkg, config, log):
        """Build pkg (with config as its cm3.cfg, if given); True if cm3
        succeeded.  The output goes to log."""
        local = os.path.join(pkg, "cm3.cfg")
        if os.path.exists(local):
            os.remove(local)
        if config:
            shutil.copy(config, local)
        with open(log, "w") as out:
            r = subprocess.run([cm3, "-build", "-override"], cwd=pkg,
                               stdout=out, stderr=subprocess.STDOUT)
        return r.returncode == 0

    def m3x():
        """The library's link file: libehl.m3x on POSIX, ehl.m3x on
        Windows."""
        for name in ("libehl.m3x", "ehl.m3x"):
            f = os.path.join(ehl, target, name)
            if os.path.exists(f):
                return f
        return os.path.join(ehl, target, "libehl.m3x")

    def h_line():
        for line in read(m3x()).splitlines():
            if line.startswith("H "):
                return line.rstrip()
        return None

    def set_h(model):
        """Rewrite the library's H line to model, or drop it if None."""
        lines = [l for l in read(m3x()).splitlines(True)
                 if not l.startswith("H ")]
        if model:
            eol = "\r\n" if lines and lines[0].endswith("\r\n") else "\n"
            lines.insert(1, "H %s%s" % (model, eol))
        write(m3x(), "".join(lines))

    def clean_p():
        shutil.rmtree(os.path.join(ehp, target), ignore_errors=True)

    def log(name):
        return os.path.join(w, name + ".log")

    # 0. The library, for ex_stack like the installation, and its record.
    if build(ehl, None, log("l0")) and h_line() == "H " + inst:
        ok("0. library built for %s, its link file says H %s" % (inst, inst))
    else:
        bad("0. library build or its H record (is this an %s target?)" % inst,
            log("l0"))
        return 1

    # 1. library recorded as ex_frame, program for ex_stack
    set_h("ex_frame")
    clean_p()
    if build(ehp, None, log("p1")):
        bad("1. linked a library recorded as ex_frame")
    else:
        line = first_line(log("p1"),
                          r"Compiling for %s, but linking to ex_frame: .*ehl" % inst)
        if line:
            ok("1. " + line.strip())
        else:
            bad("1. failed without the message", log("p1"))
    set_h(inst)

    # 1b. under ex_seh, a library recorded as ex_stack
    if inst == "ex_seh":
        set_h("ex_stack")
        clean_p()
        if build(ehp, None, log("p1b")):
            bad("1b. linked a library recorded as ex_stack")
        else:
            line = first_line(log("p1b"),
                              r"Compiling for ex_seh, but linking to ex_stack: .*ehl")
            if line:
                ok("1b. " + line.strip())
            else:
                bad("1b. failed without the message", log("p1b"))
        set_h(inst)

    # 2. library for ex_stack, program for ex_frame
    clean_p()
    if build(ehp, frame_cfg, log("p2")):
        bad("2. an ex_frame program linked with ex_stack libraries")
    else:
        line = first_line(log("p2"),
                          r"Compiling for ex_frame, but linking to %s" % inst)
        if line:
            ok("2. " + line.strip())
        else:
            bad("2. failed without the message", log("p2"))

    # 3. program for ex_frame against the installed m3core
    clean_p()
    if build(ehp, frame_cfg, log("p3")):
        bad("3. linked against an ex_stack m3core")
    else:
        line = first_line(log("p3"),
                          r"Compiling for ex_frame, but linking to %s: .*m3core" % inst)
        if line:
            ok("3. " + line.strip())
        else:
            bad("3. no message naming m3core", log("p3"))

    # 4. the library's own link file says ex_frame; rebuilding for ex_stack
    #    recompiles it and succeeds
    set_h("ex_frame")
    if (build(ehl, None, log("l4"))
            and first_line(log("l4"),
                           r"Recompiling for %s, previously ex_frame\." % inst)
            and h_line() == "H " + inst):
        ok("4. %s, and it built"
           % first_line(log("l4"), r"Recompiling").strip())
    else:
        bad("4. own link file of the other model", log("l4"))

    # 5. walker with a back end other than C
    if build(ehl, badback_cfg, log("l5")):
        bad("5. accepted the walker with ExternalAssembly")
    else:
        line = first_line(log("l5"),
                          r"M3_USE_STACK_WALKER.*needs the C back end")
        if line:
            ok("5. %s..." % line.strip()[:160])
        else:
            bad("5. failed without the message", log("l5"))

    # 6. a link file with no H line is accepted, and the program runs
    build(ehl, None, log("l6"))
    set_h(None)
    clean_p()
    exe = os.path.join(ehp, target, "ehp.exe" if os.name == "nt" else "ehp")
    if build(ehp, None, log("p6")) and subprocess.run([exe]).returncode == 0:
        ok("6. no H line: accepted, linked and ran")
    else:
        bad("6. a link file without H", log("p6"))

    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
