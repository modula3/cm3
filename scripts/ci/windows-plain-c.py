#!/usr/bin/env python3
"""Check that a Windows build whose C is plain C has no C++ in it.

Run after a full upgrade, with the installed cm3 first on PATH, on a
Windows build whose C is MSIRToC's plain C (MSIR-design O24 step 7c):
ex_seh (AMD64_NT or ARM64_NT with M3_EX_SEH), ex_frame with MSIRToC
strictly (I386_NT with M3_EX_FRAME and -DM3_MSIRC, given here as an
argument, passed to cm3), or AMD64_MINGW (M3_MSIRC in its configuration).
Visual C++'s environment (cl, dumpbin) for the first two, MSYS2's (gcc,
objdump) for MinGW.

  1. A small program (TRY EXCEPT, TRY FINALLY, RAISE) builds, and every C
     file of it, the generated main program's included, is .c, none .cpp.
  2. The C compiler compiles them as C: cl as C11, -std:c11 on its command
     line, and none of -EHs, -EHsc, -TP (C++ exception handling, compiling
     as C++); MinGW's gcc, not g++, and without -xc++.
  3. The program runs and exits 0.
  4. Neither it nor any .exe or .dll of the installation imports the C++
     runtime: under Visual C++ no MSVCP*.dll or CONCRT*.dll, and no C++
     exception-handling entry (__CxxFrameHandler*, _CxxThrowException)
     from VCRUNTIME; under MinGW no libstdc++ and no __cxa_* or
     __gxx_personality_* entry.

Exit status: 0 if every step passes, 1 if any fails, 2 if it cannot run.
"""

import glob
import os
import re
import shutil
import subprocess
import sys
import tempfile

failed = False


def ok(msg):
    print("PASS: " + msg)


def bad(msg, text=None):
    global failed
    failed = True
    print("FAIL: " + msg)
    if text:
        sys.stdout.write(text if text.endswith("\n") else text + "\n")


def write(path, text):
    with open(path, "w", encoding="utf-8", newline="") as f:
        f.write(text)


CXX_DLL = re.compile(r"\b(MSVCP\w*|CONCRT\w*|libstdc\+\+[-\w]*)\.dll\b", re.I)
CXX_SYM = re.compile(r"\b(__CxxFrameHandler\w*|_CxxThrowException"
                     r"|__cxa_\w+|__gxx_personality_\w+)\b")
mingw = False


def cxx_imports(path):
    """The C++ runtime DLLs and entries path imports, or None if dumpbin
    (objdump under MinGW) fails."""
    if mingw:
        command = ["objdump", "-p", path]
    else:
        command = ["dumpbin", "/nologo", "/imports", path]
    r = subprocess.run(command, capture_output=True, text=True,
                       errors="replace")
    if r.returncode != 0:
        return None
    return sorted(set(m.group(1) for m in CXX_DLL.finditer(r.stdout))
                  | set(m.group(1) for m in CXX_SYM.finditer(r.stdout)))


def main():
    cm3 = shutil.which("cm3")
    if cm3 is None:
        print("cm3 not on PATH")
        return 2
    version = subprocess.run([cm3, "-version"], capture_output=True,
                             text=True).stdout
    m = re.search(r"^\s*target:\s*(\S+)", version, re.M)
    if m is None:
        print("cannot tell the target from cm3 -version")
        return 2
    target = m.group(1)
    global mingw
    mingw = target.endswith("_MINGW")
    tool = "objdump" if mingw else "dumpbin"
    if shutil.which(tool) is None:
        print(tool + " not on PATH")
        return 2
    with tempfile.TemporaryDirectory(prefix="windows-plain-c.") as w:
        run(w, cm3, target, sys.argv[1:])
    install = os.path.dirname(os.path.dirname(cm3))
    images = [f for d in ("bin", "lib")
              for ext in ("exe", "dll")
              for f in glob.glob(os.path.join(install, d, "*." + ext))]
    dirty = []
    for f in images:
        x = cxx_imports(f)
        if x is None:
            bad("4. dumpbin failed on " + f)
        elif x:
            dirty.append("%s: %s" % (os.path.basename(f), " ".join(x)))
    if dirty:
        bad("4. the installation imports the C++ runtime", "\n".join(dirty))
    elif images:
        ok("4. none of the installation's %d .exe and .dll files imports "
           "the C++ runtime" % len(images))
    else:
        bad("4. no .exe or .dll in " + install)
    return 1 if failed else 0


def run(w, cm3, target, args):
    src = os.path.join(w, "src")
    os.makedirs(src)
    write(os.path.join(src, "Main.m3"),
          "MODULE Main;\n"
          "EXCEPTION E (INTEGER);\n"
          "VAR n := 0;\n"
          "PROCEDURE P (i: INTEGER) RAISES {E} =\n"
          "  BEGIN\n"
          "    TRY RAISE E (i) FINALLY INC (n) END\n"
          "  END P;\n"
          "BEGIN\n"
          "  TRY P (41) EXCEPT E (i) => INC (n, i) END;\n"
          "  <*ASSERT n = 42*>\n"
          "END Main.\n")
    write(os.path.join(src, "m3makefile"),
          'import("m3core")\nimplementation("Main")\nprogram("plainc")\n')
    log = os.path.join(w, "build.log")
    with open(log, "w") as out:
        r = subprocess.run([cm3, "-build", "-keep", "-commands"] + args,
                           cwd=src, stdout=out, stderr=subprocess.STDOUT)
    with open(log, encoding="utf-8", errors="replace") as f:
        text = f.read()
    if r.returncode != 0:
        bad("1. the program does not build", text)
        return
    build = os.path.join(w, target)
    cfiles = sorted(os.path.basename(f)
                    for f in glob.glob(os.path.join(build, "*.c")))
    cppfiles = sorted(os.path.basename(f)
                      for f in glob.glob(os.path.join(build, "*.cpp")))
    if cppfiles or "_m3main.c" not in cfiles:
        bad("1. C files: .c %s, .cpp %s" % (cfiles, cppfiles))
    else:
        ok("1. the program's C files are all .c: " + " ".join(cfiles))
    if mingw:
        cc = [l for l in text.splitlines()
              if re.search(r"(^|[\\/\s\"])[\w-]*(gcc|g\+\+)(\.exe)?\"?\s.*\s-c\s", l)]
    else:
        cc = [l for l in text.splitlines()
              if re.search(r"(^|[\\/\s\"])cl(\.exe)?\"?\s", l, re.I)]
    if not cc:
        bad("2. no C compiler command in the build's output", text)
    for line in cc:
        flags = line.split()
        if mingw:
            right = not re.search(r"g\+\+", flags[0]) and "-xc++" not in flags
        else:
            right = (not any(re.fullmatch(r"[-/](EHs\w*|TP)", f, re.I)
                             for f in flags)
                     and any(re.fullmatch(r"[-/]std:c11", f) for f in flags))
        if right:
            ok("2. " + line.strip())
        else:
            bad("2. not compiling plain C without C++ flags: " + line)
    exe = os.path.join(build, "plainc.exe")
    r = subprocess.run([exe], capture_output=True, text=True,
                       errors="replace")
    if r.returncode != 0:
        bad("3. the program exits %d" % r.returncode, r.stdout + r.stderr)
    else:
        ok("3. the program runs and exits 0")
    x = cxx_imports(exe)
    if x is None:
        bad("4. dumpbin failed on " + exe)
    elif x:
        bad("4. the program imports the C++ runtime: " + " ".join(x))
    else:
        ok("4. the program imports no C++ runtime")


if __name__ == "__main__":
    sys.exit(main())
