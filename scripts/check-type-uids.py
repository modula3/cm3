#!/usr/bin/env python3
"""Look for type UID collisions among the shared libraries of an installed cm3.

A type's UID is a 32-bit fold of its 64-bit fingerprint, and the runtime
identifies types by UID.  Two different types with one UID stop any program
that has both (RTType.NoteDuplicate: "Two different types have the same type
UID"), but only when such a program is run.  This looks at every typecell of
every unit of every library under INSTALL/lib and reports each UID that has
more than one fingerprint.

    check-type-uids.py INSTALL_ROOT

Each unit has a binder, UnitName_M3 or UnitName_I3, which called with 0
returns its RT0.ModuleInfo without initializing anything; the unit's
typecells hang off that.  Nothing of the Modula-3 runtime is started.

Exit status: 0 no collision, 1 a collision, 2 nothing could be examined.
"""
import ctypes, os, re, subprocess, sys

WORD = ctypes.sizeof(ctypes.c_void_p)
if WORD != 8:
    sys.exit("check-type-uids: 64-bit hosts only")

# RT0.ModuleInfo and RT0.Typecell, in words of the target (see RT0.i3).
MI_FILE, MI_TYPE_CELLS = 0, 1
TC_SELFID, TC_FP, TC_NAME, TC_NEXT = 1, 2, 10, 11

def word(addr, i):
    return ctypes.c_uint64.from_address(addr + i * WORD).value

def text(addr):
    return ctypes.string_at(addr).decode("latin-1") if addr else ""

def libraries(libdir):
    seen, out = set(), []
    for name in sorted(os.listdir(libdir)):
        if not re.match(r"lib.*\.(dylib|so)(\.[0-9.]+)?$", name):
            continue
        real = os.path.realpath(os.path.join(libdir, name))
        if real not in seen and os.path.isfile(real):
            seen.add(real); out.append(real)
    return out

def binders(lib):
    flags = ["-gU"] if sys.platform == "darwin" else ["-g", "--defined-only"]
    r = subprocess.run(["nm"] + flags + [lib], capture_output=True, text=True)
    names = []
    for line in r.stdout.splitlines():
        parts = line.split()
        if len(parts) >= 3 and parts[1] in "Tt":
            n = parts[2]
            if sys.platform == "darwin" and n.startswith("_"):
                n = n[1:]
            # A binder is Unit_M3 or Unit_I3.  Other procedures' names may
            # end so too, and called with 0 they would run: Unit__Proc, a
            # procedure of Unit (msir's body procedure, Unit__Unit_M3, which
            # the binder calls), and MSIRToLLVM's MSIR_InitGlobals_Unit_M3
            # and MSIR_InitTypeLinks_Unit_M3.  Those are not taken.
            if (re.match(r"[A-Za-z][A-Za-z0-9_]*_(M3|I3)$", n)
                    and "__" not in n and not n.startswith("MSIR_")):
                names.append(n)
    return names

def main():
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    libdir = os.path.join(sys.argv[1], "lib")
    libs = libraries(libdir)
    # Load them all first, so that each finds the others: repeat until no
    # more load (a library loads once those it needs are in).
    handles, why, pending = {}, {}, list(libs)
    while pending:
        still = []
        for lib in pending:
            try:
                handles[lib] = ctypes.CDLL(lib, mode=ctypes.RTLD_GLOBAL)
            except OSError as e:
                still.append(lib); why[lib] = str(e)
        if len(still) == len(pending):
            break
        pending = still
    skipped = [l for l in libs if l not in handles]

    types = {}      # uid -> {fingerprint -> (type name, unit, library)}
    n_units = n_cells = 0
    for lib, h in handles.items():
        for b in binders(lib):
            try:
                f = getattr(h, b)
            except AttributeError:
                continue
            f.restype = ctypes.c_void_p
            f.argtypes = [ctypes.c_long]
            info = f(0)
            if not info:
                continue
            n_units += 1
            unit = text(word(info, MI_FILE))
            cell, guard = word(info, MI_TYPE_CELLS), 0
            while cell and guard < 100000:
                guard += 1; n_cells += 1
                uid = word(cell, TC_SELFID) & 0xFFFFFFFF
                fp = word(cell, TC_FP)
                types.setdefault(uid, {}).setdefault(
                    fp, (text(word(cell, TC_NAME)), unit, os.path.basename(lib)))
                cell = word(cell, TC_NEXT)

    print(f"{len(handles)} libraries, {n_units} units, {n_cells} typecells, "
          f"{len(types)} type UIDs")
    for lib in skipped:
        reason = re.sub(r"^dlopen\([^)]*\): *", "", " ".join(why[lib].split()))
        print(f"  not loaded: {os.path.basename(lib)}: {reason[:160]}")
    if not n_cells:
        return 2
    bad = {u: f for u, f in types.items() if len(f) > 1}
    for uid in sorted(bad):
        print(f"type UID 16_{uid:08X} is shared by {len(bad[uid])} different types:")
        for fp, (name, unit, lib) in sorted(bad[uid].items()):
            print(f"    {name or '(unnamed)':28} {unit}  ({lib})  "
                  f"fingerprint 16_{fp:016X}")
    if bad:
        return 1
    print("no type UID is shared by different types")
    return 0

sys.exit(main())
