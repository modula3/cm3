# A history of CM3

Critical Mass Modula-3 (CM3) is the descendant of the first Modula-3
compiler, written at Digital Equipment Corporation's Systems Research Center
(DEC SRC) in 1989. This document traces how the code in this repository came
to be here: the language's design at DEC SRC and Olivetti, SRC Modula-3,
Critical Mass, Inc., the Polytechnique Montréal distribution, elego Software
Solutions' stewardship, and the open project on GitHub.

For the period before this repository, the main source is the Computer
History Museum's [Modula-3 collection](https://softwarepreservation.computerhistory.org/modula3/),
edited by Paul McJones, which holds the papers, release archives and
recollections cited below. Where sources disagree, both readings are given.

## The language (1986–1991)

Modula-3 grew out of Modula-2+, the extended Modula-2 (with threads, garbage
collection and exceptions, drawing on Xerox PARC's Mesa and Cedar) that DEC
SRC developed from 1984 to 1986 and used to build its Topaz system. On
6 November 1986 Maurice Wilkes wrote to Niklaus Wirth proposing that
Modula-2+ be revised and standardized as a successor to Modula-2; Wirth gave
the project his blessing.

The design was a joint project of DEC SRC and the Olivetti Research Center
(Olivetti Research California). The language was designed by
Luca Cardelli, Jim Donahue, Mick Jordan, Bill Kalsow and Greg Nelson; the
report was written by Lucille Glassman and Greg Nelson. Milestones:

- **August 1988:** the *Modula-3 Report* (SRC Research Report 31, also
  Olivetti Report ORC-1).
- **November 1989:** the revised report (SRC Research Report 52), reflecting
  the first implementations' experience.
- **December 1990:** the "twelve changes" (generics, IEEE floating-point
  interfaces and others), edited by Greg Nelson.
- **1991:** *Systems Programming with Modula-3* (Greg Nelson, editor,
  Prentice Hall), the final language definition.

## Olivetti Modula-3 (1989–1991)

The Olivetti Research Center built the first independent implementation, by
Mick Jordan, Trevor Morris, David Chase, Steve Glassman and Marion
Sturtevant. It was built on a general abstract syntax tree representation,
M3AST, generated C, and included a pre-linker and a pickle stub generator. It
was first released publicly in October 1989.

The lab closed abruptly in February 1991. Mick Jordan and Steve Glassman moved
to DEC SRC, and Jordan brought the AST toolkit with him: it became **m3tk**,
distributed with SRC Modula-3 from release 2.11 and still in this tree as
`m3-tools/m3tk`. The Olivetti compiler itself was used inside Olivetti for a
time and then died out.

## SRC Modula-3 (1989–1996)

SRC Modula-3 was implemented by Bill Kalsow and Eric Muller, bootstrapped
from SRC's Modula-2+ compiler. Bill Kalsow's
[history of the compiler](https://softwarepreservation.computerhistory.org/modula3/doc/Kalsow-History_of_SRC_M3_Compiler.html)
describes its design.

- **December 1989:** first public release (1.x). The compiler generated C.
- **2.x (1992–1993):** the twelve language changes; FormsVBT and the Zeus
  animation system (2.11, January 1993), which included Olivetti's m3tk.
- **3.x:** a native-code back end built on GCC (`m3cc`, chiefly
  Eric Muller's work), with M3CG as the interface between the front end and
  the back ends; the debugger `m3gdb`; the build tool `m3build`; the
  OS-independent libm3 interfaces; Network Objects and Obliq; ports to
  Windows NT, Linux and many Unix systems.
- **3.6 (1996):** the last release from DEC SRC (sources give early 1996
  and September 1996), with minor changes to 3.5.3 (June 1995).

Bill Kalsow left SRC in July 1995, and compiler development there moved to
maintenance. Except for Olivetti's compiler and the GNU Modula-3 project at
UMass Amherst (below), every later Modula-3 compiler and distribution was based on the
SRC code base. Much of this repository is still SRC's: the front end
(`m3-sys/m3front`), the M3CG interface, `m3cc`, `m3gdb`, the runtime and
libm3, Trestle and the user-interface toolkits under `m3-ui`, Network Objects
(`m3-comm`), Obliq (`m3-obliq`), Juno-2, and the Simplify prover under `ESC`.
`COPYRIGHT-DEC` is SRC's license.

## GNU Modula-3 at UMass Amherst (1990–1993)

At the University of Massachusetts Amherst, Eliot Moss, Rick Hudson, Amer
Diwan and Antony Hosking set out in 1990 to build a Modula-3 compiler on the
GNU C compiler: portable, producing native code competitive with a first-rate
C compiler, and a base for research on persistence, distributed objects and
garbage collection. When they began, SRC's compiler generated C. By 1993 SRC
had its own native compiler on the GCC back end, and in October 1993 Rick
Hudson wrote to SRC that the Modula-3 community would be better served by one
compiler. The UMass group would instead fold its work into GCC and SRC
Modula-3: its exception-handling design (then being folded into the GCC back
end as language-independent exception handling), its garbage collection and
persistence work, and its two-pass front end. The project's papers on
compiler support for persistence (Hosking and Moss, 1990 and 1991) are the
beginning of Persistent Modula-3 (below). The group's later work used SRC
Modula-3: Amer Diwan's thesis on the performance of modern programming
languages (Diwan 1996) and type-based alias analysis (Diwan, McKinley and
Moss 1998) measured and optimized Modula-3 programs.

## Critical Mass, Inc. (1995–c. 2000)

Farshad Nayeri and Lauren Schmitt founded Critical Mass, Inc. in Cambridge,
Massachusetts, encouraged by Geoff Wyant. In August 1995 they visited DEC SRC
with a proposal to build products on SRC Modula-3, and early in 1996 Nayeri
recruited Bill Kalsow.

Critical Mass's compiler, **CM3**, reworked SRC Modula-3. Version 4.0 replaced
`m3build` with `cm3`, an integrated builder and compiler configured by Quake
(`cm3.cfg`), so that simple programs need no `m3makefile`; 4.1 added shared
libraries on eight platforms and incremental garbage collection on NT386,
ALPHA_OSF and LINUXELF. It was sold with **Reactor**, a web-based
development environment for Modula-3, distributed on CD-ROM (4.0 in May 1996,
4.1 in December 1996). Kalsow also wrote a
clean-room Java virtual machine in Modula-3.

By 1998 Critical Mass had stopped active development of Modula-3. It then
released CM3 as open source; the Computer History Museum gives both 2000 and
2001 for this, and this repository's history begins in January 2001 with the
CM3 4.1 and 5.1 sources. `COPYRIGHT-CMASS` is Critical Mass's license, and
the compiler still carries the company's name.

## Polytechnique Montréal: PM3 (and EZM3)

After SRC's last release, Michel Dagenais at Polytechnique Montréal, who
maintained the comp.lang.modula3 FAQ from 1993 to 2002, led a new
distribution, **PM3**, based on SRC Modula-3 3.6 with enhancements by Louis
Dubeau, Jérôme Collin and Michel Dagenais. It added a Linux ELF code
generator, a compilation server and fast code generator, Windows support
through Cygwin, CVS version control, and automated weekly releases (PM3 1.1.15
is dated 5 September 2000).

John D. Polstra's **EZM3**, derived from PM3, was a smaller distribution for
people who wanted to build his CVSup tool, which was written in Modula-3
(versions 1.0 to 1.2).

**Persistent Modula-3** grew out of the UMass work: a language definition by
Antony Hosking and Eliot Moss (1996) and storage in UMass's Mneme object store,
with John Ridgway. At Purdue University, Antony Hosking's Persistent
Programming Systems Group then built it on PM3, under the same name: transparent
orthogonal persistence for heap-allocated Modula-3 objects of any type, stored
by a transactional page server (GRAS3) that several clients can use
concurrently. Its design and performance are described in Hosking and Chen
(VLDB 1999), and its extension of Bartlett's mostly-copying collector to
decide persistence by reachability in Hosking and Chen (OOPSLA 1999). Its
beta releases (0.1.x, 1999) were based on PM3 1.1.13, with
enhancements by Antony Hosking and Jiawan Chen; release 1.1.15 (November 2001),
the first non-beta, was based on PM3 1.1.15 merged with the public release of
CM3, with work by Antony Hosking, Jiawan Chen and Adam Welc. Its sources are
still on Purdue's FTP server, under `ftp://ftp.cs.purdue.edu/pub/hosking/m3/old`.
From 2003 to 2005 the persistence work was merged into the PM3 repository
(`database/persistence`, with Berkeley DB as a storage engine). It also relied
on page protection, to fault persistent pages in.

Dagenais gave up Modula-3 in 2002. In March 2002 he handed the PM3 repository
to elego, which set it up on its own server for PM3's remaining developers,
Antony Hosking and John Polstra; Olaf Wagner hoped to integrate PM3 and CM3
over the following years. The Polytechnique server was then shut down. Some PM3 packages came into CM3 later: `m3-libs/sgml`
was imported from PM3 by Darko Volaric in July 2003.

## elego Software Solutions (2001–c. 2012)

elego Software Solutions GmbH in Berlin, led by Olaf Wagner, took over CM3's
development and support after Critical Mass opened the sources, and provided
its website, repositories, continuous integration and bug tracking. This
repository's history starts in elego's CVS repository on 13 January 2001;
Dragiša Durić's conversion of that repository with cvs2svn preserved it, and
it has been kept through the move to Git.

- **CM3 5.1 (2001):** the first open-source release. Its notes list FreeBSD
  and LINUXLIBC6 platforms, 64-bit arithmetic, mapping of runtime errors to
  exceptions, dynamically loadable modules, and Unicode support (TEXT as an
  object holding 8- and 16-bit characters). Much of this was Critical Mass's
  work, released for the first time: by 1999 its CM3 already had 64-bit
  integers, wide characters and text, and runtime faults as exceptions.
- **5.2 to 5.4 (2003–2006):** releases tagged `release_CM3_5_2_0` to
  `release_CM3_5_4_0`.
- **LONGINT (2007):** a 64-bit integer type on every target, after several
  years of discussion of 64-bit support, from Rodney Bates's proposals of 2003
  to his "nonnative 64-bit" proposal of October 2006, with Henning
  Thielemann, Mika Nyström, Darko Volaric and Antony Hosking.
- **CM3-IDE (2008):** Critical Mass's Reactor, open-sourced in June 2008 and
  renamed CM3-IDE (`m3-sys/cm3ide`).
- **5.8 (2009–2010):** release candidates from 2009, and 5.8.6 in July 2010
  with prebuilt binaries for many platforms.

elego also hosted modula3.org, opencm3.net and the m3devel mailing list.

In this period the garbage collector moved from page protection to barriers
compiled into the code. SRC Modula-3's collector is an adaptation of Joel
Bartlett's mostly-copying collector, which compacts the heap although the
stacks hold ambiguous roots ([Bartlett 1988](https://bitsavers.org/pdf/dec/tech_reports/WRL-88-2.pdf)); John DeTreville made it
incremental, generational and VM-synchronized. That incremental and
generational collection used virtual-memory protection: a per-platform `RTHeapDep` protected heap pages and
a fault handler unprotected them, so every system call that might touch a
protected page needed a wrapper (in CM3, the `m3gc-enhanced` library). PM3
kept that design. In May 2005 Antony Hosking added compiler support for
incremental and generational collection without VM primitives (`9fa1099d44`):
the compiler emits a read barrier when it loads a traced reference and a write
barrier when it stores one, and the runtime tracks the pages' state without
asking the operating system. A few weeks later the grey and dirty state moved
into each object's header (`943ac04eea`), with performance as good as the VM
version. The
motivation was native threads on multiprocessors, where a VM-synchronized
incremental collector must stop every other thread while it cleans grey pages.
The resulting collector, mostly concurrent and needing only POSIX thread
primitives, is described in Antony Hosking's ISMM 2006 paper, [*Portable,
Mostly-Concurrent, Mostly-Copying Garbage Collection for
Multi-Processors*](https://dl.acm.org/doi/10.1145/1133956.1133963).
The barriers became the default in June 2006 (`5dc472c302`), and the
VM-synchronized collector, `m3gc-simple`, `m3gc-enhanced` and the per-target
`RTHeapDep.c` were removed in June 2007 (`366c51efc9`).

Over the same years the thread library moved to native POSIX threads. Dragiša
Durić had ported the threads subsystem to Linux's NPTL early in 2005 (part of
it came in through `d7853798b7`); Antony Hosking's pthreads implementation
followed in June 2005 (`76765f60f7`, based on the Windows thread library),
first on Mac OS X and then on Linux and Solaris. In 2007 it was reworked so
that every Modula-3 `MUTEX` and `Condition` is a pthread mutex and condition
variable, following Dragiša Durić's comments and suggestions (`2fe45884a9`),
and he later fixed a bug in how threads are stopped for collection
(`a37f3f9b71`, 2012).

The Caltech packages (`caltech-parser`, `caltech-other`, from the California
Institute of Technology) were added in 2001. After more than
a decade, elego ended its Modula-3 projects, and could no longer justify
dedicated support.

## The open project on GitHub (2013–)

The `modula3/cm3` repository on GitHub dates from April 2013: Antony Hosking
moved the cm3 and pm3 repositories there from elego's CVS. Work has
continued there since, with releases:

- **d5.10.0 (2016)**, then **d5.11** (2021–2025): ports to ARM64 macOS,
  RISC-V, Haiku, Cygwin and 64-bit Windows, built on the C back end below;
  bootstraps built with CMake.
- **d5.12 (2026):** d5.12.0 in the spring, then d5.12.1 and d5.12.2 in
  November: C++ zero-cost exception handling (`ex_stack`) on AMD64_LINUX,
  AMD64_NT and macOS, 128-bit EXTENDED on AMD64_LINUX, integer overflow that
  wraps on every back end, continuous integration of every target with the
  m3tests suite, and releases installed from their own bootstraps before
  publication.
- Mika Nyström added a Scheme interpreter and Modula-3/Scheme interoperation
  (`m3-scheme`) in 2019.

The C back end is Jay Krell's work. He began it in August 2010
(`8ac9471167`) to free CM3 from its own GCC: the `m3cc` back end meant
merging each new GCC release, chasing errors in the trees it built, and
following the GCC forks some platforms (Apple, OpenBSD) maintain. Generating C
instead would give portability to any system with a C compiler, the host
compiler's optimizations (link-time optimization among them), debugging with
an unmodified gdb, C++ exception handling where the target has it, and "a
portable distribution format -- just C source". `M3C`, in `m3-sys/m3back`,
translates the M3CG intermediate form into C, compiled as C++. Most of it was
written in 2012–2013 and 2021–2022; in February 2022 every target moved to it
in the build scripts (#980), and it now produces the bootstraps: each
release's `cm3-boot` archive is the compiler pre-translated to C++, built with
CMake on the target. It made the recent ports possible, and C++ exception
handling (`ex_stack`) is built on it.

Work under way includes MSIR, a typed SSA intermediate representation between
the front end and the back ends, with an LLVM back end (see `MSIR-design.md`
on the `msir` branch).

Release numbers have the form d5.*series*.*point*: 5 continues the CM3 5.x
line, whose last release in elego's era was 5.8.6. A new series marks a
release whose compiled units cannot be linked with the previous series', as
d5.12.0 did when it brought `ex_stack`; the point number marks maintenance
releases within a series. The `d` prefix has marked every release since d5.10.0. The plan
(December 2026) is d5.13.0 for the first release with MSIR on master, which
needs every library rebuilt, and 6.0.0 when the LLVM back end through MSIR
becomes the preferred back end on the main targets.

The commit history records the people who carried CM3 through these years,
among them Olaf Wagner, Dragiša Durić, Henning Thielemann, Antony Hosking,
Jay Krell, Randy Coleburn, Rodney Bates, Mika Nyström, Peter McKinna and Eric
Sessoms, and many others; `git shortlog -sn` lists them all.

## Sources

- Paul McJones (editor), [Modula-3 collection](https://softwarepreservation.computerhistory.org/modula3/),
  Software Preservation Group, Computer History Museum.
- Bill Kalsow, [History of the SRC Modula-3 compiler](https://softwarepreservation.computerhistory.org/modula3/doc/Kalsow-History_of_SRC_M3_Compiler.html).
- [PM3 history](https://softwarepreservation.computerhistory.org/modula3/archive/PolyMTL/pm3-1.1.15/intro/src/history.html),
  Polytechnique Montréal.
- Michel Dagenais, *Modula-3 FAQ* (comp.lang.modula3, last updated January 2002).
- Amer Suleman Diwan, *Understanding and Improving the Performance of Modern
  Programming Languages*, PhD thesis, University of Massachusetts Amherst,
  October 1996.
- Amer Diwan, Kathryn S. McKinley and J. Eliot B. Moss, [*Type-Based Alias
  Analysis*](https://doi.org/10.1145/277650.277670), Proceedings of the ACM
  SIGPLAN 1998 Conference on Programming Language Design and Implementation
  (PLDI '98), Montréal, June 1998, pp. 106–117, ACM.
- Antony L. Hosking and Jiawan Chen, [*PM3: An Orthogonally Persistent Systems
  Programming Language – Design, Implementation, Performance*](http://www.vldb.org/conf/1999/P55.pdf),
  Proceedings of the 25th International Conference on Very Large Data Bases
  (VLDB '99), Edinburgh, September 1999, pp. 587–598.
- Antony L. Hosking and Jiawan Chen, [*Mostly-Copying Reachability-Based
  Orthogonal Persistence*](https://doi.org/10.1145/320384.320427),
  Proceedings of the ACM Conference on Object-Oriented Programming, Systems,
  Languages, and Applications (OOPSLA '99), November 1999, ACM.
- Joel F. Bartlett, [*Compacting Garbage Collection with Ambiguous Roots*](https://bitsavers.org/pdf/dec/tech_reports/WRL-88-2.pdf),
  WRL Research Report 88/2, Digital Equipment Corporation Western Research
  Laboratory, February 1988.
- Antony L. Hosking, [*Portable, Mostly-Concurrent, Mostly-Copying Garbage
  Collection for Multi-Processors*](https://dl.acm.org/doi/10.1145/1133956.1133963),
  Proceedings of the 5th International Symposium on Memory Management
  (ISMM '06), Ottawa, June 2006, pp. 40–51, ACM.
- Correspondence of the UMass Modula-3 group (1990–1993) and of the Modula-3
  maintainers (1999–2006), in Antony Hosking's files.
- In this repository: `docs/help/cm3/history.html` (release notes from SRC
  1.x to CM3 5.x), `docs/reference/complete/html/1_1History.html`, the
  `COPYRIGHT-*` files, and the Git history and tags.
