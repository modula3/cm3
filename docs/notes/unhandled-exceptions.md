# Unhandled exceptions, FINALLY and LOCK

## The rule

The language definition (2.3.7) makes it a checked runtime error to raise an
exception outside the dynamic scope of a handler for it.  `TRY FINALLY`
(2.3.8) and `LOCK` (2.3.19) are not handlers: they say what happens to an
exception that passes through them on its way to one.  So when nothing
handles `E`, the `RAISE E` itself is the error, and no FINALLY or LOCK
clause runs first.

CM3 raises that error as `RuntimeError.E (UnhandledException)` in place of
`E`, at the RAISE (`RTException.DefaultBackstop`).  The report names `E`,
with the file and line of the RAISE.

## What a program sees

- FINALLY and LOCK clauses run for any exception that something handles,
  `RuntimeError.E` included, innermost first.
- So a long-running program or thread that wants its cleanups to run on an
  unexpected failure handles `RuntimeError.E` at its top level.  Unwinding
  to that handler runs every FINALLY and LOCK clause on the way, as in Java.
- Without such a handler, an unhandled exception stops the program at the
  RAISE, with the stack intact, so that a debugger shows where it was
  raised, and without running them, as Windows SEH does and as C# does for
  unhandled exceptions.  A FINALLY that returns or exits cannot hide the
  error.

Modula-3 lets the program choose between surviving with its cleanups and
failing fast; Java always survives, per thread.

A procedure's RAISES clause is a separate check.  An exception it does not
list, and that nothing in the procedure handles, is reported where it would
leave the procedure, after the procedure's own FINALLY and LOCK clauses have
run, since one of them may return, exit or raise another exception instead
(m3tests r013).  A procedure without a RAISES clause has `RAISES {}`.

## Where CM3 follows it (#1637)

| Exception model | Back end | Unhandled exception |
|---|---|---|
| `ex_frame` (setjmp) | gcc, integrated x86, C where configured | at the RAISE |
| `ex_stack` (zero-cost) | LLVM through MSIR (MSIRObj) | at the RAISE, unless a TRY EXCEPT or a RAISES check is in the way (below) |
| `ex_stack` (zero-cost) | C (M3C) | after the FINALLY and LOCK clauses on the way have run; a FINALLY that returns or exits hides it |

M3C compiles TRY FINALLY and LOCK as C++ `catch` clauses, which the search
for a handler takes for handlers, so it unwinds into them before it finds
that nothing handles the exception.  That stays a known deviation of the C
back end on the `ex_stack` targets that also have the LLVM back end
(ARM64_DARWIN, AMD64_DARWIN, AMD64_LINUX); targets where C is the only back
end are to move to `ex_frame`.  MSIR's LLVM lowering compiles them as
cleanups, which the search passes over, and the runtime checks for a handler
before it raises.

One case still deviates under LLVM: the search takes any `TRY EXCEPT` for a
handler of every exception, whatever it names, and so too a procedure that
checks its RAISES clause.  So an exception that passes through one that does
not handle it (or, for a RAISES clause, lets it through) runs the FINALLY
and LOCK clauses inside it before it is reported there.  This includes the
top-level handler of `RuntimeError.E` above (m3tests p453).  It goes when
the search compares exceptions by identity: a Modula-3 personality
(MSIR-design.md O22).

Tests: m3tests r014 and r015 (reported at the RAISE), p452 (the backstop
runs at the RAISE), p453 (a top-level handler of `RuntimeError.E`), p451
(FINALLY and LOCK on the way to a handler).
