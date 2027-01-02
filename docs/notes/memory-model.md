# Threads, shared variables and data races

What a cm3 program may expect when two threads use the same variable, and what
the compiler and the runtime have to do about it.  `Thread.i3` has the short
version.

The language definition says that threads share memory and that `MUTEX`
protects shared variables, but not what happens without one.  This note fills
that gap.

## The rules

1. **A race is a programming error.** Two threads race on a variable if both
   access it, at least one of them writes it, and nothing orders the two
   accesses.  A mutex orders them (its release comes before the next acquire),
   and so do `Fork`, `Join` and the atomic interfaces.  Atomic operations don't
   race with each other.  Packed fields that share a word count as one variable,
   because writing one reads and writes back the whole word; C11 says the same of
   adjacent bit-fields.
2. **A program with no races behaves as if its threads' steps were interleaved
   in some order.** The orders weaker than `Sequential` in the atomic
   interfaces mean what they mean in C11.
3. **In a safe module a race gives wrong values, and nothing worse.** A read
   may give an old value.  A record or an array may be read partly old and
   partly new, but each part of it that fits in an aligned word, a reference in
   particular, is a value that was stored there.  A race doesn't defeat a
   runtime check or damage the heap.
4. **In an unsafe module a race is an unchecked runtime error.**

Rule 3 is what the definition already asks for: errors with arbitrary effects
"can occur only in unsafe modules" (2.1), and two safe modules with a `LOCK`
missing contain no unsafe code.

So a missing `LOCK` is still a bug.  Two threads doing `INC (n)` can lose a
count, and an invariant between two variables can be seen broken.

## Other languages

- **C11 and C++11** have rules 1 and 2, and make every race undefined
  behaviour.  Rust and Swift took over that model; safe Rust rejects races when
  it compiles.
- **Go** is close to it, but limits what a race can do: a racy read of a word
  gives a value that was stored there.  A race on a value of several words, such
  as a slice, can still corrupt memory.
- **Java** has rules 1 and 2, and like us keeps a racy program type-safe.  A
  thread that is passed an object in a race sees its `final` fields initialised.

None of them makes ordinary loads and stores acquire or release.

## Why ordinary accesses aren't atomic

If they were, every racy read would be well defined, but the C compiler and LLVM
can do much less with atomic accesses.  Times on an Apple M5 Max with clang 22
at `-O2`:

| Loop | Ordinary | Relaxed atomic |
|---|---|---|
| Add two arrays | 4.9 ms | 18.6 ms |
| Copy an array | 7.4 ms | 13.6 ms |
| Use one field three times | 11.1 ms | 35.6 ms |

The atomic loops weren't vectorised.  Programs with no races would pay for a
promise they don't need.

The same goes for `LONGINT` on a 32-bit target, where an ordinary access is two
loads or two stores, and a racy read can join halves of two values.  Most such
machines can access 8 aligned bytes at once, but with slower instructions, and
some C conventions, I386_LINUX's among them, align a `LONGINT` to only 4 bytes.
Java and Go allow this for ordinary 64-bit variables too.  A program that needs
whole values uses `AtomicLongint`.

## What the runtime does

A safe program can pass a reference to another thread in a race, so whatever the
runtime depends on has to be in order without the program's help.  On x86 the
hardware does nearly all of this.  ARM, and other machines that reorder more,
need two barriers:

- **New objects.** `NEW` ends with a release fence (`RTAllocator.Publish`), so
  that a thread that sees the reference also sees the object's type, its array
  bounds and its initial values.  Without the fence, threads of a safe program
  saw open arrays with no elements.  Test p496.
- **Objects the collector has cleaned.** The collector stores an object's header
  with release (`RTCollector.StoreHeader`), and the read barrier loads it with
  acquire (`RunTyme.EmitCheckLoadTracedRef`).  A thread that finds the gray bit
  clear then sees the object as the collector left it.  Test p494.

## What the compiler must do

- **Use the value it checked.** A value read from memory that another thread
  could change, and then checked (a subscript, a reference tested for `NIL`, a
  `NARROW`, a `TYPECASE`, the selector of a `CASE`), is read once.  C, gcc and
  LLVM may all load an ordinary variable again instead of keeping its value, so
  the compiler finds the loads that this matters for (`M3CG_Once`), also through
  calls and through copies in the frame, and tells them not to.  Tests p503 and
  p520.
- **Read and write words whole.** An aligned word, and so any reference, is
  loaded and stored with one instruction.  Where we generate C, that comes from
  the compilers we use and not from C, which promises nothing about an ordinary
  access in a race.
- **Copy references whole.** A copy of a record or an array moves each reference
  in one piece, and so each other value that a mixture of two could take outside
  its type (`RunTyme.CanMix`).  Long copies call `RTHooks.CopyElements`, because
  C doesn't say how `memcpy` moves its bytes.  Test p504.
- **Check what it reads in pieces.** Some packed fields, and a `LONGINT` on a
  32-bit target, take several loads.  If the pieces of two values could make one
  outside the type, the result is checked, and a race can then raise
  `ValueOutOfRange`.  Tests p499 and p508.
- **Not invent writes.** A write that the program doesn't make could overwrite
  another thread's, in a program with no races.  So a store to a packed field
  leaves the unpacked fields next to it alone.  Test p510.

None of this makes the accesses themselves atomic or ordered.

## What isn't guaranteed yet

- **Unsafe code behind safe interfaces.** The unsafe modules of m3core and libm3
  have to cope with whatever a racing safe program passes them.  Nobody has gone
  through them with that in mind.
- **Whole numbers in copies.** Arrays of `INTEGER` or `REAL`, and records of
  them, are still copied with `memcpy`.  In a race an element could be part of
  one value and part of another.  That is a wrong value, but still one of its
  type.
- **Optimization across modules.** The compiler looks at one module at a time to
  find the values to read once.  An optimizer that puts procedures of one module
  in line in another (LTO) could undo that.  No cm3 configuration uses one.
