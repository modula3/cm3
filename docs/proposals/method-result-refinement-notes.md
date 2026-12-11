# Method result refinement: rationale

Rationale for the proposal in
[`method-result-refinement.html`](method-result-refinement.html).
Draft, 2026-12-12.  It builds on
[`proc-type-variance.html`](proc-type-variance.html)
([rationale](proc-type-variance-notes.md)).  Open points for decision are
marked **[Decide]**.

## 1. Summary

- **The problem.**  A method's signature is fixed by its declaration
  ([Object types](../reference/objects.html): an override "specifies that
  the m method for T is proc", and proc must satisfy "the signature of
  ST's m method").  So `Circle.copy` returns a `Shape`, and every caller
  that holds a `Circle` writes `NARROW (c.copy(), Circle)`, paying a
  run-time typecode test for a fact the declaration could state.
  Variance of procedure types alone does not help: it lets `CopyCircle`
  return a `Circle`, but the method's type, and so the type of `c.copy()`,
  stays `Shape`.
- **The rule.**  An override may state a narrower result, `copy: Circle :=
  CopyCircle`, a subtype of the inherited result; the rest of the
  signature is inherited unchanged.  The result must be a traced
  reference or an object type.  Calls through a value whose static type is
  `Circle` (or a subtype) then have type `Circle`.
- **The one subtle point: opaque types.**  A subtype declared where the
  refining type is only partially revealed cannot see the refinement, so it
  could override the method with a procedure that returns the old,
  broader type.  The proposal makes that a checked error detected at
  start-up (§4).
- **Run time:** method suites, slots and calling sequences are unchanged.
  New: a small table in object typecells and a start-up check.
- **Compatibility:** additive for programs; a library that adds a
  refinement to a published type changes what its clients' expressions
  infer (§7).

## 2. Syntax

**Decided (Tony, 2026-12-12): an override states only what changes.**

1. Signature unchanged: `m := P`, as today.
2. Result refined, parameters unchanged: `m: R := P`, for example
   `copy: Circle := CopyCircle`.  Legal only for a method that has a
   result; `R` must be a subtype of the inherited result and a traced
   reference or object type (§3).
3. A full signature, `m (params): R := P`, is reserved for a possible
   later refinement of parameters (§3) and is not part of this version;
   it stays a static error.

Grammar: `Override = Id [ ":" Type ] ":=" ConstExpr`.

Why this form:

- **Nothing restated, nothing to get wrong.**  A refinement changes only the
  result, so it names only the result.  Repeating the parameters (names,
  modes, types, defaults) and the raises set would add text that must
  match exactly and can only be an error when it does not.
- **It reads like a field declaration**, `copy: Circle`, which is what it
  says: in this type, `copy` yields a `Circle`.
- **It is unambiguous.**  An `OVERRIDES` list holds only overrides, never
  fields, so `Id ":"` there can only begin a refinement; the parser needs
  one token of lookahead after the name, as now (`":="`, `":"` or `"("`).
- **Why not `m (): R := P`.**  It looks like a signature, and for a method
  with parameters it would not be one (the parameters are omitted, not
  absent), so `copy (): Circle` on a method `copy (deep: BOOLEAN): Shape`
  would read as a different signature.  Keeping the parenthesised form for
  a real signature leaves it free for parameter refinement later.

Alternatives considered and rejected:

1. **Infer the refinement from the procedure**: `copy := CopyCircle` with
   `CopyCircle` returning `Circle` refines automatically.  The type's
   interface would change when someone changes which procedure implements
   it, a `NIL` override could not refine, and a later subtype overriding
   with a broader (but legal) procedure would become an error far from the
   cause.
2. **Re-declare in `METHODS`**: today that declares a *new* method that
   masks the old one (the reference's `C = A OBJECT METHODS m() := Q END`
   example), with a new slot.  Giving it a second meaning would change
   existing programs.
3. **Refine without a procedure**, `copy: Circle` keeping the inherited
   procedure.  Sound only if the inherited procedure already returns a
   `Circle`, which the compiler can check only when it sees that
   procedure's signature; and the override grammar requires `:=`.  Not
   proposed; `copy: Circle := NIL` refines and leaves the method
   unimplemented.

## 3. Typing

- **The method's signature in a type** is that of the nearest method
  declaration or refining override in the type's supertype chain.  Each
  refinement narrows the result, so the nearest is the most refined.
- **Calls** `o.m(...)` take the signature of `m` in `o`'s static type:
  the result type, and the parameter names and defaults for bindings (which
  a refinement cannot change).
- **`T.m`** is a procedure constant whose type is `T`'s signature for `m`
  with a first parameter of type `T` (reference: "whose remaining
  arguments are determined by the method declaration for m in T").
- **Overrides below a refinement** must satisfy the refined signature:
  `Ring = Circle OBJECT OVERRIDES copy := CopyRing END` needs `CopyRing`'s
  result to be a subtype of `Circle`.  With procedure-type variance it may
  return a `Ring`; without it, exactly a `Circle`.
- **`NEW (Circle, copy := P)`** checks `P` against `Circle`'s refined
  signature; a binding in `NEW` cannot itself refine (`NEW (Shape,
  copy: Circle := P)` is an error), since `NEW`'s result has the named
  type, so the refinement could never be seen.
- **`NARROW`, `ISTYPE`, `TYPECASE`** are unchanged.  Callers that used
  `NARROW (c.copy(), Circle)` still compile; the check becomes redundant.

### Why results only, and why traced references and objects

Refining parameters (accepting broader `VALUE` pointer types,
as variance allows for procedures) or the raises set (raising fewer
exceptions) is equally sound for callers that see the refinement.  But
both run into the opaque-type problem of §4, and the start-up check that
solves it compares typecodes: results that are traced references or
objects have typecodes; exceptions, procedure types and `ADDRESS` do not.
So the proposal refines results only, and only to types that have
typecodes.  The full-signature form `m (params): R := P` is kept for a
later parameter refinement, should one be designed.  Untraced object types (`UNTRACED ROOT` subtypes) have
typecells and could be admitted; plain `UNTRACED REF T` would need
typecodes for untraced references.  **[Decide]** whether to admit untraced
objects in the first version (recommendation: yes, they cost nothing more).

## 4. Opaque types: the soundness problem and the start-up check

Without opaque types, every subtype of `Circle` is declared where
`Circle`'s refinement is known, and the compiler checks its override
against the refined signature.  With partial revelations it may not be:

```modula-3
INTERFACE Shapes;
  TYPE Shape = OBJECT METHODS copy (): Shape END;
  TYPE Circle <: Shape;                      (* partial revelation *)
END Shapes.

MODULE Shapes;
  REVEAL Circle = Shape OBJECT OVERRIDES copy: Circle := CopyCircle END;
  ...
END Shapes.

MODULE Client;  IMPORT Shapes;
  TYPE Odd = Shapes.Circle OBJECT OVERRIDES copy := CopyShape END;
       (* Client sees only Circle <: Shape, so it checks CopyShape
          against copy (): Shape, and accepts it. *)
```

Inside `Shapes`, `c.copy()` for any `c: Circle` has type `Circle`.  If `c`
is an `Odd`, the call runs `CopyShape`, which may return a plain `Shape`:
a type error that no static check in either module can see.  Today this
cannot happen, because a method has one signature wherever it is visible.

Options:

1. **A start-up check (proposed).**  Each object typecell records, for
   each method it refines, the slot and the refined result's type; and for
   each method it overrides with a procedure whose result type is a
   reference, the slot and the result type it checked the procedure
   against.  When the runtime builds method suites, it checks every
   override against every refinement of the same slot in the type's
   supertypes, by typecode subtyping.  `Odd` above fails, as a checked
   runtime error before any module body runs, naming both types and the
   method.  This is like the checks the runtime already makes when it
   links typecells (duplicate brands, `RTType.NoteDuplicate`).
2. **Require refinements to be revealed.**  An opaque type whose concrete
   type refines a method must have a partial revelation that shows the
   refinement, so that every scope that can subtype it sees it.  Hard to
   state, since partial revelations chain, and it forces interfaces to
   expose implementation choices.  Not proposed.
3. **Forbid subtyping an opaque type that refines.**  Unenforceable in the
   scope that does not know, which is exactly the problem.

The check costs a few words per refining or overriding type and a loop at
start-up over overrides times supertype depth; it never fires in a program
whose subtypes all see the refinements they inherit.

## 5. Type identity and fingerprints

Overrides are part of an object type's structure ("The methods of T
consist of the methods of ST modified by Overrides"), and m3front puts each
override and its default into the type's fingerprint
(`Method.AddFPTag`, tag `"OVERRIDE "`).  A refining override must add its
result type (`Method.FPType` returns `NIL` for overrides today) and type
equality (`Method.IsEqualList`) must compare it.  So `Circle` with and
without the refinement are different types, as two object types with
different overrides already are.  Types without refinements keep their
fingerprints byte for byte, so interface stamps and pickles of existing
types are unaffected.

Branded types: unchanged; the brand already makes the type unique.

## 6. Run time and the back ends

- **Method suites:** the refining override uses the same slot as the
  method (`Method.NoteOverride` copies the slot offset).  Calls compile
  as now; only the static result type of the call changes.
- **Typecells (RT0):** `ObjectTypecell` gains a pointer to a small table:
  pairs (method slot, refined result typeid) for refinements, and (method
  slot, checked result typeid) for overrides with reference results.
  The runtime resolves typeids to typecodes when it links typecells, then
  runs the check of §4.  Types with neither get `NIL`.
- **MSIR, MSIRToLLVM, M3C:** nothing beyond what
  [procedure-type variance](proc-type-variance-notes.md) §7 says; calls
  that drop a `NARROW` lose a typecode test.

## 7. Compatibility

- **Existing programs:** unchanged; a signature on an override is a static
  error today.
- **A library that adds a refinement to a published type** changes its
  clients without their source changing:
  - `VAR x := c.copy()` now declares `x: Circle` rather than `Shape`, so a
    later `x := someShape` becomes a narrowing assignment: it still
    compiles (`Shape` is assignable to `Circle` with a run-time check) but
    may now fail at run time.
  - A client subtype that overrides the method with a broader procedure
    stops compiling, or, if it sees the type only through a partial
    revelation, fails the start-up check.

  Adding a refinement is therefore an interface change, to be treated as
  one; adding a refinement to a *new* type is free.

## 8. Interaction with the other proposals

- **Procedure-type variance.**  Refinement does not depend on it, but they
  fit together: variance lets an override procedure return a narrower type
  than the method promises, refinement lets the type promise it.  Without
  variance, every override below a refinement must return exactly the
  refined type.
- **Parameterised types.**  A generic object type may refine with an
  instance type, checked once with the formal types opaque:
  ```modula-3
  TYPE
    Box(T) = OBJECT val: T METHODS copy (): Box(T) END;
    SortedBox(T) = Box(T) OBJECT OVERRIDES copy: SortedBox(T) := CopySorted<T> END;
  ```
  Instances are closed (polymorphic recursion is excluded), so the result
  typeids in the start-up table are known at link time.

## 9. Implementation (m3front and the runtime)

- **`ObjectType.ParseMethodList`:** today an override may be followed by
  `"("`, parsed as a signature and then rejected ("overrides cannot have a
  signature (2.2.9)").  That path changes: after an override's name, `":"`
  parses a type into a new `Method.Info` field (say `refined`), and `"("`
  keeps its error, reworded to say a full signature is reserved.  In a
  `METHODS` list, `":"` stays an error (a method needs a signature).
- **`Method.NoteOverride`:** if the override has a refined result, check
  that the inherited signature has a result, that the refined type is a
  subtype of it and a traced reference or object type, and build the
  override's signature as the inherited one with the result replaced (a
  new `ProcType` sharing the formals and raises set); otherwise copy the
  inherited signature, as now.  The inherited signature it reads must be
  the most refined one visible (see `LookUp` below).
- **`ObjectType.LookUp` / `PrimaryMethodDeclaration`:** stop at a refining
  override instead of walking to the method's declaration.  `New.m3` and
  method-call typing (`QualifyExpr`, `CallExpr`) then see the refined
  signature through `Method.TypeOf`.
- **`Method.Check`:** checks the procedure against `t.signature`, which is
  now the refined or inherited signature (no change in code).
- **`Method.FPType`, `AddFPTag`, `IsEqualList`:** include a refining
  override's result type (§5).
- **Typecell tables and their emission** (`ObjectType.Compiler`), and the
  start-up check in `RTType`/`RTLinker` (m3core), with a message naming
  both types.
- **Size:** about 120 lines in m3front and 80 in m3core, plus tests.
  MSIR: none.

## 10. Examples for m3tests (not yet tests)

Legal (a `p` test):

```modula-3
MODULE Main;
IMPORT IO;
TYPE
  Shape  = OBJECT METHODS copy (): Shape END;
  Circle = Shape OBJECT r := 1 OVERRIDES copy: Circle := CopyCircle END;
  Ring   = Circle OBJECT OVERRIDES copy := CopyRing END;
PROCEDURE CopyCircle (c: Circle): Circle =
  BEGIN RETURN NEW (Circle, r := c.r + 1) END CopyCircle;
PROCEDURE CopyRing (c: Ring): Ring =
  BEGIN RETURN NEW (Ring, r := c.r + 10) END CopyRing;
VAR c := NEW (Circle);  g: Circle := NEW (Ring);
BEGIN
  IO.PutInt (c.copy().r);  IO.Put ("\n");        (* 2: no NARROW *)
  IO.PutInt (g.copy().r);  IO.Put ("\n");        (* 11: Ring's procedure *)
  IO.PutInt (Circle.copy (c).r);  IO.Put ("\n"); (* 2: T.m has the refined type *)
END Main.
```

Illegal (an `e` test; each is a separate expected error):

```modula-3
TYPE
  Shape  = OBJECT METHODS copy (): Shape;  sides (): INTEGER;
                          draw (deep: BOOLEAN) END;
  Circle = Shape OBJECT OVERRIDES copy: Circle := CopyCircle END;
  E1 = Circle OBJECT OVERRIDES copy: Shape := CopyCircle END;
       (* Shape is not a subtype of Circle's copy result, Circle *)
  E2 = Circle OBJECT OVERRIDES copy := CopyShape END;
       (* CopyShape returns Shape; Circle.copy returns Circle *)
  E3 = Shape OBJECT OVERRIDES sides: CARDINAL := Sides END;
       (* only traced reference or object results can be refined *)
  E4 = Shape OBJECT OVERRIDES draw: Circle := DrawShape END;
       (* draw has no result to refine *)
  E5 = Shape OBJECT OVERRIDES copy (): Circle := CopyCircle END;
       (* a full signature in an override is reserved *)
  E6 = Shape OBJECT OVERRIDES copy: TEXT := CopyText END;
       (* TEXT is not a subtype of Shape *)
VAR s := NEW (Shape, copy: Circle := CopyCircle);
       (* NEW bindings cannot refine *)
```

A start-up failure test (two modules and an interface, as in §4) belongs
with the runtime tests: `Odd`'s override must be reported at start-up.

## 11. Open decisions

1. ~~Syntax~~: **decided (Tony, 2026-12-12)**: `m := P` unchanged,
   `m: R := P` refines the result, the full signature is reserved (§2).
2. Admit untraced object results (recommended) (§3).
3. The start-up check for overrides that cannot see a refinement (§4),
   recommended over restricting revelations.
4. Results only in the first version; parameter and raises refinement left
   out, since they cannot use typecodes for the start-up check (§3).
