# Parameterised reference types and procedures (homogeneous generics)

Rationale for the proposal in [`param-types.html`](param-types.html), which
states the language change in the style of the reference.  Where this note
lists options, the proposal adopts the following:

- **Procedure syntax (decided: angle brackets):** formal types as
  `PROCEDURE P<T <: B>(...)`; calls `P(args)` with inferred actual types, or
  explicitly `P<A>(args)` (§2.2, options (a) and (c)).  Types keep `C(A)`.
  The `Id <` ambiguity of §2.2 is resolved by meaning: `<` begins type
  actuals only after an expression denoting a parameterised procedure, so
  no existing program changes meaning (`a < b > (c)` is legal today with
  BOOLEAN `c`, since relations chain and BOOLEAN is ordered).  For m3front
  this means the parser must know, at `Id <`, whether `Id` (or `I.Id`)
  names a parameterised procedure.  Imported interfaces are already parsed
  when the import is processed; names declared in the unit itself, possibly
  after their use, can be collected by a pre-scan for `PROCEDURE Id <`,
  which is unambiguous.  Inference keeps explicit instances rare.  Inside
  the brackets, a constant expression with an outer-level `>` (a brand)
  must be parenthesised.
- **Covariance:** none; instances are expanded, so invariance follows from the
  existing subtyping rules (§3.4).
- **Polymorphic recursion:** excluded; mutually recursive parameterised
  declarations may instantiate one another only at their own formal types,
  so every instance is closed (§3.6, §5.2 not needed).
- **Not proposed yet:** opaque parameterised types, bounds that depend on
  formals.
- **Type identity:** an instance *is* its expansion (structural equivalence),
  with one rule for brands.  A brand in a parameterised declaration,
  explicit or supplied, is combined with the actual types, so each instance
  has its own brand, as two declarations `BRANDED X` have distinct brands.
  This is uniform for explicit and anonymous brands, and keeps "all brands
  in a program are distinct" without exception: a brand still identifies
  exactly one type.  The cost: `Handle(T) = BRANDED "Handle" REF INTEGER`
  gives a different type for each actual although `Handle` ignores its
  formal, which is what branding asks for.  (A rule sharing explicit brands
  across instances was considered and rejected: it made explicit and
  anonymous brands behave oppositely, and exempted instances from brand
  distinctness.)  §3.5 below agrees.
- **Run-time brands:** the instance brand must be stable across processes,
  so it is derived from the declared brand and the actuals' fingerprints.
  `RTType.NoteDuplicate` currently fails with `DuplicateBrand` on any
  duplicate typecell carrying a brand, so a closed instance whose typecell
  is emitted by two units must be merged before (or exempted from) that
  check.  `NoteBrand` itself can stay strict: one brand, one type.

Draft, November–December 2026.  Open points are marked **[Decide]**.

## 1. Summary

Types and procedures may take reference types as parameters, and each is
compiled **once** for all arguments (homogeneous compilation).

- **Parameters are traced references**: `T <: B`, with `B <: REFANY`, and the
  default bound `REFANY`.  So every value of a parameter type is one traced
  pointer.  Layouts, field offsets, frames, GC maps and method suites are the
  same for every instance, and no boxing is needed.
- **Instances are distinct at run time.**  Each instance has its own typecode,
  so `NARROW`, `ISTYPE`, `TYPECASE` and pickles tell `Box(TEXT)` from
  `Box(Foo)`.  Erasure as in Java would break Modula-3's safety.
- **Typecells.**  Instances known at compile time ("closed") get static
  typecells, linked as now.  Instances that arise only at run time ("open",
  for example through polymorphic recursion) are created and interned at run
  time (§5).

```modula-3
TYPE Box(T <: REFANY) = OBJECT val: T METHODS get (): T := GetBox END;

PROCEDURE MapBox<A, B> (b: Box(A);  fn: PROCEDURE (x: A): B): Box(B) =
  BEGIN RETURN NEW (Box(B), val := fn (b.val)) END MapBox;
```

## 2. Syntax

### 2.1 Types: `T(U)`

- **Declaration:** `TYPE Box(T <: REFANY) = ...`.  The parser sees `(`
  where `=` would come, so declaring parameters is unambiguous.
- **Instance:** `Box(TEXT)`, written anywhere a type can be written,
  `NEW` included.  In an expression position it parses as a call, and binding
  resolves it to a type, as Modula-3 already does for types used as
  arguments.

### 2.2 Procedures: `P<T>` [Decide]

Declarations take `PROCEDURE MapBox<A <: REFANY; B <: REFANY>(...)`; calls
with explicit type actuals would take `Nest<Box(T)>(...)`.

- **Declaration:** unambiguous.  After `PROCEDURE Ident`, `<` cannot start
  anything else.
- **Call.**  The call form is not LL(1).  That `a < b` yields a `BOOLEAN`,
  which is never callable, settles the question for types but not for the
  grammar:
  - The report's grammar is `E3 = E4 {Relop E4}` (relational operators
    chain syntactically), so `P < A > (x)` is a valid expression parse.  Only
    type checking rejects it.
  - Type arguments are *types*, such as `Box(T)` or `REF ARRAY OF T`, and
    many of them are not expressions at all, so the parser cannot parse them
    as `E4` and decide later.
  - The parser must therefore decide at `Ident <` whether a type list
    follows.  That needs either name resolution during parsing, which m3front
    does not do, or backtracking.  Either is possible, but it is not LL(1)
    and not free.
- **Alternatives:**
  - (a) **Infer type arguments** from the value arguments at the call:
    `MapBox(b, fn)` gives `A` and `B` from `b: Box(TEXT)` and `fn`'s type.
    This covers almost every call and needs no new call syntax.
  - (b) **Explicit arguments, where inference fails, with the type syntax:**
    `MapBox(TEXT, INTEGER)(b, fn)`, resolved by binding as `Box(TEXT)` is.
    That gives one bracket convention for types and procedures.
  - (c) **Keep `<...>` at calls** and teach the parser the special case.
- **Suggest:** (a) plus (b), keeping `<...>` in declarations only, for the
  visual distinction there.

## 3. Static semantics

1. **Bounds.**
   - `T <: B` requires `B <: REFANY`, and the default is `REFANY`.
   - Inside the generic, `T` is treated as an opaque type `T <: B`: the
     operations allowed are exactly those valid for every argument.  That is
     assignment, `=` and `#`, `NIL`, use as a `B`, `NARROW`, `ISTYPE` and
     `TYPECASE`, and `B`'s methods and fields when `B` is an object type.
   - The generic is checked once, at its declaration.  In the compiler,
     that opaque type has address size and alignment.
2. **Untraced parameters are excluded.**  One compiled GC map cannot serve
   both traced and untraced arguments, so `REFANY` is the top bound.
3. **Type identity.**  `C(A1..An)` and `C(B1..Bn)` are the same type exactly
   when each `Ai` is the same type as `Bi`.
4. **Instances are invariant.**
   - **Alternative considered:** covariance, `C(Sub) <: C(Super)` whenever
     every field mentioning `T` is `READONLY` and no method takes `T` as an
     input.  It is not proposed, for three reasons:
   - **(a) It needs a new language feature.**  Modula-3 has no `READONLY`
     *fields*; `READONLY` is only a parameter mode.  Read-only fields need
     their own definition: what may initialise them (`NEW`?), whether a
     subtype may override them, and how they interact with `LOOPHOLE` and
     pickles.
   - **(b) The rule as stated is unsound.**  A read-only field of type
     `REF ARRAY OF T`, or of an object type with a `T`-typed field, still
     lets the `T` values be replaced through that reference.  That reopens
     the array-covariance hole.  Covariance needs `T` to occur only in
     covariant positions *transitively*, through every type reachable from
     the fields.
   - **(c) The run-time test must change too.**  `IsSubtype` (`RTType.m3`)
     follows the `parent` chain, so `NARROW (r, Box(Super))` on a
     `Box(Sub)` fails unless `IsSubtype` learns to compare two instances of
     one constructor argument by argument.
   - **Suggest:** instances invariant in the first version.  Covariance
     later, as its own extension, together with read-only fields.
5. **Brands.**
   - A branded constructor combines its brand with the arguments' identities,
     so `TaggedId(T1) # TaggedId(T2)`.
   - The instance's brand must also be unique and stable across processes,
     for pickles.  It derives from the brand and the arguments' fingerprints.
6. **Polymorphic recursion.**
   - **Alternative considered:** allowing it without limit, since there is
     one compiled entry point.
   - The code is shared, but the *types* are not.  `Nest` at depth n creates
     n new instances, `Box(Box(...))`, and each is a new typecell.  Typecells
     are never freed and typecodes are finite (the object header holds the
     typecode in 20 bits).  So a run-time value would control how much
     memory and how many typecodes are used up.
   - **Suggest:** disallow it in the first version, or bound the depth
     statically.  Without it, every instance is closed and known at link
     time, so §5.2's run-time path becomes unnecessary.
7. **Generic object types.**
   - Overrides follow Modula-3's rule: an override's procedure must have a
     signature *covered* by the method's (the same parameter types and
     modes, the same result type, and a contained raises set), so
     parameters and results are both invariant.  The proposal keeps that
     rule; variance is the subject of separate proposals, [`proc-type-variance.html`](proc-type-variance.html) (which makes
     an override procedure with a narrower pointer result legal, without
     changing the method's type) and
     [`method-result-refinement.html`](method-result-refinement.html)
     (which lets an override narrow the method's result, so that
     `o.copy()` has the subtype statically).
   - **Procedure variance: a separate proposal,
     [`proc-type-variance.html`](proc-type-variance.html)
     ([rationale](proc-type-variance-notes.md)).**  Full contravariance
     does not fit Modula-3, because subtyping never changes a procedure's
     calling sequence: subranges can differ in representation from their
     base type, fixed arrays are passed differently from open arrays, and
     `VAR` parameters must stay invariant.  The restricted form proposed
     there costs nothing at run time: contravariant `VALUE` parameters
     and covariant results, for pointer types (references,
     objects and procedure types) only.  It interacts with inference: with
     `Lookup: PROCEDURE (x: REFANY): Name` and `t: Box(TEXT)`,
     `Map(t, Lookup)` then checks with `A = TEXT`, whereas exact matching
     reports `A` as both `TEXT` and `REFANY`.  Inference must solve subtype
     constraints; `proc-type-variance-notes.md` §12 gives the rule that
     replaces this proposal's §3 inference paragraph if both are adopted.
   - A generic subtype `Sub(T) = Box(T) OBJECT ...` has as its parent the
     *instance* `Box(T)` with the same arguments.

## 4. Parameterised procedures and run-time type arguments

A procedure's type parameter needs a run-time type if the body uses it in
`TYPECODE`, `ISTYPE`, `NARROW`, `TYPECASE` or `NEW` of a type mentioning
it; such a procedure takes a hidden typecode parameter.

- **Alternative considered:** deciding from the body alone, adding the
  hidden parameter only where the body needs it and erasing it otherwise.
  Not enough, for three reasons.
- **Separate compilation.**  Whether a hidden parameter exists is part of
  the procedure's *calling convention*, but the body is not visible to a
  caller compiled against an interface, which sees only the signature.
  So:
  - For a generic procedure visible in an interface, it must follow from the
    signature: always pass the type arguments, or let the declaration mark
    them.
  - Erasure stays an optimisation for module-private procedures.
- **Transitivity.**  A procedure needs `T` at run time also when it
  passes `T` on to another generic procedure that needs it, or allocates any
  type mentioning `T` (`NEW(Box(T))` in `MapBox`).  This is a fixpoint over
  the call graph within the unit.  Across units, the previous point applies.
- **Procedure values.**  `MapBox` instantiated at `(TEXT, TEXT)` and used
  as a `PROCEDURE` value needs its type arguments bound.  That is a closure,
  like D15's closure shims.
- **Methods** get the type arguments from `self`'s typecell and need no
  hidden parameter.

## 5. Run-time representation

### 5.1 Static typecells (closed instances)

- Each closed instance gets a typecell.  It shares size, alignment, GC map
  and default methods with the constructor, and carries:
  - its own typecode;
  - its fingerprint (the constructor's, extended by the arguments');
  - the argument typecodes;
  - for an object type, its parent instance.
- The linker and `RTLinker` merge identical instances across units by
  fingerprint, as typecells are merged now.
- Subtype tests do not require instances to be created at link time:
  CM3's `RTType.IsSubtype` walks the parent chain rather than relying on
  contiguous typecode ranges, so a typecell created at run time can be
  tested correctly, provided its `parent` is set.

### 5.2 Run-time instantiation (open instances)

Needed only if polymorphic recursion, or otherwise open instances, is
allowed.  A run-time instantiation procedure (say `RTType.Instantiate`)
would need the following.

1. **Identity by 32-bit UID is CM3's existing scheme.**
   - The compiler derives every type's UID as `M3FP.ToInt (fp)`, a 32-bit
     fold of the 64-bit fingerprint (`TypeFP`).
   - At run time, `RTType.AddTypecell` identifies types by that UID alone:
     a new UID gets the next typecode; a known one is merged by
     `NoteDuplicate`, which compares no fingerprints and only rejects
     duplicate brands.
   - Dynamic linking already adds types this way after startup.
   - So an instance whose UID comes from its fingerprint is identified
     exactly as every other CM3 type is.

   What remains is the general risk of a 32-bit identity: with N distinct
   types, the chance of some collision is about N²/2³³, roughly 1% at 10⁴
   types.  Instances raise N in proportion (and without bound under
   polymorphic recursion, §3.6).  A cheap safeguard for all types, linking
   included, is for `NoteDuplicate` to compare the stored 64-bit `fp` fields
   and report a collision instead of merging.
2. **Build instances as ordinary typecells.**  Copying a base typecell is
   too shallow for an object type's `ObjectTypeDefn`, with its parent
   pointer and method suite.  Instead, build a typecell with:
   - `selfID` and `fp` from the instance's fingerprint;
   - `parentID` naming the parent *instance*, instantiated first, which may
     recurse;
   - the brand and the argument typecodes.

   Then register it with the existing `AddTypecell`, which resolves the
   parent through `FindType` as for any type.  No separate interning table
   is needed.
3. **Limits.**  The number of type arguments must not be silently bounded
   (a fixed array of argument UIDs, say 16, would be): it must be unbounded
   or checked.  Typecode exhaustion must be a checked run-time error, not
   merely monitored.
4. **Concurrency.**  Lookup is lock-free and insertion is under a lock, so
   insertion must *publish* the typecell (store ordering) before its UID
   becomes visible.  A two-level typecell directory is a sound way
   to grow the table without moving it.  The same applies to dynamic linking
   today: `AddTypecell` grows the `uids` and `types` maps while other
   threads may be reading them.
5. **Pickles.**  To read an instance in another process, the reader must find
   or create the instance from its fingerprint.  So the pickle must carry the
   constructor's fingerprint and the arguments', and the reader must have the
   template.

### 5.3 RT0 additions

A type template (a base typecell, base fingerprint, brand and arity),
extended by the fields listed in 5.2 item 2, is enough.  Existing
`TypeDefn` layouts stay unchanged, so the allocator and collector are
untouched.

## 6. MSIR and the back ends

- **No type parameters in the IR.**  Values of parameter type are `gc_ref`s.
  Generic procedures are ordinary MSIR procedures, and a hidden typecode
  argument, where needed, is an ordinary integer parameter.
- **What is new:**
  - instance typecells (D14 module descriptors gain instance entries);
  - instance fingerprints;
  - the closures of §4.
- **MSIR -> LLVM and MSIR -> M3CG -> C** need nothing else.  D24's single
  source of layout holds, because instance layout is the constructor's.
- **O15** (the textual generics) is unaffected.

## 7. Open decisions

1. Call syntax for parameterised procedures (§2.2): suggest inference plus
   `P(T…)(args)`.
2. Covariance and read-only fields (§3.4): suggest invariance first.
3. Polymorphic recursion (§3.6): suggest disallowing it first, which leaves
   only closed instances and link-time typecells.
4. Hidden type arguments for interface-visible procedures (§4): suggest
   deciding from the signature.
5. If run-time instantiation stays: typecells built and registered through
   `AddTypecell`, checked limits, and pickle support (§5.2).
6. Independently of generics: compare fingerprints in
   `RTType.NoteDuplicate` to detect 32-bit UID collisions (§5.2 item 1).
