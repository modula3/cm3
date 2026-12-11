# Variance of procedure types: rationale

Rationale for the proposal in [`proc-type-variance.html`](proc-type-variance.html).
Draft, 2026-12-12.  It grew out of the "procedure variance" point left
unsettled by the parameterised-types proposal
([`param-types-notes.md`](param-types-notes.md) §3, item 7,
[`param-types.html`](param-types.html) §7), and is its foundation:
[`method-result-refinement.html`](method-result-refinement.html) builds on
it.  Open points for decision are marked **[Decide]**.

## 1. Summary

- **The rule.**  A procedure type `T` is a subtype of `U` if, besides a
  smaller raises set (as now), its result is a subtype of `U`'s result and
  each `VALUE` parameter type of `U` is a subtype of `T`'s,
  provided the types involved are *pointer types*: reference types
  (traced or untraced, objects, opaque types, `REFANY`, `ADDRESS`, `NULL`)
  and procedure types, unpacked.
- **Unchanged:** `VAR` and `READONLY` parameters (decided, Tony,
  2026-12-12: contravariance for `VALUE` parameters only, §2), parameters
  and results of every other
  type, parameter modes and their number, calling conventions, type
  equality, fingerprints, and the run-time representation of everything.
- **Precedent:** a method's procedure may already take a supertype of the
  object type as its first parameter (the reference's "satisfies" rule;
  m3front's `ProcType.FirstArgOK` checks `Type.IsSubtype (t, formal.type)`).
  This generalises that to every pointer-typed `VALUE` parameter (the
  receiver is a `VALUE` parameter too) and to the result.
- **Compatibility:** purely additive.  Programs that were legal keep their
  meaning; some programs that were static errors become legal (§8).
- **Cost:** about 150 lines of m3front, nothing in MSIR or the back ends
  (§9).

The current rule, from the reference
([Procedure types](../reference/procs.html)):

> signature_1 covers signature_2 if:
> - They have the same number of parameters, and corresponding parameters
>   have the same type and mode.
> - They have the same result type, or neither has a result type.
> - The raises set of signature_1 contains the raises set of signature_2.

and ([Subtyping rules](../reference/subtypes.html)):

> PROCEDURE(A): Q RAISES E <: PROCEDURE(B): R RAISES F
> if signature "(B): R RAISES F" covers signature "(A): Q RAISES E".

Note the direction: the *supertype's* signature covers the subtype's, and
"a procedure value P is a member of the type T if it is NIL or its
signature is covered by the signature of T".  The proposal keeps both
statements and changes only the definition of "covers".

## 2. Why it is sound

Think of a call through a variable `v: U` holding a procedure `p` of type
`T <: U`.  The caller compiles the call from `U`'s signature; the callee was
compiled from `T`'s.

- **Result (covariant).**  `p` returns a value of `T`'s result type, which
  is a subtype of `U`'s, so the caller receives a member of the type it
  expects.
- **`VALUE` parameter (contravariant).**  The caller passes a member of
  `U`'s parameter type, which is a subtype of `T`'s, so `p` receives a
  member of the type it was compiled for.  `p` may assign to its formal,
  but the formal is its own copy.
- **`READONLY` parameter (invariant).**  Decided (Tony, 2026-12-12):
  `READONLY` parameters keep today's rule and must have the same type.
  - A `VALUE` formal is the callee's own copy of the pointer, so no
    variable of the caller's is ever read through a different pointer
    type.  A `READONLY` formal may be bound to the caller's variable (the
    reference: it "is treated as a VAR formal if the actual is a
    designator and the type of the actual is the same as the type of the
    formal"), and CM3 always passes it by address.  Contravariance would
    let the callee read the caller's `B` variable through a formal declared
    `A`: a slot of one pointer type read as another.  Keeping that out is
    what keeps per-type alias tags for pointer slots sound in MSIR (O25,
    §7).
  - Little is lost.  A `READONLY` parameter of a one-word reference type
    buys nothing over `VALUE` and is uncommon; `READONLY` matters for
    large records and arrays, which variance does not cover anyway.
  - Contravariant `READONLY` would itself be sound for typing (the callee
    only reads, and what it reads is a member of the caller's formal type,
    hence of its own); see §11 for why it is not proposed.
- **`VAR` parameter (invariant).**  `p` could store into the caller's
  variable a value of its own formal type that is not a member of the
  variable's type:
  ```modula-3
  PROCEDURE Fill (VAR x: A) = BEGIN x := NEW (A) END Fill;
  VAR b: B;  f: PROCEDURE (VAR x: B) := Fill;   (* must stay illegal *)
  f (b);                                        (* b would hold an A *)
  ```
  Covariance of `VAR` fails the other way (`p` could read a supertype
  value as its subtype), so `VAR` must be exactly invariant, as now.
- **Raises.**  Unchanged: the subtype may raise fewer exceptions.

## 3. Why pointer types only

The proposal changes typing only where no procedure would need a
different calling sequence.  A value of a pointer type is one address-sized
word whose representation does not depend on the static type: `NIL` is 0
for every pointer type, an object of type `B` is the same pointer whether
viewed as `B` or `A`, and every procedure value (including CM3's closures
for nested procedures passed as parameters) is one word that callers
already treat uniformly, since procedure subtyping on raises sets exists
today.  For the other types that have nontrivial subtyping:

- **Subranges** (`[0..9] <: INTEGER`).  A `VALUE` formal is declared to the
  back end with the formal type's memory type (`Formal.EmitDeclaration`:
  `mtype := info.mem_type`), so a `[0..255]` formal is a one-byte
  parameter and an `INTEGER` formal a word.  M3C writes them as `UINT8` and
  `INT64` in the C prototype; calling one through the other's type is
  wrong on real ABIs (for example, AArch64 leaves the upper bits of a
  narrow argument unspecified).  Results are the same.  Subrange variance
  would need conversion thunks, which Modula-3 has never had (§3.1).
- **`BITS n FOR T`.**  `BITS n FOR T <: T` and back, but a packed formal can
  have a different layout, and "implementations are allowed to forbid VAR
  or READONLY parameters of packed types".  Pointer types are defined as
  unpacked.
- **Arrays** (`ARRAY [0..9] OF T <: ARRAY OF T`).  A fixed array is passed
  differently from an open array (an open array is passed as a dope
  vector), so a procedure taking `ARRAY OF T` cannot be called as one
  taking `ARRAY [0..9] OF T` without converting.  Arrays of pointers stay
  invariant in their element type too, as they are now.
- **Floating-point types, records, sets, enumerations** have no proper
  subtypes apart from packing, so nothing changes for them.

Pointer types are closed downward: a subtype of a pointer type is a
pointer type (`NULL` and the subtypes of references and of procedure
types).  So the rule only ever compares two pointer types.

### 3.1 Non-reference variance and conversions

What it would take to extend variance beyond pointer types, and why this
proposal does not.

**Which subtypes there are.**  Apart from references, objects and procedure
types, Modula-3's subtype relation has only
([Subtyping rules](../reference/subtypes.html)):

- subranges: `T <: U` for ordinal types with the same base type when every
  member of `T` is a member of `U` (`[0..9] <: [0..255] <: INTEGER`);
- packing: `BITS n FOR T <: T` and `T <: BITS n FOR T`;
- arrays: a fixed dimension is a subtype of an open one
  (`ARRAY [0..9] OF T <: ARRAY OF T`), with the same element type.

Floating-point types, records and sets have no proper subtypes except by
packing.  A result can be any type "but an open array type", and two
fixed array types are subtypes only if they have the same shape and
element type, so arrays matter only for parameters.

**Every conversion would be a widening.**  In the sound direction (a
narrower argument passed to a broader parameter, a narrower result
returned where a broader one is expected), a subrange value widens to its
base type, a packed value unpacks, and a fixed array becomes an open array
by building a dope vector.  Nothing would ever need a run-time check.

**Why conversions are needed today.**  m3front declares parameters and
results to the back end at their *in-memory* type, not the full-word type
it uses for expressions:

- formals: `Formal.EmitDeclaration` (`mtype := info.mem_type`) and
  `Variable.Declare` (`Type.CGType (t.type, in_memory := TRUE)`);
- results: `ProcType.CGResult` (`Type.CGType (p.result, in_memory :=
  TRUE)`, with a 1996 comment: so that the Win32 code generator "can
  convert register return values to their full 32-bit width").

So results need converting as much as parameters.  Checked with M3C on
ARM64_DARWIN: `PROCEDURE Small (x: [0..255]): [0..255]` is emitted as
`UINT8 Main__Small (UINT8 x)`, and a call through a procedure variable
casts to `UINT8 (__cdecl*)(unsigned char)`.  A caller that believed the
procedure took and returned `INTEGER` would pass and read 64 bits, and the
C ABIs leave the upper bits of narrow arguments and results unspecified
(AArch64's AAPCS64 explicitly, Apple's variant extending only to 32 bits;
x86-64's psABI by omission, which clang and GCC read differently).  A fixed-array parameter is passed as an address
only; an open-array parameter needs a dope vector (address and lengths).
So a procedure compiled for one of these types cannot be called as if it
had the other.

**The mechanism would be conversion thunks.**  Wherever a procedure value
moves to a wider procedure type, the compiler would substitute a small
procedure with the wider signature that converts each argument, calls the
original, and widens its result.

**Why general procedure-value conversion is ruled out.**

- A thunk for a procedure *value* known only at run time (assigning a
  procedure variable to a variable of a wider type) must capture the
  original, so it is a closure created at run time.  It must outlive the
  assignment, so it lives in the heap; but procedure values are not
  traced references, so the collector cannot see it, keep it alive, or
  free it.
- Procedure equality breaks: after `v := P` with conversion, `v = P` is
  `FALSE`, contrary to the reference's example (`P = q` is `TRUE` after
  `q := P`).
- `NIL` must be tested before wrapping, so that it stays `NIL`.
- Every call through a converted value pays for the extra call.
- Nested procedures passed as parameters alone would be fine: their
  lifetime is bounded by the frame, so a stack closure would do, as CM3
  already builds for them.  But assignment, the common case, is not.

**Overrides only (a possible later extension).**  A method default or
override is a procedure *constant* checked at a known type, so the
compiler could generate one static bridge thunk per override that needs
converting and put the thunk in the method suite: Java's bridge methods
do this for covariant results and erased generics.  Nothing is allocated,
and only `T.m` used as a procedure constant would show the thunk (so
`T.m = P` would be `FALSE`).  This would let an override take
`x: INTEGER` for a method declared with `x: [0..255]`.

**A full-word calling convention.**  If ordinal `VALUE` parameters and
results of non-`EXTERNAL` Modula-3 procedures were passed as full words
(the expression type, `stk_type`), a subrange value would already be a
valid value of its base type, and subrange variance would need no
conversion at all.  `EXTERNAL` procedures would keep C's narrow types.
Packed types and arrays would still need conversion.  That is a change to
the calling convention, so it belongs to the d5.13.0 / MSIR
calling-convention decision (measuring how M3 procedures pass records and
small values), not to this proposal.

**Precedent.**  C# and .NET restrict variance of generic interfaces and
delegates to reference types for the same reason: value types differ in
representation, so variance there would need conversions.

**[Decide] Procedure types as pointer types.**  Including them lets
variance flow through higher-order procedures (§5) and costs nothing, since
procedure values are already compared by the raises rule.  Leaving them
out would make the rule simpler to state but would mean that a parameter
`f: PROCEDURE (x: B)` could not accept a `PROCEDURE (x: A)`, which is the
most useful contravariant case for callbacks.  Recommendation: include
them.

## 4. Parameter names and defaults

Parameter names and defaults are part of a procedure type ("The parameter
names and defaults affect the type of a procedure, but not its value")
but not of "covers": m3front's `ProcType.Subtyper` calls
`FormalsMatch (..., strict := FALSE, ...)`, which ignores names and
defaults, while `EqualChk` uses `strict := TRUE`.  The proposal keeps that.

Defaults are taken from the type through which the procedure is called,
so variance does not disturb them:

```modula-3
PROCEDURE Show (x: REFANY := NIL) = ...
VAR s: PROCEDURE (x: TEXT := "none") := Show;   (* legal under the proposal *)
s ();      (* passes "none", a TEXT, which Show accepts as a REFANY *)
Show ();   (* passes NIL *)
```

A default is checked against its own signature's formal type, and that
type is a subtype of the callee's, so every default a caller can supply is
a member of the callee's formal type.

## 5. Recursion and the direction of variance

Because "covers" compares parameter and result types with `<:`, and those
types may be procedure types, the rule applies recursively, and the
direction flips at each parameter position:

```modula-3
TYPE
  VisitA = PROCEDURE (x: A);
  VisitB = PROCEDURE (x: B);                 (* VisitA <: VisitB *)
  WalkerA = PROCEDURE (v: VisitA);
  WalkerB = PROCEDURE (v: VisitB);           (* WalkerB <: WalkerA *)
```

`VisitA <: VisitB`: a visitor of any `A` can visit `B`'s.
`WalkerB <: WalkerA`: a walker that calls its visitor only with `B`'s can
be given a visitor of any `A`.  So the object type `A`/`B` occurs
covariantly in `WalkerB` (twice reversed).

Recursive procedure types (`TYPE P = PROCEDURE (f: P): P`) make the
subtype check itself recursive.  m3front's `Type.IsSubtype` has no
assumption set (it relies on UIDs, `IsEqual`'s assumptions, and object
supertype chains, which are finite); `ProcType.Subtyper` would need one,
assuming `a <: b` while checking `a`'s components, as `Type.IsEqual` does
with `Type.Assumption`.

## 6. Consequences elsewhere in the language

Each of these is defined through "covers" or `<:`, so their text does not
change:

- **Assignment and parameter passing of procedures.**  More procedure
  values become members of more procedure types.  `NIL` is unchanged.
  The prohibition on assigning local procedures is unchanged.
- **Methods.**  "If proc is non-nil, its first parameter must have mode
  VALUE and type some supertype of T, and dropping its first parameter must
  result in a signature that is covered by sig."  With the new "covers",
  a method default or override may take broader pointer parameters and
  return a narrower pointer result.  The method's own signature, and so
  the static type of `o.m(...)`, does not change; making it change is
  [method result refinement](method-result-refinement.html).
  ```modula-3
  TYPE
    A = OBJECT METHODS copy (): A;  merge (other: B) END;
    B = A OBJECT OVERRIDES copy := CopyB;  merge := MergeAny END;
  PROCEDURE CopyB (self: B): B = ...                (* legal: B <: A *)
  PROCEDURE MergeAny (self: A;  other: A) = ...     (* legal: B <: A *)
  ```
  `b.copy()` still has type `A`.
- **Modules exporting a procedure.**  "The signature in M must be covered
  by the signature in I"; the module may now declare broader pointer
  parameters and a narrower pointer result.  Within M, M's signature
  governs calls; everywhere else, I's.  m3front checks this in
  `Procedure.NoteExport` with `Type.IsAssignable (intf, impl)`, which for
  procedure types reduces to `IsEqual` or `IsSubtype (impl, intf)`: its
  narrowing branch applies only to references, arrays and `ADDRESS`, not
  procedures.  That must stay so: if procedure types were ever treated as
  narrowable, a module could narrow a parameter, which variance would make
  unsound.
- **`NEW` with method bindings** is checked by `ProcType.IsCompatible`, as
  overrides are.
- **Calling conventions.**  The reference does not mention them; CM3's
  `ProcType.Subtyper` and `IsCompatible` require the same calling
  convention (`callConv`), and the proposal keeps that.  `EXTERNAL`
  procedures with pointer parameters have the same C-level types either
  way (a pointer), so a procedure variable of C calling convention may hold
  a procedure with broader pointer parameters, subject to the same
  convention.

## 7. Run time and the back ends

- **No run-time change.**  No typecell, method suite, fingerprint or
  calling sequence changes.  Procedure types have no typecodes;
  `NARROW`, `ISTYPE` and `TYPECASE` do not apply to them.
- **M3C.**  Every reference type is a C typedef of `ADDRESS` (`char*`)
  (`M3C.addressType_define`), so two procedure types that differ only in
  pointer types have the same C function type, and no C-level type
  mismatch arises.
- **MSIRToC (O24)** will write C with real types (fields by member name,
  O25 step 3).  It must then keep one C type for pointer-typed parameters
  and results in *function types*, or cast at each indirect call, since
  ISO C and C++ make a call through a function pointer of incompatible type
  undefined even when every ABI passes the two alike.
- **MSIRToLLVM.**  Pointers are opaque (`ptr`, `ptr addrspace(1)`), so
  nothing changes.
- **Alias information (O25 step 2).**  Under `VALUE`-only variance no
  memory slot is ever accessed through a pointer type other than its own:
  a `VALUE` formal is the callee's own slot, a result is a register or the
  caller's own temporary, and `VAR` and `READONLY` bindings still require
  identical types.  (`NARROW` and assignment copy a pointer *value* from a
  slot of one type into a slot of another; each slot is still accessed at
  its own type.)  So per-type tags for pointer slots stay sound, as O25
  intends.  Contravariant `READONLY` would have broken that (§2, §11).
  Homogeneous generics ([`param-types.html`](param-types.html)) are where
  per-type tags need care: one compiled body accesses a slot of formal type
  `T` for every instance, so its accesses cannot carry the instance's
  type.  They need the two-level scheme: slots of a type-parameter type
  are tagged with the "any traced reference" parent node, of which every
  traced reference type's tag is a child, so they alias every traced
  reference slot and nothing else.

## 8. Compatibility

Every program that is legal today keeps its meaning:

- The new rule only adds pairs to `<:` for procedure types.  Subtyping of
  procedure types affects only whether an assignment, binding, method
  default, override or export is legal; none of these choose between
  alternatives (Modula-3 has no overloading), and procedure types have no
  typecodes to test.
- `Type.IsAssignable` does not narrow procedure types (§6), so no
  assignment that compiled today gains or loses a run-time check.
- Type equality is unchanged, so fingerprints, interface stamps, pickles
  and link-time checks are unchanged.

Programs that change from illegal to legal are those that assign, bind or
override with a procedure whose pointer types differ in the allowed
directions.

## 9. Implementation (m3front)

- **`ProcType.m3`** (about 80 lines): `Subtyper` and `IsCompatible` compare
  results and formals through a helper that allows, for pointer types, the
  result to be a subtype and a `VALUE` formal a supertype (`READONLY` and
  `VAR` formals keep `Type.IsEqual`);
  `FormalsMatch`'s non-strict path takes the direction as an argument.
  `EqualChk` is unchanged.  A recursion guard for recursive procedure types
  (§5).
- **`Type.m3`** (about 15 lines): `IsPointer (t)`: not packed, and
  `IsSubtype (t, Reff.T)` or `IsSubtype (t, Addr.T)` or a procedure type
  (`NULL` is a subtype of both reference roots).
- **No change needed** in `Method.m3`, `New.m3` or `Procedure.m3`: they call
  `ProcType.IsCompatible` or `Type.IsAssignable`.
- **Error messages:** today's messages ("types are not assignable",
  "Method default must be compatible with method signature (2.2.9)") still
  apply; it would help to say which parameter or result fails and in which
  direction.
- **MSIR, the back ends, m3core:** nothing.

## 10. Examples for m3tests (not yet tests)

Legal (a `p` test; expected output in comments):

```modula-3
MODULE Main;
IMPORT IO;
TYPE
  A = OBJECT n: INTEGER END;
  B = A OBJECT END;
  Get  = PROCEDURE (key: B): A;
  Copy = PROCEDURE (x: B := NIL): REFANY;
PROCEDURE GetAny (key: A): B =
  BEGIN RETURN NEW (B, n := key.n + 1) END GetAny;
PROCEDURE CopyAny (x: REFANY): TEXT =
  BEGIN IF x = NIL THEN RETURN "nil" ELSE RETURN "obj" END END CopyAny;
VAR
  g: Get  := GetAny;
  c: Copy := CopyAny;
  b := NEW (B, n := 1);
BEGIN
  IO.PutInt (g (b).n);  IO.Put ("\n");          (* 2 *)
  IO.Put (NARROW (c (), TEXT));  IO.Put ("\n"); (* nil: Copy's default *)
  IO.Put (NARROW (c (b), TEXT)); IO.Put ("\n"); (* obj *)
END Main.
```

Illegal (an `e` test; each line is a separate expected error):

```modula-3
TYPE A = OBJECT END;  B = A OBJECT END;
PROCEDURE FillA (VAR x: A) = BEGIN END FillA;
PROCEDURE PeekA (READONLY x: A) = BEGIN END PeekA;
PROCEDURE TakeB (x: B) = BEGIN END TakeB;
PROCEDURE RetA (): A = BEGIN RETURN NIL END RetA;
PROCEDURE Sub (x: INTEGER) = BEGIN END Sub;
VAR
  v1: PROCEDURE (VAR x: B) := FillA;   (* error: VAR parameters must match *)
  v5: PROCEDURE (READONLY x: B) := PeekA;  (* error: READONLY must match *)
  v2: PROCEDURE (x: A)     := TakeB;   (* error: parameter narrower *)
  v3: PROCEDURE (): B      := RetA;    (* error: result broader *)
  v4: PROCEDURE (x: [0..9]) := Sub;    (* error: not pointer types *)
```

## 11. Not proposed

- Variance for non-pointer types (§3).
- Covariance of `VAR` parameters (never sound).
- **Contravariant `READONLY` parameters (alternative considered).**  It is
  sound for typing: the reference lets the caller choose VAR or VALUE
  binding from its own formal type, and either way the callee only reads a
  member of the caller's formal type, hence of its own; writes to an
  aliased caller variable during the call store members of that variable's
  type, which are members of the callee's too.  CM3 passes every
  `READONLY` formal by address (`Formal.m3`: `indirect := t.mode #
  Mode.mVALUE OR t.openArray`; a VALUE-semantics actual is copied at the
  call site and its copy's address passed), so the callee reads one
  pointer-sized word whatever the static types, and the same code would
  serve.  Rejected (Tony, 2026-12-12) because the callee would read a
  caller's slot of one pointer type through another, which would force
  MSIR's alias information to give all pointer slots one tag (§7), and
  because `READONLY` on a one-word reference is rare and gains nothing
  over `VALUE`.
- Variance of arrays or records in their element or field types.
- Changing a method's signature in a subtype: that is
  [method result refinement](method-result-refinement.html).

## 12. Interaction with parameterised procedures

The parameterised-types proposal infers a call's actual types by exact
matching: "wherever T_i occurs in the formal's type, the type in the same
position of the actual's type is taken for A_i.  It is a static error if
this ... determines two different types for one of them."  Its own
example of the problem is a contravariant parameter:

```modula-3
PROCEDURE Map<A, B> (b: Box(A);  fn: PROCEDURE (x: A): B): Box(B);
PROCEDURE Lookup (x: REFANY): Name;
VAR t: Box(TEXT);
... Map (t, Lookup) ...
```

Exact matching takes `A = TEXT` from `b` and `A = REFANY` from `fn`, and
reports an error.  Under this proposal `Lookup`'s type is a subtype of
`PROCEDURE (x: TEXT): Name`, so the call is meaningful with `A = TEXT`,
`B = Name`.  Inference must then solve constraints instead of matching:

- Walk each formal's type against the actual's type, tracking *polarity*:
  positive at the top of a `VALUE` or `READONLY` formal of the call (an
  actual need only be assignable to such a formal; this is ordinary
  binding, not variance) and in results of procedure types; negated in
  each `VALUE` parameter position of a procedure type; and *invariant*
  in `READONLY` and `VAR` parameter positions of procedure types, inside
  instances (`Box(A)`: instances are invariant), in `VAR` formals of the
  call, and in arrays, records and non-pointer types.
- An invariant occurrence gives `A_i = X`; a positive one gives the lower
  bound `X <: A_i` (the actual's type must be a subtype); a negative one
  the upper bound `A_i <: X`.
- Choose `A_i`: the equality if there is one, checked against the bounds;
  otherwise the lower bound that is a supertype of all the other lower
  bounds; otherwise, with only upper bounds, the upper bound that is a
  subtype of all the others.  If no such bound exists, or the choice
  violates a bound, it is a static error and the caller writes the actual
  types explicitly.

For `Map (t, Lookup)`: `A = TEXT` (invariant, from `Box(A)`), `A <: REFANY`
(negative, from `fn`'s parameter), `Name <: B` (positive, from `fn`'s
result).  So `A = TEXT`, `B = Name`.

Choosing among bounds without computing joins keeps inference predictable;
Modula-3's single inheritance would allow joins of object types, but
opaque types and `REFANY`/`ADDRESS` make a general join awkward.
**[Decide]** whether to accept only this "one bound dominates" rule.
If both proposals are adopted, `param-types.html` §3's inference paragraph
is replaced by this one.

## 13. Open decisions

0. ~~Which parameter modes are contravariant~~: **decided (Tony,
   2026-12-12)**: `VALUE` only; `READONLY` and `VAR` stay invariant (§2,
   §11).
1. Include procedure types among the pointer types (§3).  Recommendation:
   yes.
2. Inference rule for parameterised procedures (§12): "one bound
   dominates", no joins.  Recommendation: yes.
3. Order: adopt this proposal independently of parameterised types (it
   stands alone), then method result refinement on top of it.
