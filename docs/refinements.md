# Refinement Types — Design Document

This document sketches the design of refinement types in Rox. It is a
living document. The semantic parts that we expect to pin down through
implementation experiments are called out explicitly as **Open Questions**.

## Goals and Non-Goals

Goals:

- A decidable refinement logic, discharged by an external SMT solver.
  Refinement formula bodies `φ` are quantifier-free. Left-refinements
  are disjunctions of existentially-prefixed formulas; right-refinements
  are conjunctions of universally-prefixed formulas. All of this
  structure is eliminated during VC reduction (case-split, conjunct-
  split, skolemization), so the VCs that reach SMT are themselves
  quantifier-free. This works because subtyping judgements are always
  oriented L ≤ R (see [Polarity](#polarity)).
- Refinements on every type. `{v : τ | φ}` is a valid form for every
  `τ` in the type algebra — bases, arrows, tuples, constructors, type
  variables.
- Structural subtyping inference in the technical sense: the only
  subtyping constraints that survive to the solver are on leaves (type
  variables); compound shapes decompose via their variance rules. The
  refinement wrapper is handled by emitting a VC and recurring
  structurally on the body.
- Polarity-based internal type algebra (see [Polarity](#polarity)): left
  and right types with skolemizable quantifier prefixes. Polarity is
  internal; users only ever write *core* types.
- User-defined functions usable inside refinement predicates.
- Facts brought into scope explicitly by the user when needed to prove a
  subtyping obligation.

Non-goals:

- Quantifiers inside formula bodies `φ`. Only the refinement-wrapper
  prefixes are quantified.
- Non-linear arithmetic in the logic (`*`, `/` are excluded).
- Automatic axiomatisation of arbitrary user code.
- Proof terms / tactic languages.

## Surface Syntax

The surface language is extended with refined types, dependent arrows,
dependent constructor payloads, and variance annotations. Everything
the user writes is a *core* type (see [Polarity](#polarity)) — no
quantifier prefix, no left/right distinction. The polarity machinery
is entirely internal to inference.

### Refined types

```
{v : τ | φ}
```

- `τ` is a type expression (possibly refined or compound).
- `φ` is a formula (see below). It contains ordinary Rox expressions, required to type-check
  at `bool` under the extended environment `Γ, v : τ`.
- `{v : τ | true}` and `τ` are interchangeable.

### Dependent arrows

```
(x : τ) -> σ
```

- `x` is a value binder that is in scope in `σ` (and in `σ`'s
  refinement predicates).
- When `x` is not referenced in `σ`, this is equivalent to the familiar
  non-dependent `τ -> σ`. Non-dependent arrows keep their own separate
  representation in the type algebra though because they are can be handled
  more efficiently.

### Tuples

Tuples are non-dependent:

```
τ₁ * τ₂ * ... * τₙ
```

Dependent products — where later components mention earlier binders —
are not available as free-standing tuple types. They appear only as
the payload of a variant constructor (see below). This is a
deliberate restriction: it keeps tuple inference entirely in the
non-dependent fragment, and moves all dependent-product inference
into the variant-type machinery where the constructor's declaration
fixes the dependency structure up front.

### Dependent constructor payloads

Constructors in a `type` declaration may take a dependent-product
payload:

```
type t = C of (x₁ : τ₁) * ... * (xₙ : τₙ) * σ
```

- Each `xᵢ` is a value binder for the corresponding component, in
  scope in the remaining component types (`τᵢ` is in scope in
  `τᵢ₊₁`, ..., `τₙ`, `σ`, and in any refinement predicates they
  contain).
- The dependency structure is fixed by the declaration, so inference
  for values of type `t` uses the known shape directly: no
  dependent-product inference is needed at use sites.
- Non-dependent constructor payloads `C of τ₁ * ... * τₙ` remain the
  common case and are a degenerate form of the above.

### Variance annotations

Type parameters in `type` declarations may carry an explicit variance
annotation:

```
type (+'a) list = Nil | Cons of 'a * 'a list
type (-'a, +'b) fn = ...
```

- `+` covariant, `-` contravariant, no prefix means "infer".
- Inferred variance is computed by a fixpoint over the declaration
  body; declared annotations override inferred variance (but must be
  sound with respect to the body — a declared `+` on a parameter that
  appears contravariantly in the body is a type error).

## The Refinement Logic

### Terms

Refinement terms are Rox expressions. No separate term grammar is
introduced: anything the core language can write is (in principle) a
refinement term, modulo the well-formedness rules below. The logic
layer does not restrict the term grammar itself — the SMT encoding
decides what is soundly expressible.

### Formulas

Refinement predicates are the bool-typed subset of terms, extended with
a logical equality that is not part of the surface language:

```
φ ::= t = t             -- logical equality (polymorphic, logic-only)
    | t                 -- bool-typed Rox expression used as an atom
    | φ && φ
    | φ || φ
    | not φ
    | φ ==> φ
```

Logical `=` is deliberately distinct from the language-level `=`, which
exists only at `int`. Logical `=` is polymorphic and available at every
sort the encoding supports.

**Well-formedness for refinement bodies.** A refinement `{v : τ | e}`
is well-formed iff `e` type-checks at `bool` under `Γ, v : τ`.

### What the logic does *not* include

- Quantifiers inside `φ`. Existential/universal quantifiers appear only
  as *prefixes* on refinement wrappers, and only in positions where they
  can be eliminated by skolemization during VC generation
  (see [Polarity](#polarity)).
- Multiplication or division.
- Recursion at the logical level — recursive functions from the source
  language appear in the logic only via the encoding of user-defined
  functions (see open questions).

## Polarity

The type algebra internally distinguishes **left types** and **right
types** by the side of a subtyping judgement on which they can appear:

- A left type describes a value we *have* and can appear on the left of
  `≤`.
- A right type describes a value we *expect* and can appear on the right
  of `≤`.

Every subtyping judgement in Rox is of the shape `Γ ⊢ L ≤ R`; the rules
preserve this shape via decomposition (with polarity flipping at
contravariant positions).

The intersection is the set of **core types**, and core types are the
*only* types users ever write. The polarity machinery exists so that
refinement wrappers can carry quantifier prefixes in a way that
skolemizes cleanly, without ever exposing quantifiers in either the
surface syntax or the formulas sent to SMT.

### Grammar

`C` ranges over core types, `L` over left types, `R` over right types.
The refinement wrapper is just another type former and can wrap any
type.

```
L  ::=  α                                             left-type variable
     |  (x : R) → L                                   arrow (arg flips polarity)
     |  L × … × L                                     tuple (non-dependent)
     |  (τ₁, …, τₙ) c                                 constructor per variance:
                                                          vᵢ = + :  τᵢ = Lᵢ
                                                          vᵢ = − :  τᵢ = Rᵢ
                                                          vᵢ = = :  τᵢ = Cᵢ
     |  {v : L | ψ_L}                                 refinement

ψ_L ::=  σ_L  ||  …  ||  σ_L                          disjunction of existentials (m ≥ 1)
σ_L ::=  ∃ x₁ : L₁, …, xₙ : Lₙ . φ                    existentially quantified QF body
                                                      (n ≥ 0; empty prefix gives bare φ)

R  ::=  α
     |  (x : L) → R
     |  R × … × R                                     tuple (non-dependent)
     |  (τ₁, …, τₙ) c  per variance (L/R swapped from the L case)
     |  {v : R | ψ_R}

ψ_R ::=  σ_R  &&  …  &&  σ_R                          conjunction of universals (m ≥ 1)
σ_R ::=  ∀ x₁ : L₁, …, xₙ : Lₙ . φ                    universally quantified QF body
                                                      (n ≥ 0; empty prefix gives bare φ)

C  =  L ∩ R   — types that live in both grammars; what the user writes
```

Constructor declarations — but not free-standing tuple types — may
take dependent-product payloads: the declaration
`type t = C of (x₁ : τ₁) * … * (xₙ : τₙ) * σ` introduces a constructor
whose argument binds `x₁ … xₙ` so that later components may refer to
earlier ones. The dependency structure is fixed by the declaration,
not inferred at use sites; this is what makes dependent products
tractable in our setting.

There is no distinction between a "base" type and a refinable type.
Any type may be wrapped by a refinement, and refinements may be nested
(`{v : {v' : τ | φ'} | φ}` — though inference will usually flatten such
nestings). The LiquidTypes-style restriction to base-typed refinements
is deliberately absent.

Core types are those without any quantifier prefix on any refinement
they contain, and whose sub-trees all sit in the intersection `L ∩ R`
(i.e. recursively: contravariant positions contain core types, and so
on).

### Quantifier prefixes — intuition

**Existential on the left.** A value of left type
`{v : τ | ∃ x : L. φ[x, v]}` is known to have been constructed
from *some* witness `x : L` satisfying `φ[x, v]`. During subtyping,
the existential is skolemized: we introduce a fresh constant `x` into
the context and add `φ[x, v]` as a hypothesis. This is sound because
the witness truly exists.

**Disjunction on the left.** A value of left type
`{v : τ | σ₁ || … || σₘ}` is known to satisfy one of the σᵢ, but we
do not know which. During subtyping, each disjunct produces an
independent obligation (case-split): we must establish the target
under the hypothesis from σᵢ for every i. Each σᵢ is then skolemized
individually.

**Universal on the right.** A demand for a right type
`{v : τ | ∀ x : L. φ[x, v]}` is a demand that `φ[x, v]` hold *for every*
`x : L`. During subtyping, the universal is skolemized: we introduce a
fresh constant `x` into the context, and the remaining obligation is to
prove the quantifier-free body for that arbitrary `x`. This is sound
because proving a statement for a fresh constant proves it universally.

**Conjunction on the right.** A demand for a right type
`{v : τ | σ₁ && … && σₘ}` is a demand that every σⱼ hold. During
subtyping, each conjunct produces an independent obligation, and each
σⱼ's universal prefix is then skolemized individually.

All prefixes and disjunction/conjunction structure are eliminated
before we hit SMT. The solver sees only quantifier-free formulas.

### Where prefixes come from

Users don't write them; they arise during inference. The main sources:

- Decomposing a subtyping obligation into pieces where some components
  mention dependent binders whose types or existence must be tracked.
- Constructor subtyping with refined payloads: a value `Some e` known to
  have been built from some payload of type `τ` contributes an
  existential prefix at the `'a option` left-type for that payload.
- Arrow decomposition under dependent binders, and constructor
  decomposition with dependent payloads, where polarity flips and
  universal/existential prefixes can appear symmetrically on the two
  sides.

Users see only core types because the result types that appear in `val`
signatures are core by construction (they're what the user wrote), and
polarity-specific machinery is reserved for the internal subtyping
pipeline.

### Only L ≤ R judgements arise

The restriction that users write only core types is what makes the
polarity machinery tractable. Subtyping judgements are always of the
form L ≤ R — LHS is always a left type (a value we have), RHS is
always a right type (a value we expect). Hypothetical L ≤ L or
R ≤ R obligations cannot in general be discharged by skolemization
(an existential on the RHS is not skolemizable, nor is a universal on
the LHS), so the design simply avoids ever generating them: every
subtyping obligation that inference produces either comes from a
user-written core type (which sits in both grammars and can be used
as either L or R) or from a decomposition step that preserves the
L-on-left / R-on-right orientation.

## Type Well-Formedness

A type `τ` is well-formed in an environment `Γ` when:

- Each refinement term type-checks at `bool` in the appropriate
  extended environment.
- Dependent binders are in scope only within the type following them
  (`(x : τ) -> σ` has `x` in scope in `σ`; `(x : τ) * σ` has `x` in
  scope in the remaining components).
- Quantifier-prefix bound variables are in scope in the wrapped
  refinement body.
- The polarity discipline of the grammar is respected: contravariant
  positions (arrow domain, variance `−` constructor arguments) flip
  polarity; invariant positions require core types.
- Variance annotations on type constructors are consistent with the
  positions of their parameters in the declaration body.

## Structural Subtyping (Skeleton)

Subtyping judgement: `Γ ⊢ L ≤ R`. The skeleton below covers the
non-experimental structural rules; the refined-compound and type-
variable-against-compound cases produce the open questions listed
afterwards.

### Right-refinement

There is exactly one rule for a refinement on the right. It peels the
outer RHS refinement off, requires the LHS to subtype the underlying
RHS, and emits a VC that must hold under the LHS type (so the LHS's
refinements, at any nesting depth, become hypotheses for the VC
solver).

```
[Refine-R]
  Γ ⊢ L ≤ R                    Γ, v : L  ⊨  ψ_R
  ─────────────────────────────────────────────
  Γ ⊢ L  ≤  {v : R | ψ_R}
```

Repeated application peels nested refinements on the RHS one layer at
a time. The VC is processed by the rules in [Verification
Conditions](#verification-conditions-vcs), which case-split on LHS
disjunctions, conjunct-split on RHS conjunctions, and skolemize the
surviving ∃/∀ prefixes before reaching SMT.

### Left-refinement (drop)

When the RHS is a concrete structural shape (not itself a refinement),
there is one rule per shape, each of which *discards* the LHS
refinement. This is sound because subtyping is information loss:
whatever ψ_L said about v is strictly more than the unrefined RHS
requires.

```
[Drop-L-arrow]
  Γ ⊢ L ≤ (x : R_dom) → R_cod
  ─────────────────────────────────────────────
  Γ ⊢ {v : L | ψ_L}  ≤  (x : R_dom) → R_cod

[Drop-L-tuple]
  Γ ⊢ L ≤ R₁ × … × Rₙ
  ─────────────────────────────────────────────
  Γ ⊢ {v : L | ψ_L}  ≤  R₁ × … × Rₙ

[Drop-L-con]
  Γ ⊢ L ≤ (τ₁, …, τₙ) c
  ─────────────────────────────────────────────
  Γ ⊢ {v : L | ψ_L}  ≤  (τ₁, …, τₙ) c
```

These fire only when the RHS is concrete. Against a type variable on
the RHS, the refinement is not dropped; it is kept and propagates
through the leaf-constraint machinery.

### Arrow decomposition (contravariant argument, polarity flips)

```
[Arrow]
  Γ ⊢ L_dom ≤ R_dom        Γ, x : L_dom ⊢ L_cod ≤ R_cod
  ─────────────────────────────────────────────────────────
  Γ ⊢ (x : R_dom) → L_cod   ≤   (x : L_dom) → R_cod
```

Note the polarity on the domain: the LHS arrow's argument position
carries a *right* type (it is a bound on what the function accepts),
and the RHS arrow's argument position carries a *left* type (it
describes the value the caller offers). The premise `L_dom ≤ R_dom`
is therefore a properly-oriented `L ≤ R` subtyping.

### Tuple decomposition (per-component, non-dependent)

```
[Tuple]
  Γ ⊢ L₁ ≤ R₁   …   Γ ⊢ Lₙ ≤ Rₙ
  ───────────────────────────────────
  Γ ⊢ L₁ × … × Lₙ   ≤   R₁ × … × Rₙ
```

Both sides must have the same arity. Dependent products do not arise
here because the grammar restricts free-standing tuples to the
non-dependent form; dependent-product payloads live inside variant
constructors and are handled by the constructor rule.

### Constructor decomposition (per declared variance)

```
  for each i, according to variance v_i:
     v_i = + :  Γ ⊢ L_i ≤ R_i
     v_i = − :  Γ ⊢ L_i ≤ R_i     (in flipped positions of the grammar)
     v_i = = :  Γ ⊢ L_i ≤ R_i     and     Γ ⊢ R_i ≤ L_i
                (both sides forced into core at invariant positions)
  ─────────────────────────────────────────────────────────────────
  Γ ⊢ (τ₁, …, τₙ) c   ≤   (σ₁, …, σₙ) c
```

### Variable splitting

When a unification variable meets a structural shape on the other side,
it is split to match, using the appropriate polarity at each hole:

```
  'a ≤ (x : R_dom) → L_cod
     ⇒   'a := (x : R_dom) → 'b,  continue with 'b ≤ L_cod

  'a ≤ L₁ × … × Lₙ
     ⇒   'a := 'b₁ × … × 'bₙ,  continue with 'bᵢ ≤ Lᵢ

  'a ≤ (τ₁, …, τₙ) c
     ⇒   'a := ('b₁, …, 'bₙ) c,  continue per variance
```

The dependent-arrow case needs care: the fresh `'c` for the codomain
would need to live at `'a`'s level but also under the scope of the
dependent binder `x`. Our type algebra can't represent that directly,
so we create `'c` at the level of the original arrow (inside the
binder), perform decomposition, and afterwards run `update_level` on
the resulting type to lift any remaining variables up to `'a`'s level.

Subtyping between two type-variable leaves is not decomposed further;
it becomes a leaf constraint retained for the leaf solver and
contributing to the VC context. Refinements on arbitrary compound
types are not themselves leaves: `[Refine-R]` peels refinements off
the right, and `[Drop-L-*]` discards refinements on the left when
the right is a concrete shape. The only constraints that ultimately
reach the leaf solver are on type variables (possibly with accumulated
refinement bounds).

### Open questions

- **Refinement subtyping on compound types.** `[Refine-R]` peels RHS
  refinements one layer at a time, and `[Drop-L-*]` discards LHS
  refinements once the RHS is concrete. The interesting question is: how
  do refinements interact with structural decomposition? Settled in code
  as we implement the solver.

- **Encoding of user-defined functions in the logic.** Options on the
  table include: uninterpreted function symbols with no axioms;
  on-demand unfolding at call sites; measure-style declarations.

- **Fact-in-scope mechanism.** Rox intends to require explicit user
  action to bring a fact into the VC context. The surface syntax and
  semantics of this mechanism (e.g. an `unfold` form, `let`-bindings
  introducing their definitional equality, a dedicated `fact`
  declaration) are deliberately unfixed.

- **When is a dependent arrow type "known" at an application site?**
  See [Inferring dependent function and product
  types](#inferring-dependent-function-and-product-types). A working
  definition needs to preserve principality of type inference.

## Verification Conditions (VCs)

Type inference emits VCs as a side-output alongside its usual mutation-
based work. A VC has the shape:

```
Γ  ⊢  ψ_L  ⊨  ψ_R
```

where:

- `ψ_L` is a disjunction of existentially-prefixed QF formulas
  (from the LHS of a subtyping obligation).
- `ψ_R` is a conjunction of universally-prefixed QF formulas
  (from the RHS of a subtyping obligation).
- `Γ` is *not* the full typing environment. It contains only:
  - **Path conditions** accumulated from enclosing `if`/`match`
    branches (e.g. the scrutinee-equality and branch-guard facts that
    are in force at the point of the subtyping obligation).
  - **Type bindings `x : L` for the free variables actually
    mentioned in `ψ_L`, `ψ_R`, or the path conditions** — and nothing
    more. If the enclosing program has dozens of in-scope `let`-bound
    names that the formulas do not mention, those bindings do not
    appear in Γ.
  - Facts introduced by the (yet-to-be-designed) fact-in-scope
    mechanism.

Exposing only the free variables of the formulas (plus path conditions
and explicitly-introduced facts) is a deliberate design choice:
flooding SMT with the entire lexical environment makes the system
fragile — small, semantically irrelevant changes to the program can
alter the discharge of a VC, and the solver's performance degrades
unpredictably. Keeping Γ minimal makes the dischargeability of a VC
a local property of the subtyping obligation itself.

### VC reduction

Before hitting SMT, a VC is reduced by the following rules. The
reduction preserves validity and produces QF obligations.

```
[VC-Disjunct-L]
  for each i = 1..m:  Γ  ⊢  σᵢ  ⊨  ψ_R
  ────────────────────────────────────────────
  Γ  ⊢  σ₁ || … || σₘ   ⊨   ψ_R

[VC-Conjunct-R]
  for each j = 1..n:  Γ  ⊢  σ_L  ⊨  σⱼ
  ────────────────────────────────────────────
  Γ  ⊢  σ_L   ⊨   σ₁ && … && σₙ

[VC-Skolem-L]
  Γ, x̄ : L̄  ⊢  φ  ⊨  σ_R
  ─────────────────────────────────────
  Γ  ⊢  ∃ x̄ : L̄. φ   ⊨   σ_R

[VC-Skolem-R]
  Γ, x̄ : L̄  ⊢  σ_L  ⊨  φ
  ─────────────────────────────────────
  Γ  ⊢  σ_L   ⊨   ∀ x̄ : L̄. φ

[VC-SMT]
  Γ  ⊨_SMT  φ_L ⇒ φ_R
  ────────────────────────
  Γ  ⊢  φ_L  ⊨  φ_R
```

The disjunct- and conjunct-split rules fan the VC out into multiple
independent obligations. The skolem rules extend `Γ` with fresh
constants. After all four are applied exhaustively, every leaf
obligation is a QF implication between QF formulas, which is what
is sent to SMT.

VCs are discharged by a separate pass that translates each leaf QF
obligation to SMT-LIB2 and calls out to an external solver. Inference
itself does not block on SMT results.

**Open question.** Whether VC discharge happens eagerly during
inference, batched at the end of a `val`, or batched at the end of the
program. Probably end-of-program for simplicity; open for revision.

## Base Type Encoding

The encoding of base-type values into the SMT logic is chosen so that
two terms are interchangeable in the logic only when they are equal in
a way that corresponds to definitional equality of a dependent type
theory — never through case analysis on a bounded finite domain.

### Guiding principle

For booleans, `x : bool` ranges over a sort in which `true` and `false`
are not known to be the only inhabitants. `x = true ∨ x = false` is
not derivable unless the user brings it into scope as a fact.

For integers, `x : int` ranges over a sort in which `2 ≤ x ≤ 3` does
not imply `x = 2 ∨ x = 3`, while `x = 3` itself still pins `x` down
for reduction purposes.

### Sorts and primitive symbols

Source `int` is compiled into a dedicated uninterpreted sort:

```
RInt                       -- the sort source `int` compiles to
Lit   : Int → RInt         -- injection of SMT-Int values
value : RInt → Real        -- real-shadow projection
inv   : Real → RInt        -- left inverse of value (encoding device)
add   : RInt × RInt → RInt
sub   : RInt × RInt → RInt
neg   : RInt → RInt
```

`Int` and `Real` are the SMT-LIB built-in arithmetic sorts; everything
else is uninterpreted. Keeping `Lit` and the operations uninterpreted
is what makes E-matching triggers reliable: triggers can pattern-match
on `Lit(k)` and on `f(Lit(k))` shapes without depending on whether the
solver's arithmetic preprocessing happens to preserve the structure.

### Bounds

Source `int` is a machine integer of fixed width. Let `MIN`, `MAX`
denote the bounds (e.g. `MIN = -2^63`, `MAX = 2^63 - 1` for signed
64-bit). A single global axiom restricts every `RInt` value:

```
∀x : RInt.  MIN ≤ value(x) ≤ MAX
```

This holds for variables, literals, and results of operations alike.

### Consistency and injectivity axioms

```
[Lit-consistency]  ∀k : Int. (MIN ≤ k ≤ MAX) ⇒ value(Lit(k)) = to_real(k)

[value-injective]  ∀x : RInt. inv(value(x)) = x
                   [trigger: value(x)]
```

`Lit`-consistency relates `Lit` to the standard SMT-LIB integer
embedding, guarded so it does not contradict the bound axiom under
symbolic `k` (for E-matching of recursive function bodies).

The `inv` axiom is a left-inverse formulation of `value` injectivity:
if `value(x) = value(y)` then by congruence `inv(value(x)) =
inv(value(y))`, hence `x = y`. This is preferred to the binary
quantifier `∀x, y. value(x) = value(y) ⇒ x = y`, which has a
multi-pattern trigger and instantiates quadratically. `inv`'s
behaviour on Reals outside the image of `value` is unconstrained.

**Crucially absent.** No axiom forces `RInt` to coincide with the
image of `Lit`. There is no `∀x : RInt. ∃k : Int. x = Lit(k)`. That
omission is what keeps the no-enumeration property: models exist in
which `RInt` contains elements whose `value` is any real in
`[MIN, MAX]`, including non-integer reals, so `2 ≤ value(x) ≤ 3`
admits a counter-model where `x ≠ Lit(2)` and `x ≠ Lit(3)`.

### Conditional arithmetic axioms

Each arithmetic operation's value-equation is guarded by "the
mathematical result is in range":

```
∀x, y : RInt.  (MIN ≤ value(x) + value(y) ≤ MAX)
              ⇒  value(add(x, y)) = value(x) + value(y)

∀x, y : RInt.  (MIN ≤ value(x) - value(y) ≤ MAX)
              ⇒  value(sub(x, y)) = value(x) - value(y)

∀x : RInt.     (MIN ≤ -value(x) ≤ MAX)
              ⇒  value(neg(x)) = -value(x)
```

When the guard holds, the operation behaves as ordinary integer
arithmetic. When it fails (overflow), the equation does not fire and
`value(add(x, y))` is unconstrained beyond the global bound. This
realises the "if it wraps, we know nothing" semantics: the encoding
loses precision rather than asserting a falsehood.

Multiplication and division are excluded from the logic entirely, so
no axioms are introduced for them.

### Encoding of source operators

For source `int` terms:

| Source | SMT |
|---|---|
| literal `n` | `Lit(n)`  (with `n : Int`, `MIN ≤ n ≤ MAX`) |
| variable `x : int` | fresh `x : RInt` |
| `x + y` | `add(x, y)` |
| `x - y` | `sub(x, y)` |
| `-x` | `neg(x)` |
| user-defined `f x` | `f(x) : RInt`, with axioms encoding `f`'s body |

For comparisons in refinement bodies (atomic refinement formulas):

| Source | SMT |
|---|---|
| `a = b` | `a = b` (RInt equality — strong; gives pinning and E-matching) |
| `a < b` | `value(a) + 1 ≤ value(b)` |
| `a > b` | `value(a) ≥ value(b) + 1` |
| `a ≤ b` | `value(a) ≤ value(b)` |
| `a ≥ b` | `value(a) ≥ value(b)` |

The `+ 1` shifts for strict comparisons are real-valued (LRA), not
machine-arithmetic; they cannot themselves overflow.

### Properties

**Pinning.** Source `x = 3` translates to `x = Lit(3)`. The E-graph
identifies them; any trigger of the form `f(Lit(k))` fires on `f(x)`
with `k = 3`.

**Reverse pinning.** If real-side reasoning derives `value(x) = 3`,
and `Lit(3)` is in the E-graph, then `value(Lit(3)) = 3` (by
`Lit`-consistency) and `value` injectivity gives `x = Lit(3)`. The
trigger fires.

**No enumeration.** `2 ≤ value(x) ∧ value(x) ≤ 3` does not derive
`x = Lit(2) ∨ x = Lit(3)`, because `value` is not surjective onto
`Lit(Int)` in any forced way.

**E-matching selectivity.** Recursive-function axioms triggered on
`f(Lit(k))` fire only when the argument is identified with a `Lit(_)`
term. In practice this happens only when the source pinned the
argument to a concrete integer (directly, by reverse pinning, or by
arithmetic propagation from pinned arguments). The free variable `k`
in a successful match is always bound to a concrete `Int`, so
recursive axioms terminate provided their own guards do.

**Successor reasoning.** The strict-to-successor translation gives:

- Off-by-one for symbolic bounds: `0 ≤ i ∧ i < n` becomes
  `0 ≤ value(i) ∧ value(i) + 1 ≤ value(n)`.
- "No integers between consecutive integers": `a < z ∧ z < a + 1`
  translates to a QF_LRA contradiction.
- Transitive chaining: `a < b ∧ b < c` gives `value(a) + 2 ≤ value(c)`.

It leaves the enumeration case-splits disabled: `2 ≤ v ∧ v ≤ 3`
contains no strict comparison, so nothing derives `v = Lit(2) ∨ v =
Lit(3)`.

### Soundness

- **The bound axiom is sound** because machine integers are by
  definition in `[MIN, MAX]`.
- **Conditional arithmetic axioms are sound** because they only assert
  the math equation when the math result actually fits in `[MIN, MAX]`
  — i.e. when the machine result agrees with the math result. Outside
  that range no equation is asserted, so nothing false is derivable.
- **`value` injectivity is sound** as long as no axiom forces `RInt`
  to coincide with `image(Lit)`.
- **The strict-to-successor translation is sound** at integer
  arguments: source-level integers satisfy `a < b  ⇔  a + 1 ≤ b`, so
  the encoded form is logically equivalent to the source meaning.

### Classical-equivalence traps and normalisation

Three pairs of refinement formulas are classically equivalent at `int`
but translate to different SMT formulas under the rules above:

| Source A | Source B | Equivalent classically? | Equivalent after translation? |
|---|---|---|---|
| `a < b` | `¬(a ≥ b)` | yes | no — A is strong, B is weak |
| `a ≤ b` | `a < b ∨ a = b` | yes | no — B is strong, A is weak |
| `a < b` | `a ≤ b ∧ a ≠ b` | yes | no — A is strong, B is weak |

By contrast, the shifts `a < b ≡ a + 1 ≤ b ≡ a ≤ b − 1` and
`a ≤ b ≡ a < b + 1` are safe: they translate to equivalent SMT
formulas.

To keep the classical equivalences intact for the user, refinement
bodies are normalised before translation:

- Push negations inward so that no comparison sits under `¬`.
- Rewrite `a ≤ b ∧ a ≠ b` to `a < b`, and `a < b ∨ a = b` to `a ≤ b`.
- Other surface rewrites that preserve classical meaning at `int` but
  would change the SMT reading.

The normaliser is part of the encoding function, not a user-visible
pass.

### VC implications

Using arithmetic in a refinement produces an extra side condition: to
learn `value(add(x, y)) = value(x) + value(y)`, the VC must discharge
the no-overflow guard `MIN ≤ value(x) + value(y) ≤ MAX`. In practice:

- Refinements that already bound their variables discharge the guard
  automatically by LRA.
- Refinements that don't leave arithmetic operations effectively
  opaque — the user knows only `value(add(x, y)) ∈ [MIN, MAX]`, not
  its actual value, until they constrain the inputs.
- "No overflow" certification of a function falls out as the
  conjunction of its arithmetic guards.

## SMT Backend

The backend is an abstract interface:

```ocaml
module type Smt_backend = sig
  val check_valid : context -> formula -> [ `Valid | `Invalid | `Unknown ]
end
```

- A production backend pipes SMT-LIB2 to `z3 -in`.
- A stub backend for tests handles trivial cases (syntactic equality,
  obvious contradictions) and returns `Unknown` otherwise.
- The *encoding function* — from Rox terms/types/formulas to SMT-LIB2 —
  is the main place where experimental decisions live, and is expected
  to evolve as the open questions are resolved.

## Inference and Generalization

Inference remains mutation-based (the existing `unify.ml` / `infer_*`
style). The additions are:

- A subtyping pass that extends unification with the decomposition
  rules above, producing leaf constraints.
- VC emission during inference (on `match`, `if`, `val` with declared
  refinement, explicit fact-introduction forms, etc.).
- Generalization that, in addition to quantifying type variables,
  preserves leaf refinement bounds that survive solving.

### Inferring dependent function and product types

**Dependent products.** Free-standing dependent tuples are not part of
the grammar; dependent products occur only as constructor payloads
within declared variant types. The dependency structure is fixed by
the type declaration, so uses of a constructor — at construction sites
and in pattern matches — inherit the declared shape directly. There is
no dependent-product inference to perform at use sites.

**Dependent arrows: definitions.** At a function definition, the
dependent arrow type can be read off the binder structure of the
definition: if the parameter is named `x` and the body's inferred
type mentions `x`, the result type depends on `x`. Inference at
definitions is straightforward.

**Dependent arrows: applications.** Inferring a dependent-arrow type
from call sites alone is undecidable in general. Rox therefore treats
function applications as non-dependent *unless* the dependent arrow
type is already known at the application site. "Already known" is the
operative phrase and carries most of the design weight: what does it
mean to "know" a dependent arrow type, in a way that keeps principal
types?

- Too permissive a notion of "known" breaks principality — two
  interleavings of inference could produce different principal types
  for the same program.
- Too restrictive a notion rejects obviously reasonable programs
  (e.g. applying a function whose signature was declared in the same
  module).

This is deliberately left as an **open design question**. We have a
working approach in mind but prefer to pin it down in code, where the
interaction with polymorphism, generalization, and variable splitting
can be tested against real examples.

## Examples (Aspirational)

Once the machinery is in place, we expect programs like the following
to type-check:

```rox
val abs : int -> {v : int | v >= 0}
val abs x =
  if x < 0 then 0 - x else x end

val safe_div : int -> {v : int | v <> 0} -> int
val safe_div x y = x / y

val five_nonzero = safe_div 10 5   (* requires a fact 5 <> 0 in scope *)
```

The exact spelling of "bringing `5 <> 0` into scope" is one of the open
questions this document tracks.

## Status

This document is the opening sketch. It will be revised as the phased
plan in `Project.md` progresses and as the open questions are settled.

