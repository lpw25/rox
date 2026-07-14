# Rox

Rox is a toy ML language with Hindley-Milner type inference, designed for experimenting with refinement types before integrating them into the OxCaml language.

## Mandatory Code Hygiene

- **Every `.ml` file MUST have a corresponding `.mli` file.** Never create an `.ml` file without also creating its `.mli`. This applies to all library modules — no exceptions. The `.mli` should expose only the public API.
- **Menhir runs with `--strict`** — all parser warnings are errors. The grammar must be conflict-free.
- **Docstring comments (`(** ... *)`) must NOT precede `let%expect_test`** — use `(* ... *)` instead (ppx_inline_test bug on OCaml 4.14).

## Repository Structure

```
rox/
├── lib/                    Core type-checker library
│   ├── level.ml(i)         Abstract Level.t for let-polymorphism and scope
│   ├── ident.ml(i)         Identifier system with unique stamps and Ident.Map
│   ├── ast.ml(i)           Abstract syntax tree
│   ├── typed_ast.ml(i)     Type-annotated AST (names resolved to idents, every node typed)
│   ├── types.ml(i)         Internal types (ty, scheme) and semantic forms (expr, pattern, formula)
│   ├── print.ml(i)         Type and semantic-form pretty-printing
│   ├── env.ml(i)           Typing environment; Env.initial binds built-in types and operators
│   ├── unify.ml(i)         Unification, generalization, instantiation
│   ├── infer_error.ml(i)   Type_error exception
│   ├── infer_type_expr.ml(i)  Type expression → internal type conversion
│   ├── infer_pattern.ml(i) Pattern type inference (produces Typed_ast.pattern, extends env)
│   ├── infer_expr.ml(i)    Expression type inference (produces Typed_ast.expr; is_fun, is_value)
│   ├── infer_type_decl.ml(i)  Type declaration processing
│   ├── exhaustive.ml(i)    Pattern exhaustiveness checking (Maranget)
│   ├── infer_program.ml(i) Top-level program inference (extend_env_from_string)
│   ├── sem_elab.ml(i)      Pure Typed_ast → semantic form translation (no type-checking)
│   ├── lexer.mll + .mli    Lexer (ocamllex)
│   └── parser.mly          Parser (Menhir, conflict-free with --strict)
├── bin/
│   └── main.ml             CLI entry point
├── test/
│   ├── test_lexer.ml(i)       Lexer tests
│   ├── test_parser.ml(i)      Parser tests
│   ├── test_unify.ml(i)       Unification tests
│   ├── test_infer.ml(i)       Type inference tests
│   └── test_exhaustive.ml(i)  Pattern exhaustiveness tests
└── docs/
    └── syntax.md           Language specification (needs updating)
```

## Build System

- OCaml >= 4.14, Dune >= 3.0, Menhir
- Jane Street PPX libraries: `ppx_sexp_conv`, `ppx_compare`, `ppx_expect`, `ppx_inline_test`
- The library uses `-open Sexplib0.Sexp_conv -open Ppx_compare_lib.Builtin` flags

```bash
opam install . --deps-only --with-test
dune build        # build
dune runtest      # test
dune promote      # accept new expect test output
dune exec rox -- file.rox   # type-check a file
```

## Code Conventions

- Jane Street style: `ppx_sexp_conv` and `ppx_compare` (not `ppx_deriving`)
- `.ocamlformat`: `profile = janestreet`, `version = 0.26.2`
- Use bare names for constructors and fields — no type-based prefixes. `Var`, `Atom`, `name`, `is_rec`, not `EVar`, `F_atom`, `con_name`, `val_rec`. Shared names across records in the same module (`type_expr.Var`, `pattern.Var`, `expr.Var`; `type_info.ident`, `constructor_info.ident`, etc.) are fine — warning 30 is disabled project-wide and type-directed disambiguation resolves uses. When OCaml keywords collide, pick a near-synonym (`ty` for `type`, `is_rec` for `rec`).
- **Never disable warnings with local attributes.** No `[@@@warning "-NN"]` or `[@warning "-NN"]` in source files. Warning 30 (duplicate labels/constructors in mutually recursive types) is deliberately off in `lib/dune`'s flags because we rely on it; anything else stays on. If a warning genuinely needs to be disabled, do it globally in the dune flags — not lightly, and with a clear reason.
- Constructor disambiguation via helper functions in `parser.mly` (e.g. `pat_var`, `e_lit`, `te_con`) because OCaml 4.14 lacks long constructor paths
- Use `assert false` for unreachable code, not `failwith "unreachable"`
- Use `Infer_error.type_error` for user-facing errors, not `failwith`
- **Never use `'` (prime) in variable names** (e.g. `env'`, `t1'`). Use a meaningful name like `inner_env`, or just shadow the previous binding when it is no longer needed.

## Key Design Patterns

### Identifier System (`ident.ml`)

Identifiers carry unique stamps and phantom-typed namespaces:
```ocaml
type value_ident = value_namespace Ident.t
type type_ident = type_namespace Ident.t
type constructor_ident = constructor_namespace Ident.t
```
Compare by stamp (`Ident.equal`), look up by name (`Type_env.lookup_value` etc.). `Ident.Map` provides stamp-keyed maps with name-based lookup via `find_by_name`.

### Type Variables and Levels (`level.ml`, `types.ml`, `unify.ml`)

Mutable type variables with level-based let-polymorphism:
```ocaml
type type_var = { id : int; mutable binding : ty option; mutable level : Level.t }
type univar = { uid : int; mutable subst : ty option }
```
- `Level.t` is abstract (`zero`, `succ`, `<=`, `>`) so levels cannot be arithmetic-abused — same type used for `Ident.scope`
- `Var` = unification variable (mutable), `Univar` = universal/generalized variable (rigid)
- `Env.enter_level` brackets let-bound expression inference
- `generalize` replaces `Var` with `Univar` via binding (mark-based, no duplicate removal)
- `instantiate` uses mutable `subst` field on `Univar` (avoids association lists, preserves sharing)
- `Unify.update_level` returns a (possibly expanded) `ty` so alias expansion that resolves a scope escape becomes the binding

### Type Representation

```ocaml
type ty = Var of type_var | Univar of univar | Constr of constr
        | Arrow of ty * ty | Tuple of ty list
        | Refine of string * ty * formula
```
- `Constr` is a record with `constr_id`, `constr_args`, and a mutable `expansion` cache for alias heads
- `Constr` combines type constructors and type application: `Types.constr int_id []` for `int`, `Types.constr list_id [ty]` for `'a list`
- `Refine (v, τ, φ)` carries a refinement `{v : τ | φ}` through the type system. All type operations (unification, generalization, level adjustment) treat refinements as transparent — `int` and `{v : int | v > 0}` unify, but the refinement is preserved for printing and later subtyping. `ty` is defined LAST in the mutual-recursion block so that bare `Types.Var`/`Types.Tuple` default to the `ty` constructors under OCaml's constructor disambiguation.
- Operators are desugared to applications in the parser — no `Binop` in the AST

### Syntactic vs Semantic Forms

Always give the syntactic and semantic representations of a construct
distinct OCaml types, even when their shapes look almost identical.

- `Ast.expr`/`Ast.pattern` (in `ast.ml`) — surface syntax with strings
  for binders, surface-only nodes (`Constraint`, sugar params).
- `Typed_ast.expr`/`Typed_ast.pattern`/`Typed_ast.formula` (in
  `typed_ast.ml`) — the type-annotated AST. Same shapes as `Ast`
  (surface-only nodes and locations included) but names are resolved
  to stamped `Ident` values and every node carries its inferred type.
  Produced by `Infer_expr`/`Infer_pattern` during inference.
- `Types.expr`/`Types.pattern`/`Types.formula` (in `types.ml`) —
  semantic form: surface-only cases elaborated away (`Constraint`
  dropped, param sugar desugared), no locations, no `Ast` types.
  Produced by `Sem_elab` from the typed AST by a purely structural
  translation — no environment, unification, or errors involved.

When a semantic form needs the same shape as an AST type, mirror it as
a fresh type with the fields the semantic layer actually wants. Field
name collisions across records (e.g. `expr.desc` vs `pattern.pat_desc`)
are resolved by giving distinct field names rather than peppering
annotations through callers.

Reusing `Ast.foo` inside a semantic structure as a shortcut is a
mistake — the two forms have different concerns and evolve in
different directions, and every consumer that has to peek at surface
detail to do its semantic job becomes a future refactor headache.

### Print-time Variable Naming (`print.ml`)

`string_of_ty` assigns `'a`, `'b`, ..., `'z`, `'a1`, `'b1`, ... names at print time based on left-to-right first occurrence. Internal type variable IDs are not used for display. `string_of_ty_pair` prints two types with a shared naming environment so the same variable always renders the same way.

### Typing Environment (`env.ml`)

Three namespaces (values, types, constructors) using `Ident.Map`. A `user_bindings` list tracks declaration-order bindings for display. `lookup_value`/`lookup_type`/`lookup_constructor` search by name. `Infer_program.extend_env_from_string` parses a source snippet and returns an extended env — use it in tests instead of building environments by hand.

### Inference Module Structure

Type inference is split into focused modules:
- `infer_error` — `Type_error` exception (shared by all inference modules)
- `infer_type_expr` — converts source type expressions to internal types
- `infer_pattern` — infers pattern types, producing a `Typed_ast.pattern`
  and an environment extended with the pattern's binders
- `infer_expr` — infers expression types (Algorithm W), producing a
  `Typed_ast.expr`; also checks refinement formulas (`infer_formula`)
- `infer_type_decl` — processes type declarations
- `exhaustive` — pattern exhaustiveness checking (Maranget's usefulness
  algorithm, exhaustiveness only — not redundancy). Called at every
  pattern binding site and at `match` after unification, so witness
  generation sees concrete types. `Ident.name "int"`/`"bool"`/`"unit"`
  gates the abstract-type signature lookup. `Infinite` signatures fall
  back to a wildcard witness.
- `infer_program` — top-level entry point

## Testing

Expect tests with `ppx_expect`. The workflow:
1. Write test with empty expectation `[%expect {| |}]`
2. `dune runtest` to see diff
3. `dune promote` to accept correct output
4. Test now has the correct expectation

## Coverage

We aim for 100% test coverage on hand-written library code. Coverage uses **bisect_ppx** and is inert during normal builds.

### Scripts

- **`./scripts/coverage.sh`** — Runs instrumented tests and prints a per-file coverage summary. Also generates `coverage.json` (Coveralls format).
- **`./scripts/uncovered_lines.sh`** — Parses `coverage.json` and prints the exact uncovered source lines with line numbers. Run this after `coverage.sh`.

### Coverage improvement workflow

1. **Run coverage**: `./scripts/coverage.sh`
2. **Find uncovered lines**: `./scripts/uncovered_lines.sh`
3. **Read the output** to understand what each uncovered line does and why it's not covered. The uncovered code falls into categories:
   - **Error paths** (e.g. "Unbound type", "Constructor does not take an argument") — need negative test cases that trigger the error
   - **Rarely-used code paths** (e.g. alias expansion in occurs check, univar handling in unify) — need test programs that exercise the specific feature
   - **Unreachable code** (e.g. `assert false`, `failwith "unreachable"`) — annotate with `[@coverage off]`
   - **Generated code** (sexp/compare derivers, parser tables) — annotate with `[@@@coverage off]`/`[@@@coverage on]` around the generated sections
4. **Write tests** targeting the uncovered code. Each test should go in the appropriate `test/test_*.ml` file. Use empty expectations `[%expect {| |}]` and promote.
5. **Re-run coverage** to verify improvement.
6. **Repeat** until all files show 100%.

### Coverage exclusion attributes

- `[@coverage off]` on an expression: excludes that expression (use for `assert false`)
- `[@@@coverage off]` / `[@@@coverage on]`: excludes a block of top-level items (use for `[@@deriving]` generated code, parser tables)

### What NOT to exclude

Do not exclude error handling code — those paths should have tests. Only exclude genuinely unreachable code (`assert false`) and generated code (sexp/compare derivers, parser automaton).

## Language Syntax Summary

```
(* Top-level declarations *)
type 'a option = None | Some of 'a
val id = fun x -> x
val id x = x                              (* sugar for above *)
val rec length lst = match lst with        (* recursive *)
  | Nil -> 0
  | Cons (_, xs) -> 1 + length xs
  end

(* Expressions *)
let x = e1 in e2                           (* let-in expression *)
let f x y = e1 in e2                       (* let-in with params *)
fun x -> e                                 (* lambda *)
if c then t else f end                     (* conditional with end *)
match e with | p1 -> e1 | p2 -> e2 end    (* match with end *)
(e : t)                                    (* type annotation *)
(p : t)                                    (* pattern annotation *)
e1 + e2                                    (* operators *)
f x                                        (* application *)
```

Key differences from OCaml:
- `val` for top-level bindings (not `let`)
- `match` and `if` require `end` terminators
- No bare top-level expressions (use `val _ = expr`)
- Integer-only comparison operators (no polymorphic equality)
