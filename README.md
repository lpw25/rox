# Rox

A toy ML language with Hindley-Milner type inference for experimenting with refinement types.

## Overview

Rox is a simple functional programming language designed to explore refinement types before integrating them into the OxCaml language. It features:

- **Hindley-Milner type inference** - Automatic type inference with polymorphism
- **Algebraic data types** - User-defined sum types with pattern matching
- **First-class functions** - Functions as values with lexical scoping
- **Tuples** - Product types for grouping values
- **Type-checker only** - Focus on type system experimentation without runtime complexity

## Installation

```bash
# Install dependencies
opam install . --deps-only --with-test

# Build
dune build

# Run tests
dune runtest

# Install
dune install
```

## Usage

```bash
# Type-check a Rox program
rox example.rox

# The type-checker will either succeed or report type errors
```

## Example Programs

### Identity Function
```ocaml
let id = fun x -> x
(* id : 'a -> 'a *)
```

### Polymorphic List Functions
```ocaml
type list = Nil | Cons of 'a * 'a list

let rec map = fun f -> fun lst ->
  match lst with
  | Nil -> Nil
  | Cons (x, xs) -> Cons (f x, map f xs)
(* map : ('a -> 'b) -> 'a list -> 'b list *)
```

### Option Type
```ocaml
type option = None | Some of 'a

let map_option = fun f -> fun opt ->
  match opt with
  | None -> None
  | Some x -> Some (f x)
(* map_option : ('a -> 'b) -> 'a option -> 'b option *)
```

## Language Features

See [docs/syntax.md](docs/syntax.md) for complete syntax specification.

- Let bindings (simple and recursive)
- Lambda expressions
- Pattern matching on algebraic data types
- Tuples
- Integers, booleans, and unit
- Binary operators (+, -, *, /, =, <>, <, <=, >, >=, &&, ||)
- Conditional expressions (if-then-else)

## Development

This project follows a test-driven development workflow:

1. **Plan** - Design features and implementation approach
2. **Write tests** - Comprehensive test coverage before implementation
3. **Implement** - Build features to pass the tests

### Documentation

- **[Claude.md](Claude.md)** - Guide for Claude to continue development
- **[Project.md](Project.md)** - Project architecture and design decisions
- **[docs/syntax.md](docs/syntax.md)** - Complete language specification

### Project Structure

```
rox/
├── docs/          # Language documentation
├── lib/           # Core type-checker implementation
├── bin/           # CLI tool
└── test/          # Test suite
```

## Future Work

- Refinement types (e.g., `{v:int | v > 0}`)
- Module system
- More sophisticated pattern matching
- Type classes / ad-hoc polymorphism

## License

MIT
