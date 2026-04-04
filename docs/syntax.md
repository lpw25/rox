# Rox Language Syntax Specification

This document defines the complete syntax of the Rox programming language.

## Lexical Structure

### Identifiers

- **Value identifiers**: Start with lowercase letter or underscore
  ```
  [a-z_][a-zA-Z0-9_']*
  ```
  Examples: `x`, `foo`, `map_list`, `x'`, `_temp`

- **Constructor identifiers**: Start with uppercase letter
  ```
  [A-Z][a-zA-Z0-9_']*
  ```
  Examples: `None`, `Some`, `Cons`, `MyType`

- **Type variables**: Single quote followed by lowercase identifier
  ```
  '[a-z][a-zA-Z0-9_']*
  ```
  Examples: `'a`, `'b`, `'key`, `'value`

### Keywords

Reserved words that cannot be used as identifiers:

```
let     rec     in      fun     match   with
type    if      then    else    true    false
```

### Literals

- **Integer literals**: Sequence of digits
  ```
  [0-9]+
  ```
  Examples: `0`, `42`, `12345`

  Note: Currently only non-negative integers. Negative numbers require unary minus operator.

- **Boolean literals**: `true` or `false`

- **Unit literal**: `()`

### Operators

**Arithmetic operators**:
- `+` (addition)
- `-` (subtraction)
- `*` (multiplication)
- `/` (division)

**Comparison operators** (integer only):
- `=` (integer equality)
- `<>` (integer inequality)
- `<` (less than)
- `<=` (less than or equal)
- `>` (greater than)
- `>=` (greater than or equal)

**Logical operators**:
- `&&` (logical and)
- `||` (logical or)

### Delimiters and Punctuation

```
(   )       parentheses
,           comma (tuple separator)
|           bar (pattern separator, type constructor separator)
->          arrow (function type, lambda, pattern match)
=           equals (binding, equality)
*           star (tuple type, multiplication)
```

### Comments

- **Nestable comments**: `(* ... *)`
  ```ocaml
  (* This is a comment *)
  (* This is a (* nested *) comment *)
  ```

### Whitespace

Whitespace (spaces, tabs, newlines) is ignored except to separate tokens.

## Type Expressions

Type expressions describe the types of values.

### Syntax

```
type_expr :=
  | type_var                                (* 'a, 'b *)
  | type_constructor                        (* int, bool, unit *)
  | type_name                               (* user-defined type name *)
  | type_expr -> type_expr                  (* function type *)
  | type_expr * type_expr * ...             (* tuple type (2+ elements) *)
  | type_expr type_name                     (* type application *)
  | (type_expr)                             (* parenthesized *)
```

### Built-in Type Constructors

- `int` - Integer type
- `bool` - Boolean type
- `unit` - Unit type (single value `()`)

### Examples

```ocaml
'a                          (* type variable *)
int                         (* integer type *)
bool                        (* boolean type *)
int -> int                  (* function from int to int *)
'a -> 'a                    (* polymorphic identity function *)
int * bool                  (* pair of int and bool *)
int * int * int             (* triple of integers *)
'a -> 'b -> 'a              (* function type, right-associative *)
('a -> 'b) -> 'a -> 'b      (* higher-order function *)
'a list                     (* list of 'a (if list type is defined) *)
'a option                   (* option of 'a (if option type is defined) *)
```

### Precedence and Associativity

- Function type `->` is right-associative
  - `'a -> 'b -> 'c` means `'a -> ('b -> 'c')`
- Tuple type `*` has higher precedence than `->`
  - `int * int -> int` means `(int * int) -> int`

## Patterns

Patterns are used in match expressions, let bindings, and function parameters.

### Syntax

```
pattern :=
  | identifier                              (* variable binding *)
  | _                                       (* wildcard *)
  | literal                                 (* constant pattern *)
  | Constructor                             (* constructor without argument *)
  | Constructor pattern                     (* constructor with argument *)
  | (pattern, pattern, ...)                 (* tuple pattern (2+ elements) *)
  | (pattern)                               (* parenthesized *)
```

### Examples

```ocaml
x                           (* binds variable x *)
_                           (* wildcard, matches anything *)
42                          (* matches integer 42 *)
true                        (* matches boolean true *)
()                          (* matches unit *)
None                        (* matches None constructor *)
Some x                      (* matches Some, binds x *)
(x, y)                      (* matches pair, binds x and y *)
(x, y, z)                   (* matches triple *)
Cons (x, xs)                (* matches Cons, binds x and xs *)
Cons (x, Cons (y, Nil))     (* nested pattern *)
```

### Pattern Matching Rules

- Variable patterns always match and bind the value
- Wildcard `_` always matches but doesn't bind
- Literal patterns match only equal values
- Constructor patterns match only that constructor
- Tuple patterns must have same arity as the value
- Patterns are matched top-to-bottom in match expressions

## Expressions

Expressions compute values.

### Syntax

```
expr :=
  | identifier                              (* variable reference *)
  | literal                                 (* constant *)
  | (expr)                                  (* parenthesized *)
  | expr expr                               (* function application *)
  | fun pattern -> expr                     (* lambda abstraction *)
  | let pattern = expr in expr              (* let binding *)
  | let rec identifier = expr in expr       (* recursive let *)
  | (expr, expr, ...)                       (* tuple (2+ elements) *)
  | Constructor                             (* constructor without argument *)
  | Constructor expr                        (* constructor application *)
  | if expr then expr else expr             (* conditional *)
  | match expr with                         (* pattern matching *)
      | pattern -> expr
      | pattern -> expr
      | ...
  | expr binop expr                         (* binary operation *)
```

### Variables

```ocaml
x
foo
map_list
```

Variable must be bound in the current scope.

### Literals

```ocaml
42                          (* integer *)
true                        (* boolean *)
false                       (* boolean *)
()                          (* unit *)
```

### Function Application

```ocaml
f x                         (* apply f to x *)
f x y                       (* apply f to x, then result to y *)
(f x) y                     (* equivalent to above *)
```

Application is left-associative: `f x y` means `(f x) y`.

### Lambda Expressions

```ocaml
fun x -> x                  (* identity function *)
fun x -> fun y -> x         (* curried function *)
fun (x, y) -> x + y         (* function taking tuple *)
fun None -> 0               (* function with pattern *)
  | Some x -> x
```

### Let Bindings

```ocaml
let x = 42 in x + 1                         (* simple binding *)
let f = fun x -> x * 2 in f 21              (* function binding *)
let (x, y) = (1, 2) in x + y                (* pattern binding *)
```

### Recursive Let Bindings

```ocaml
let rec factorial = fun n ->
  if n = 0 then 1 else n * factorial (n - 1)
in factorial 5
```

Only the identifier itself can be used recursively (not pattern matching).

### Tuples

```ocaml
(1, 2)                      (* pair *)
(1, 2, 3)                   (* triple *)
(true, 42, ())              (* heterogeneous tuple *)
((1, 2), (3, 4))            (* nested tuple *)
```

Note: Single element parentheses `(x)` is just parenthesized expression, not a tuple.

### Constructors

```ocaml
None                        (* nullary constructor *)
Some 42                     (* constructor with argument *)
Cons (1, Nil)               (* constructor application *)
```

### Conditionals

```ocaml
if x > 0 then x else -x
if b then 1 else 2
```

Both branches must have the same type.

### Pattern Matching

```ocaml
match opt with
| None -> 0
| Some x -> x

match lst with
| Nil -> 0
| Cons (x, xs) -> x + sum xs

match pair with
| (0, y) -> y
| (x, 0) -> x
| (x, y) -> x + y
```

Cases are tried top-to-bottom. First matching pattern is used.

### Binary Operators

```ocaml
1 + 2                       (* arithmetic *)
x * y
a - b
a / b

x = y                       (* comparison *)
x <> y
x < y
x <= y
x > y
x >= y

b1 && b2                    (* logical *)
b1 || b2
```

### Operator Precedence (high to low)

1. Function application
2. `*` `/`
3. `+` `-`
4. `=` `<>` `<` `<=` `>` `>=`
5. `&&`
6. `||`

### Operator Associativity

- Application: left-associative (`f x y` = `(f x) y`)
- Arithmetic: left-associative (`a - b - c` = `(a - b) - c`)
- Comparison: non-associative (no chaining)
- Logical: right-associative (`a && b && c` = `a && (b && c)`)

## Type Declarations

Define new algebraic data types.

### Syntax

```
type_decl :=
  type type_name = constructor_decl | constructor_decl | ...

constructor_decl :=
  | Constructor                             (* nullary constructor *)
  | Constructor of type_expr                (* constructor with argument *)
```

### Examples

```ocaml
(* Simple enumeration *)
type color = Red | Green | Blue

(* Option type *)
type option = None | Some of 'a

(* List type *)
type list = Nil | Cons of 'a * 'a list

(* Binary tree *)
type tree = Leaf | Node of 'a * 'a tree * 'a tree

(* Result type *)
type result = Ok of 'a | Error of 'b
```

### Type Parameters

Type variables in the definition become parameters:

```ocaml
type 'a option = None | Some of 'a
(* 'a is the parameter *)

type ('a, 'b) result = Ok of 'a | Error of 'b
(* 'a and 'b are parameters *)
```

## Top-Level Declarations

A Rox program is a sequence of declarations.

### Syntax

```
program := declaration*

declaration :=
  | type type_name = ...                    (* type definition *)
  | let pattern = expr                      (* value binding *)
  | let identifier pattern+ = expr          (* function binding *)
  | let rec identifier pattern+ = expr      (* recursive function *)
  | expr                                    (* expression to evaluate *)
```

### Examples

```ocaml
(* Type definition *)
type option = None | Some of 'a

(* Value bindings *)
let id = fun x -> x
let const = fun x -> fun y -> x

(* Recursive binding *)
let rec length = fun lst ->
  match lst with
  | Nil -> 0
  | Cons (_, xs) -> 1 + length xs

(* Expression *)
length (Cons (1, Cons (2, Nil)))
```

### Evaluation Order

Declarations are processed top-to-bottom:
1. Type declarations introduce new types and constructors
2. Let bindings introduce new values
3. Expressions are type-checked but not evaluated (type-checker only)

## Complete Examples

### Example 1: Polymorphic Functions

```ocaml
let id = fun x -> x

let const = fun x -> fun y -> x

let compose = fun f -> fun g -> fun x -> f (g x)

compose (fun x -> x + 1) (fun x -> x * 2) 5
```

### Example 2: Option Type

```ocaml
type option = None | Some of 'a

let map_option = fun f -> fun opt ->
  match opt with
  | None -> None
  | Some x -> Some (f x)

let get_or_else = fun default -> fun opt ->
  match opt with
  | None -> default
  | Some x -> x

map_option (fun x -> x + 1) (Some 41)
```

### Example 3: List Type

```ocaml
type list = Nil | Cons of 'a * 'a list

let rec map = fun f -> fun lst ->
  match lst with
  | Nil -> Nil
  | Cons (x, xs) -> Cons (f x, map f xs)

let rec fold_left = fun f -> fun acc -> fun lst ->
  match lst with
  | Nil -> acc
  | Cons (x, xs) -> fold_left f (f acc x) xs

let rec length = fun lst ->
  match lst with
  | Nil -> 0
  | Cons (_, xs) -> 1 + length xs

let lst = Cons (1, Cons (2, Cons (3, Nil)))
map (fun x -> x * 2) lst
```

### Example 4: Binary Tree

```ocaml
type tree = Leaf | Node of int * tree * tree

let rec sum_tree = fun t ->
  match t with
  | Leaf -> 0
  | Node (x, left, right) -> x + sum_tree left + sum_tree right

let rec height = fun t ->
  match t with
  | Leaf -> 0
  | Node (_, left, right) ->
      let hl = height left in
      let hr = height right in
      1 + if hl > hr then hl else hr

let tree = Node (1, Node (2, Leaf, Leaf), Node (3, Leaf, Leaf))
sum_tree tree
```

## Type System

### Type Inference

Rox uses Hindley-Milner type inference:
- Types are inferred automatically
- No type annotations required
- Principal types (most general type is inferred)

### Polymorphism

Let-bound values can be polymorphic:

```ocaml
let id = fun x -> x
(* id : 'a -> 'a *)

let x = id 42
(* x : int *)

let y = id true
(* y : bool *)
```

### Monomorphism Restriction

Due to the value restriction, only syntactic values can be generalized:

**Syntactic values** (can be polymorphic):
- Variables
- Literals
- Lambdas
- Constructors applied to values
- Tuples of values

**Non-values** (cannot be polymorphic):
- Function applications
- If expressions
- Match expressions

Example:
```ocaml
let id = fun x -> x          (* OK: 'a -> 'a *)
let ids = (id, id)           (* OK: ('a -> 'a) * ('b -> 'b) *)
let app = id id              (* Not a value: monomorphic *)
```

### Type Errors

Common type errors:
- **Undefined variable**: Variable not in scope
- **Type mismatch**: Expected type X but got type Y
- **Infinite type**: Circular type constraint (e.g., `fun x -> x x`)
- **Constructor arity**: Wrong number of arguments to constructor
- **Pattern match**: Pattern type doesn't match scrutinee type

## Grammar Summary

```
program ::= declaration*

declaration ::=
  | type type_name = constructor_decl (| constructor_decl)*
  | let pattern = expr
  | let rec identifier = expr
  | expr

constructor_decl ::=
  | Constructor
  | Constructor of type_expr

type_expr ::=
  | type_var
  | type_constructor
  | type_name
  | type_expr -> type_expr
  | type_expr (* type_expr)+
  | type_expr type_name
  | (type_expr)

pattern ::=
  | identifier
  | _
  | literal
  | Constructor
  | Constructor pattern
  | (pattern (, pattern)+)
  | (pattern)

expr ::=
  | identifier
  | literal
  | (expr)
  | expr expr
  | fun pattern -> expr
  | let pattern = expr in expr
  | let rec identifier = expr in expr
  | (expr (, expr)+)
  | Constructor
  | Constructor expr
  | if expr then expr else expr
  | match expr with (| pattern -> expr)+
  | expr binop expr

binop ::= + | - | * | / | = | <> | < | <= | > | >= | && | ||

literal ::= integer | true | false | ()
```

## Differences from OCaml

Rox is inspired by OCaml but simplified:

**Not included:**
- Module system
- Objects and classes
- Mutable references
- Exceptions
- Records
- Variants with inline records
- Or-patterns (`p1 | p2`)
- Guard patterns (`when`)
- As-patterns (`p as x`)
- List literals `[...]`
- String type and literals
- Char type and literals
- Float type and literals
- Array type
- Format strings
- Attributes and extension points
- GADTs
- First-class modules
- Polymorphic variants

**Simplified:**
- No type annotations (pure inference)
- No operator definitions
- No pattern match exhaustiveness checking
- Single-file programs only
- Basic error messages

## Future Extensions

Planned extensions for refinement types:

```ocaml
(* Refinement type syntax (not yet implemented) *)
{v:int | v > 0}                             (* positive integers *)
{v:int | v >= 0}                            (* natural numbers *)

let abs : int -> {v:int | v >= 0} =
  fun x -> if x < 0 then -x else x
```
