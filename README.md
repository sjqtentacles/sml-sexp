# sml-sexp

[![CI](https://github.com/sjqtentacles/sml-sexp/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-sexp/actions/workflows/ci.yml)

S-expression datum reader/writer for Standard ML.  Parses Common Lisp / Scheme
style S-expressions (atoms, integers, reals, strings, lists, quote, quasiquote,
unquote, unquote-splicing) and pretty-prints them back.  Built on
[sml-parsec](https://github.com/sjqtentacles/sml-parsec) (vendored).

## Datatype

```sml
datatype sexp
  = Atom of string
  | Int  of IntInf.int
  | Real of real
  | Str  of string
  | List of sexp list
  | Quote        of sexp     (* 'x  *)
  | Quasiquote   of sexp     (* `x  *)
  | Unquote      of sexp     (* ,x  *)
  | UnquoteSplice of sexp    (* ,@x *)

val sexpEq     : sexp * sexp -> bool
val sexpListEq : sexp list * sexp list -> bool
```

Note: because `sexp` contains `Real of real` and `real` is not an SML equality
type, direct `=` comparison is unavailable.  Use `sexpEq` instead.

## SexpParser

```sml
structure SexpParser : sig
  val fromString     : string -> sexp CharParsec.result
  val fromStringMany : string -> sexp list CharParsec.result
end
```

- **`fromString s`** — parse exactly one S-expression from `s`; anything after
  it other than whitespace and comments is an error.
- **`fromStringMany s`** — parse zero or more S-expressions from `s`;
  requires the whole input to be consumed (mod trailing whitespace/comments).

Both functions handle:
- `;` line comments (Lisp style)
- `#| … |#` block comments (SRFI-30 style, nesting)
- Integer literals (`42`, `-7`, large `IntInf` values)
- Floating-point literals (`3.14`, `-1.5e3`)
- `+inf.0`, `-inf.0` and `+nan.0` (R7RS) for the reals that are not finite
- A token is a number only if all of it is one: `1+` and `12abc` are atoms
- `|quoted atoms|` (R7RS): any text between bars is an atom, even `|42|` or `||`,
  with the escapes `\|`, `\\`, `\"`, `\a`, `\b`, `\t`, `\n`, `\r` and `\xHH;`
- String literals with standard escape sequences (`\n`, `\t`, `\r`, `\\`,
  `\"`, `\a`, `\b`, `\f`, `\v`, `\0`, `\xHH`, `\NNN`)
- Quote abbreviations: `'x` → `Quote x`, `` `x `` → `Quasiquote x`,
  `,x` → `Unquote x`, `,@x` → `UnquoteSplice x`

The result type is `CharParsec.result`:
```sml
datatype 'a result = Ok of 'a | Err of CharParsec.error
```

## SexpPretty

```sml
structure SexpPretty : sig
  val toString       : sexp -> string
  val toStringIndent : int -> sexp -> string
end
```

- **`toString`** — single-line flat representation.
- **`toStringIndent n`** — multi-line representation, `n` spaces per nesting
  level.

`toString (fromString s)` round-trips correctly for all forms listed above, and
so does any `sexp` built in code: an atom that would not read back as itself is
printed between bars.

## Example

```sml
val src = "(define (fact n) (if (= n 0) 1 (* n (fact (- n 1)))))"

val sexp = case SexpParser.fromString src of
             CharParsec.Ok s => s
           | CharParsec.Err e => raise Fail (CharParsec.errorToString e)

val () = print (SexpPretty.toStringIndent 2 sexp ^ "\n")
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
parses several representative s-expressions (a `define` form, a quoted list,
a string with escapes, a real literal), pretty-prints them back, exercises
`fromStringMany` and `sexpEq`, and shows the indented printer (output is
byte-identical under MLton and Poly/ML):

```
sml-sexp demo
  (define (square x) (* x x))
    => (define (square x) (* x x))
  '(1 2 3)
    => '(1 2 3)
  "a string with \"quotes\""
    => "a string with \"quotes\""
  3.5
    => 3.5

fromStringMany "1 2 3":
  [1, 2, 3]

sexpEq(original, reparsed pretty-print) = true

toStringIndent 2 "(a (b c) 42)":
(
  a
  (
    b
    c
  )
  42
)
```

## Building

```
make          # compile with MLton
make test     # compile + run tests
make test-poly # run tests with Poly/ML
make all-tests # both compilers
```

## Dependencies

- [sml-parsec](https://github.com/sjqtentacles/sml-parsec) — vendored under
  `lib/github.com/sjqtentacles/sml-parsec/`
