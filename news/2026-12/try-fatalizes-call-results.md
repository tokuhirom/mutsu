# A `try` block and `use fatal` throw a call's Failure, even a handled one

Rakudo compiles a `try` block, and a `use fatal` scope, so that every sub and method call result
passes `FATALIZE`. Its `Failure:D` candidate throws the Failure's exception whether or not the
Failure was handled. mutsu only exploded *unhandled* Failures at value-flow points (assignment,
`return`, the try's end), so `try { r() }` kept a handled Failure that rakudo throws (#18624).

The rule is syntactic, and mutsu now implements it the same way. In a fatal scope the compiler
emits a new O(1) `FatalizeCallResult` op after each call expression; nested closures and routines
inherit the scope, including a map/grep block the inline loop recompiles. As in rakudo:

- a bare variable read is not a call, so `try { $handled }` keeps its Failure;
- the statement form `try EXPR` does not fatalize;
- the direct operand of a truth or definedness test is exempt: the left side of `&&`, `||`,
  `//`, `and`, `or`, the condition of `if`/`unless`/`while`/`until`/`?? !!`, and prefix `!`,
  `?`, `so`, `not`, `defined`. A parenthesized or nested operand is fatalized again.

`t/exceptions/try-fatalizes-call-results.t` pins 34 shapes against rakudo. One deliberate
difference: `use fatal` in a block rakudo's optimizer inlines still fatalizes in mutsu
(docs/rakudo-divergences.md C14). Retiring the older value-flow checks, which call-site
fatalization now covers, is #19910.
