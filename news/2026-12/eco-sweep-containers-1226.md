# Fixes from the ecosystem sweep of 2026-12-26

- A `multi` candidate typed by a captured role (`my role R {}; sub f { multi g(R $x) {...} }`)
  is ranked by that role, no longer as an unrelated package (#24414, #24420).
- `is default(Nil)` is accepted on attributes and variables whose type is a supertype of
  `Nil` (`Cool`, `Any`, `Mu`), and the variable starts as `Nil`. An array or hash parameter
  typed with a package's own class accepts elements bound in that package (#24432).
- A method body that runs again from the point where a quick run stopped keeps its
  own `my` variables writable (#24421).
- Declaring `infix:<∈>` or `infix:<∋>` for one's own types leaves the core set operators
  alone, and `method { ... }` literals accept an invocant of type `Mu` (#24426).
- `.bless` stores every attribute it is given before the first default initializer runs,
  so an initializer from a role sees them (#24428).
- A `callsame` behind a `nextcallee` continuation chooses among the parent's `multi`s by
  the arguments (#24428).
- `MAIN` turns a command-line word into an enum value only when the program can write
  that name: a module's unexported `enum Part (second => "%S")` leaves the word `second`
  a string (#24428, #24429).
- What a class trait mixes into the HOW is kept when a `my package` stands before the
  class in a nested module (#24428).
