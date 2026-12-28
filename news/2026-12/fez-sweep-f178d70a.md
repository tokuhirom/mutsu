# Fixes from the fez sweep of f178d70a

- A `CATCH` around nested lazy `gather`s no longer sees the internal signal a
  `gather` stops with at a `take` (#25280).
- `for ... -> % (:$m, |c) { }`: the capture is a variable of the block, also for
  the closures nested in it (#25276).
- `my class D` in `class D::V::K` no longer makes the lookup of `D::V::K::x`
  endless (#25279).
- `samewith`, `callwith` and `$iterator but R` do not read a Seq or an iterator
  before the callee does (#25286).
- `:i` at the start of a `rule` no longer turns the blanks behind it into a call
  of the grammar's own `<ws>`, which cut the longest token short (#25275).
- `self.DateTime::new` and `self.Date::new` in a subclass build the subclass
  (#25278). `Grammar.parse($s, args => Empty)` passes no argument (#25277, #25283).
- An object that does `Iterable` compares by its elements with another
  `Iterable`, and its `Str` is `Mu.Str` (#25274).
- A sigilless name of an object with its own `STORE` takes an assignment, also
  in a unit that declares a `constant` (#25281). `($a, $b)>>!private` answers
  once per element (#25272).
- `enum E <a b> does role { ... }` in a class body is declared (#25273, #25289,
  #25290, #25291).
- `.^isa` on a module or a package fails as in Rakudo.
- A module's routine read by a `token` before it is registered no longer raises
  an internal error (#25287).
