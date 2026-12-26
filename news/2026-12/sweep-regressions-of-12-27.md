# Twelve distributions work again

Seven regressions the ecosystem sweep of 12-27 found, and what lay beside them:

- A localized statement modifier shorter than its English word (`с` for `with`
  in `L10N::BG`) made the parser panic (#24721, #24722, #24723, #24724).
- `sub :: is hidden-from-backtrace { ... }` was refused as "Missing block"
  (#24719).
- A constant that holds a type object with a role mixed in (`constant gp =
  CArray[Str]`) can type an attribute again (#24717, #24718).
- The `multi submethod BUILD`/`TWEAK` candidates of several roles are one
  dispatch, beside the class's own, instead of one run per role; `callsame`
  goes from one to the next (#24715, #24716). Equally narrow `multi`
  candidates that a class takes from its roles are now tried in Rakudo's order:
  the role composed last first, each role before the ones it does.
- A `die` that `.resume` completes is `Nil` in every position, a `.map` or
  `.grep` block's last statement included (#24727).
- The `POPULATE` that composing a class adds is a `Submethod` of that class
  (#24714).
- `:delete` of an object key removes it from a SetHash, BagHash or MixHash
  again (#24731), and works through an accessor (`$o.set{$x}:delete`) too. An
  immutable Set, Bag or Mix refuses it there.

A `fail` in a role's `submethod BUILD` is now what `new` returns, as one in a
class's own already was.
