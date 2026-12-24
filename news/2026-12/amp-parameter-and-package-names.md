# `&name` parameters over imported subs, and the names of lexical packages

- A `&name` parameter or `my &name` read inside a `.map`, `.grep` or `.first`
  block is that callable, also when an imported sub has the same name.
- `.WHO.Str` and `.WHO.gist` of a `my class` are its name, without an internal
  number.
- `my class A::B { }` makes `A` a package of that scope, and one `EVAL` after
  another may declare the same `my class A::B`. The third one failed.
- `EVAL 'module P { $x = 5 }'` assigns the caller's `$x`. It made a `$P::x`.
- `EVAL 'role O::M { }; O'` finds the package `O`, as it did for a class.
- `module A { unit class B; }` is refused with X::UnitScope::TooLate.
- `temp $M::s` of a `my module M`, and `temp @a` on an `our` array or hash,
  put the old value back. `let $M::s = v` parses (#23665).
