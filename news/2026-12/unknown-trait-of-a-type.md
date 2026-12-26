# `class C is required { }` is refused as in Rakudo

A trait that nothing takes on a class, role, grammar, module or package is
taken for a parent, so Rakudo stops with `'C' cannot inherit from 'required'
because it is unknown.` mutsu accepted `required`, `raw`, `cached`, `default`,
`nodal`, `built` and `open` without a word, and refused `is foo(1)` only when
the declaration ran. Both are now refused before the program starts, and a
program's own `trait_mod:<is>` or class of such a name is used (#24573).

- `sub f is readonly { }` is refused too.
- `unit class C is foo;` no longer ignores the trait, and
  `unit grammar G is export;` (or `is rw`, `is hidden`, `is repr(...)`) works.
- `class C is Marked(3) { }` parses: a capitalized trait may take an argument.
- The code of an `EVAL` is judged too, before it starts. It used to accept
  `method f is foo { }` in a class, and to refuse the other unknown traits and
  parents only when their declaration ran (#24578).
- `my class A { class B { }; also is B }` finds its own `B`.
