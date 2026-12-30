# Objects of role puns and of core type subclasses answer as in Rakudo

Several questions about the objects of small classes had another answer than in Rakudo:

- The class a role is punned to has the version of the language: `role A { }; A.new.^ver` is `6.d`, not `(Mu)`.
- A public accessor called on a role's type object (`role A { has $.x }; A.x`) says that it needs an instance, and
  one called with an argument on a class (`A.x(1)`) says that it takes none.
- `.^mro` of a role, `.^enum_value_list` of a class, and `.^parameterize` of a plain class are refused, as their
  metaobjects have no such method.
- The errors of a `class A is Int` (`A.new(1, 2)`, `A.new.push(1)`) name `A`, not `Int`.
- `$a[0]` of an `is Hash` object is the object itself, any other index is out of range, and `$a[0] = 5` assigns
  the variable. The store used to put the object's hidden storage key into a plain hash.
- `$!.clone(payload => ...)` of an `X::AdHoc` replaces the payload.
- A class of the program that inherits from `X::TypeCheck` answers `.operation`, `.gotn`, `.expectedn`,
  `.explain` and `.priors`.
