# Objects of `is Pair` and `is Signature` classes

- Two objects of an `is Pair` class compare with `cmp` as pairs, also when the
  class has a `Str` of its own, and `.Stringy` asks that `Str`. `callsame` from
  the class's `gist` answers `k => 3`.
- `class S is Signature { }; S.new.params` works; the object had no methods of
  a signature.
- `A + 1` for the type object of `class A is Int { }` (or `Num`, `Rat`) throws
  `X::Numeric::Uninitialized`, as `Int + 1` does. It warned and counted as 0.
- `.new` on a class that is `Enumeration` throws `X::Constructor::BadType`.
- `Nil.is-lazy` is `False` (#24787, #24841).
