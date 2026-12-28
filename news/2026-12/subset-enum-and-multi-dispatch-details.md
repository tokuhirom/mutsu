# Subsets, enums and multi dispatch agree with Rakudo in more cases

- A subset of a type with a smiley (`subset S of Int:D where 1..5`) is narrower
  than that type, so `multi f(S $x)` is chosen before `multi f(Int $x)`.
- An exception in the `where` clause of a multi candidate is thrown instead of
  counting as "does not match".
- `|c` is as narrow as `+@x`, `*@x` and `**@x`: a call that both take is
  ambiguous.
- When candidates lack only a writable argument, the error lists them under
  "the following candidates match the type but require mutable arguments:".
- `subset T of Int where 3|4` takes `4 but "x"`.
- A coercion into a subset calls the method of the base type (`S(True)` calls
  `Bool.Int`), and a subset of `Any` reports that there is no coercion method.
- A literal argument for a parameter whose type is a class, role, grammar or
  enum of the same file, or for one that is `is rw`, is refused at compile time.
- `enum E (<a b> Z=> (1, 2))` declares its values in an `EVAL` too.

(#25190)
