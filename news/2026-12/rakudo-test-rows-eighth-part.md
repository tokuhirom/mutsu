# More differences that rakudo's own tests showed

- A loop is lazy only when its condition is written as a literal or a constant
  (`do while 1 { ... }`). `while 1 + 0` and `until !1` were taken for one.
- The sub-signature of a role parameter unpacks its argument:
  `role R[@a ($x, $y)] { method v { "$x|$y" } }`.
- A literal argument is native only beside a native argument of the same kind in
  a two-argument call. `k($num, 1)` takes `multi k(num, Int)` rather than
  `multi k(num, int)`, and an `Int` variable beside an `int` one is an `Int`.
- A type object passed to a native parameter dies with "Cannot unbox a type
  object (Int) to int.", also for `int:D` and for a named parameter. A named
  `int8 :$x` wraps its argument.
- `/\x0D\n/` and `/\r\x0A/` no longer match `"\r\n"`, and a quantifier behind a
  codepoint escape is that of the escape alone (`/e\x301?/`).
- A type parameter of a role done with a native type (`R[int]`) is the boxed type
  in the signatures of its methods.
- A subset of `UInt` coerces to `Int`: `Even(-3)` names `Even` and not `UInt`.
- `for ... -> @r { }` runs once for each eigenstate of a junction.
- `my $x of Positional[my class D { }]` declares `D`, and an enum or a subset
  can be declared in the arguments of a type.
- `for 1..3 { FIRST my \t = 5; ... }` sets `t` in the first turn only.
- `has $.v is built(:bind)` reports a wrong value as a failed binding.
- `1 [&&] 2 :foo` is "You can't adverb &infix:<&&>", and `sub a(int %h) { }`
  is refused, as rakudo does since 2026.12.
