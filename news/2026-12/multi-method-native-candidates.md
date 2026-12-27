# A multi method with a native parameter takes native arguments only

- `multi method k(int $a)` was a candidate for any `Int`. A boxed value now
  finds no candidate, as in Rakudo: `A.k(5)` dies with "Cannot resolve caller
  k(A:U: Int:D)", and `my int $v = 5; A.k($v)` works. A method that is not a
  `multi` still unboxes its argument.
- A hyper call (`@a>>.k($v)`), a call of a method object (`A.$m($v)`,
  `$m(A, $v)`), `callsame` and `nextsame`, and an nqp op as an argument (`A.k(nqp::chars($s))`) pass the
  native value on, so they pick `int $a` over `Int $a`.
- Two calls of one method, one with a native and one with a boxed argument, no
  longer share a dispatch decision.
