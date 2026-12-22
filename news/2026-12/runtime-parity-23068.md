# Constructs that parsed but ran differently from rakudo (#23068)

Follow-ups to the parse-parity work of #22962:

- `my ($a is default(1), $b) = Nil, 2` resets `$a` to its default, `1`, instead
  of `Any`; also for a lone target, and through `EVAL` of the `.AST`. When both
  an element and the group have `is default`, the group's wins.
- `5<a b>`, `(1, 2)<a b>`, `[+]<1 2>` answer one `Failure` per key ("Type Int does
  not support associative indexing.") instead of `Nil`, and a `Pair` subscripted
  with several keys answers as a one-pair hash.
- `$x½` is `$x` with the postfix `½`; only decimal digits continue a name.
- `sub f(::T (Int $x))` binds `T` to the argument's type, and a type or a `where`
  beside a sub-signature is checked.
- `a:x()` and `a:x(3)` call `sub a:x() { }` and `sub a:x(3) { }`, and
  `sub a:x["b"]() { }` declares `a:x<b>`.
- `use`, `no` and `need` are statements of a semilist: `(use Test; 3)`,
  `[use Test; 3]`.
- A qualified call whose qualifier names no type (`C.WHO::<a>`) names `Mu` in its
  error, which is an `X::Method::InvalidQualifier` on an instance too.
- `.AST` of an extended name (`method a:x() { }`) is a `RakuAST::Name` with
  `colonpairs`, and the value of `:x()` holds an empty `SemiList`.
- `EVAL` sees the symbolic terms of its caller (`my \term:<•> = 4; EVAL '•'`).
