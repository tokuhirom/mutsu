# Calling a core type follows the coercion protocol

`T($value)`, `my T() $x = $value` and `sub (T() $x)` give the same answer for the core types, the one Rakudo gives: a value of the type stays itself, then the value's method of the type's name answers, then `T.new`.

- `Date(True)`, `Date(set(1, 2))` and `IO::Path(v1.2)` made a date or a path of a number or a text nobody wrote. They throw `X::Coerce::Impossible`. So do `Rat($pair)`, `IO($set)` and `Real($version)`, which threw `X::Method::NotFound` or `X::Multi::NoMatch`.
- `Uni((65, 66))` keeps its numbers, and `Uni("5")` is refused.
- `my Duration() $d = 5`, `my Uni() $u = 65` and `my Set[Int]() $s = 5` work, and so does the call `Set[Int](5)`.
- `my Order() $o = -3` is `Less`.
- `DateTime(True)` and `DateTime.new(Duration.new(5))` read their argument as seconds.
- `Set(1..3)`, `Bag($buf)`, `Slip($bag)` and `my List() $l = $buf` take the elements of their argument. `Set(Int)` and `Slip(Int)` are coercion types.
- An exception that a coercion throws in a parameter keeps its type, where it became an `X::TypeCheck::Binding::Parameter`.
- The usage message of `MAIN` shows `**@a` as `[<a> ...]`, and `--help` prints it for `MAIN(+a)` too.
