# Built-in routines know their signatures, and `die` with a type object has an empty message

- `.arity`, `.count` and `.signature` of built-in routines and operators are Rakudo's: `&atan2.count` is 2,
  `&join.count` is `Inf`, `&infix:<+>.signature` is `($?, $?, *%)`.
- A named argument that no candidate of a built-in routine takes is refused: `uc("a", :x)` says "Cannot resolve
  caller uc(Str:D, :x)" with the candidates, and `join(",", 1, :b)` no longer joins the pair.
- `die Any`, `die Nil` and `fail Int` have an empty message, `die X::AdHoc` says "Died with undefined
  X::AdHoc", and a thrown `Exception.new` gists as "Died with Exception".
- The gist of a signature writes a parameter that is only a type as that type: `(Int, Str $x)`.
- `Mu ~~ (1..3)` dies with `X::Range::Incomparable`, and `$x.VAR.zork` says that the call was on a container.

See #23758.
