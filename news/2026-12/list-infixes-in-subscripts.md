# List infixes in subscripts, and operators beside unusual operands

- `@a[0, 1 X+ 2]` reads its subscript as a pair of parentheses would: the
  whole list `0, 1` is the left operand of `X+`. Before, only the `1` was, and
  the slice held other elements. The same goes for `Z` and `minmax`, for the
  keys of a hash and for each dimension of `@a[…; …]`.
- `my Int $n := 3; { my Str $n := "a" }; $n := "y"` is refused. The inner
  variable made the outer one forget its type.
- An assignment in the `CATCH` behind `$x := die` copies its value. It was taken
  for the bind that never happened, and left a variable that could not be
  assigned.
- `DateTime.new(0) + Inf` is "Cannot convert Inf to Int", `Cool =~= 1` warns of
  the uninitialized value, and `@a["k";0]:exists` refuses the text index.
- An operator beside an object of a class that is no `Any` names the operands as
  they are: a `List` is no `Array`.
- `my int @a; @a.^mro` is that of `array[int]`, without `Array` and `List`.
- `[$/].raku` shows what `make` left in the Match when it is an unread `.map`.
