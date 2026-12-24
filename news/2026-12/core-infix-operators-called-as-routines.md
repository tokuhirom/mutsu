# Core infix operators called as routines take their operands as Rakudo's do

A core operator called through its routine (`&infix:<&&>`, `&[cmp]`) folded
whatever it was given and spread a lone list. It now follows the candidates of
Rakudo's setting:

- `cmp`, `leg`, `<=>`, `~~`, `div`, `mod`, `..`, `=>` and the set comparisons
  take exactly two operands; `+`, `x`, `==`, `+&` and kin at most two.
- A lone list is the operand itself: `infix:<&&>((1, 2))` is `(1, 2)` (was `2`),
  `infix:<x>(5)` is `"5"`, `infix:<+>(4..6)` is `3`.
- `infix:<,>((1, 2), (3, 4))` keeps its two lists apart.
- `infix:<Z>` and `infix:<X>` of three lists make rows of three, and
  `infix:<|>(5)` is a Junction.
- `%`, `%%`, `gcd`, `x` and `xx` without operands are a Failure
  (`X::NoZeroArgMeaning`).
