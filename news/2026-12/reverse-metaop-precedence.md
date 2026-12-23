# `R` operators keep their operator's precedence

A reversed operator is now read at the precedence level of the operator under it, from `**` to `||` and `=>`: `1 R~ 2 == 21`, `1 R== 1 && 5` and `if 3 R== 3 && 1 { ... }` parse, `1 ~ 2 R~ 3` is `132`, and `4 Rdiv 9 + 1` is `3`. Before, only the additive and multiplicative operators did so, and the others were read as loosely as `Z` ([#23347](https://github.com/tokuhirom/mutsu/issues/23347)).
