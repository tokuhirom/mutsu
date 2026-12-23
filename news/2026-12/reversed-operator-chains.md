# `R` operators group with the operators around them as in Rakudo

`1 R< 2 < 3` compares `2 < 1` and `2 < 3`, `1 ~ 2 R~ 3 R~ 4 ~ 5` is `14352`, `1 R| 2 R| 3` is `any(3, 2, 1)`, `@a RZ @b RZ @c` zips three lists, `1 R=> 2 => 3` is `(2 => 3) => 1`, `1 Rbut Int` works, and a list-associative operator mixed with its reversed form (`1 | 2 R| 3`) is a compile-time error ([#23355](https://github.com/tokuhirom/mutsu/issues/23355)).
