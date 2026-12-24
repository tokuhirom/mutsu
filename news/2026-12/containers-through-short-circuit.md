# `//`, `||` and `&&` hand over the variable they choose

- `f($a // $b)`, `my $r := $a || $b`, `($a // 3)++` and the like now pass the
  chosen variable itself, so an `is rw` parameter or a store through the alias
  reaches it. A conditional did this already.
- A pair value (`a => ($c ?? $x !! $y)`, `:a($x // 3)`) and a capture item
  (`\($x // 3)`) keep the variable too.
