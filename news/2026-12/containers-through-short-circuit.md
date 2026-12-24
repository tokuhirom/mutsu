# `//`, `||` and `&&` hand over the variable they choose

- `f($a // $b)`, `my $r := $a || $b`, `($a // 3)++` and the like now pass the
  chosen variable itself, so an `is rw` parameter or a store through the alias
  reaches it. A conditional did this already.
- A pair value (`a => ($c ?? $x !! $y)`, `:a($x // 3)`) and a capture item
  (`\($x // 3)`) keep the variable too.
- `$obj.attr [+]= 4`, `$::($name) [R-]= 4` and `f() [+]= 4` now parse: only
  variables and elements took a bracketed operator before.
- `($x //= 3)++`, `($x //= 3) = 4` and `f($x ||= 3)` reach the variable that was
  assigned, and `for $a || $b -> $x is rw` aliases the one chosen.
- `for $a // @b { … }` iterates `@b` when the operator chooses it. It ran once,
  with the whole array as the topic.
