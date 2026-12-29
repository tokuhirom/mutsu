# Parameters and the containers behind them

- `sub f(Int $p) { for $p { $_ = 6 } }` refuses the assignment, as the untyped
  parameter already did. It was dropped silently.
- `sub f($p is rw) { my $q := $p; $q = 8 }` writes the caller's variable when
  that holds an array or a hash.
- `sub f((:$k)) { }; f((1, 2))` dies with "Too many positionals passed": the
  elements were ignored. `(:$elems)` no longer calls a method of a list.
- `-> (:$a) { }` takes apart what `G.parse` answers for a grammar `G`.
- `*@p is raw` lists the pairs of a `%h`, not the hash.
- `p[0] = v` for a `\p` or `$p` bound to a `%h` assigns the hash, as `%h[0] = v`
  does; it stored the key `0`.
