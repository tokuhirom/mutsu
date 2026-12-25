# Blocks run by `.map` write their routine's own variables again

- `sub f(@s) { my $n = 0; (^3).map({ if @s { $n = 1; 1 } }).List }` no longer
  dies with "Cannot assign to a readonly variable" when the caller has a
  read-only `$n` of its own (a routine or `for` parameter). The same goes for
  `.grep`, `.first` and `gather`.
- `(2..Inf) minmax (3..4)` is `2..Inf`; the end was 9223372036854775807. A range
  that ends in `*` counts as one that ends in `Inf`.
- `Deprecation.report` names a method of a lexical class by the class's name,
  and a method composed from a role by the role.
- `$(Nil)`, `Nil.item` and `item(Nil)` are `Any`: the new container leaves Nil at
  its default. `my @a = $(Nil), 1` no longer keeps a `Nil`.
