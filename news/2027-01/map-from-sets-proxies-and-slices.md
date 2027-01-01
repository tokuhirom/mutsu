# A Map takes its entries as Rakudo does from sets, proxies, slices and attributes

- `Map.new(set("a"))` and `Hash.new(bag("a"))` die with
  `X::Hash::Store::OddNumber`: a QuantHash is one item, not a list of pairs.
  `Map.new("k", set("a"))` holds the set.
- `Map.new("k", $proxy)` and `Hash.new("k", $proxy)` copy the value a `Proxy`
  reads. A later store no longer runs its `STORE`.
- `my %m is Map = @a[0, 1]` (also `@a.list`, `.map({ $_ })`, `%h.pairs`) holds
  the containers of the list, so `%m<k> = 5` reaches `@a`.
- `has %.m is Map` makes a Map of what the constructor is given, not a Hash.
