# Class traits see parents in declaration order

In `class C is trace(1) is P does R is trace(2) { }`, the first
`trace` handler now sees no parents. The second sees `P` in
`.^parents(:local)` and `R` in `.^roles_to_compose`. The queue stays
visible to a `BEGIN` in the body until composition (#23411).
