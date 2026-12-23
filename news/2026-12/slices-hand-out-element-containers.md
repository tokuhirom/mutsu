# Writes through multi-dimensional and hyper subscripts reach the elements

- `@a[0;0] .= succ`, `@a[*;0]»++`, `@a[*;0]>>.=succ` and `@a[*;0].map({ $_++ })` change the elements the subscript names. They left the array as it was, or died.
- `@a»[0]»++` and `@a.map(*[0])»++` do the same, as `@a»<x>»++` already did. (#23414)
- `@a»[0] »+=» 1` steps those elements, and `@a[*;0] = (7, 8).reverse` assigns the elements of the Seq instead of the Seq itself. (#23414)
