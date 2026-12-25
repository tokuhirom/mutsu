# Metaoperators over a routine used as an infix

A routine written as an infix now takes every metaoperator that an operator
takes: `1,2 Z[&op] 3,4` reads both comma lists, `XR[&op]`, `RX[&op]` and
`RR[&op]` nest, and `X[&op]=`, `Z[&op]=` and `R[&op]=` assign. An undefined
target starts from what the routine answers without arguments (#23821).

Found on the way and fixed as well:

- `my $r = @a X+= 3` assigns the result list to `$r`; mutsu read it as
  `(my $r = @a) X+= 3`.
- `@a >>[&f]>> 3` descends into nested lists, and finds a `&f` parameter from
  inside a closure.
- `zip` and `cross` hand a `:with` routine the containers of an array's
  elements, so it can assign to them.
