# `%h is copy` gives the copy's values their own containers

`sub f(*%v is copy)` bound the same bare-valued hash a plain slurpy `*%v`
binds, and `sub f(%h is copy)` handed a `Map` argument over as a `Map`.
Since `for` over such a hash's `.values` now binds the stored values
rather than containers (#19829, #19840), a routine that rewrites its
copied arguments in place, like Math::Symbolic's
`method evaluate(*%vals is copy) { for %vals.values { $_ = ... } }`, died
with "Cannot assign to an immutable value" (#19869). A `%` copy is now
always `my %h = arg`, as in rakudo: a fresh mutable `Hash` whose values sit
in Scalar containers, whatever the argument stored. A plain `*%h` and a
`Map` keep their read-only values.
