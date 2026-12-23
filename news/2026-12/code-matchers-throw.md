# An exception in a code matcher is no longer read as "no match"

`1 ~~ { die "x" }` answered `False`, and so did a matcher whose parameter does
not take the topic (`1 ~~ -> Str $x { True }`). As in Rakudo, the exception now
leaves the smartmatch, whether it comes from `~~`, `!~~`, `when`, `grep`,
`first`, `ff`, a junction or a `Supply.grep`, whose supply quits. The body of
such a matcher also ran twice; it runs once.
