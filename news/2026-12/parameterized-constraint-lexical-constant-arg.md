# A parameterized constraint's argument follows a lexical constant rebinding it

Under `my constant Int = Str`, rakudo reads `R[Int]` written in that scope as
`R[Str]`. mutsu kept the global `Int` in a return constraint, a parameter
constraint and a variable constraint, so `sub d($x --> R[Int]) { $x }` refused a
class that does `R[Str]` and accepted one that does `R[Int]`. Resolving a
parameterization's arguments now also asks the checking scope's term bindings
for a bare name that `type_alias_target` leaves alone, as it does for every core
type name (#21586).
