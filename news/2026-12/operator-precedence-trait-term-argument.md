# A precedence trait may name its operator through a term

`sub infix:<pp>($a, $b) is tighter(T) { ... }` with `my constant T =
&infix:<*>` gave `pp` the default additive precedence: the parser kept the
trait's argument as source text and resolved it only as an operator spelling,
so `T` meant an operator named `T`. rakudo evaluates the argument at BEGIN
time and reads the routine's `prec`.

A precedence trait (`is tighter` / `is looser` / `is equiv`) whose argument is
a term now computes it at parse time, when the compile-time loader takes it
(as a computed `constant` is), or reads the value a parse-time `BEGIN` left in
a unit variable (`BEGIN my $t = &infix:<*>; ... is tighter($t)`), and relates
the operator to the routine it names (#21262). An operator exported from a
module this way still gets the default precedence in the importer (#21549).
