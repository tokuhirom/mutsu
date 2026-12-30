# Operators and a routine this file keeps to itself.
multi infix:<zz>(Int $a, Int $b) { "own $a $b" }
multi prefix:<¤>($a) { "pre $a" }
multi zork(Int $a, Int $b) { "zork $a $b" }
sub own-infix($x, $y) is export { $x zz $y }
sub own-prefix($x) is export { ¤$x }
sub own-reduce(*@x) is export { [zz] @x }
sub own-code() is export { &infix:<zz>(1, 2) }
sub own-hyper() is export { ((1, 2) »zz« (3, 4)).join("|") }
sub own-eval($code) is export { EVAL $code }
sub own-zork($x, $y) is export { zork $x, $y }
