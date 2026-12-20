unit module ProtoOnlyStarCalls;

our proto dist(|) is export {*}
multi dist(@a, @b --> Numeric) { [+] (@a Z- @b).map(* ** 2) }
multi dist(Int $a, Int $b) { abs($a - $b) }
multi dist(Str $s, Str $t) { "str:" ~ ($s.chars - $t.chars) }

proto kind(|) is export {*}
multi kind(Int $x) { "int:" ~ callsame() }
multi kind(Numeric $x) { "num" }
multi kind(Any $x) { "any" }

our proto pick(|) is export {*}
multi pick(Int $x where * > 10) { "big" }
multi pick(Int $x) { "small" }

our proto counted($x) is export {*}
multi counted(Int $x) { "counted " ~ $x }

proto bump($x is rw) is export {*}
multi bump(Int $x is rw) { $x++ }
