unit module QualifiedCallShapes;

our sub only($a) { $a + 1 }
our sub first-of(@a, @b) { @a[0] - @b[0] }
our proto sub one($a, $b) is export {*}
multi sub one($a, $b) { $a[0] * 10 + $b[1] }
our proto sub two($a) is export {*}
multi sub two(Int $a) { "int $a" }
multi sub two(Str $a) { "str $a" }
our proto sub bump($a) is export {*}
multi sub bump(Int $a is rw) { $a = $a + 1; $a }
multi sub bump(Str $a) { $a }
our proto sub named-raw(|) is export {*}
multi sub named-raw(\a, Int $by) { a = a + $by; a }
multi sub named-raw(\a, Str $s) { a ~ $s }
our proto sub counted($a) is export { "<" ~ {*} ~ ">" }
multi sub counted(Int $a) { $a * 2 }
multi sub counted(Str $a) { $a x 2 }
our proto sub narrow($a) is export {*}
multi sub narrow(Int $a) { "narrow " ~ callsame }
multi sub narrow(Any $a) { "wide $a" }
our proto sub pushes($a, $v) is export {*}
multi sub pushes($a, $v) { $a.push($v); $a.elems }
our proto sub dies($a) is export {*}
multi sub dies(Int $a) { die "no $a" if $a %% 50; $a }
our proto sub opt($a, $b?, :$n = 7) is export {*}
multi sub opt($a, $b = 5, :$n = 7) { "$a $b $n" }
our proto sub looks-back($o) is export {*}
multi sub looks-back($o) { $o.seen }
our sub wrapped-later($a) { "plain $a" }
our proto sub cond($a) is export {*}
multi sub cond(Int $a where * > 300) { "big" }
multi sub cond(Int $a) { "small" }
our sub wrap-it() { &wrapped-later.wrap(-> $a { "wrapped " ~ callsame }) }
