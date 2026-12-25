use Test;

# `samewith` in a routine that takes the light call: it calls the same
# routine again, whichever spelling reached it, and a call that does not get to
# it leaves nothing behind.

plan 19;

sub fact($n) { $n < 2 ?? 1 !! $n * samewith($n - 1) }
is fact(5), 120, 'an only sub';
is (^4).map({ fact($_) }).join(' '), '1 1 2 6', 'from a block';
is &fact(4), 24, 'through a code variable';

sub named(:$n) { $n < 2 ?? 1 !! $n * samewith(n => $n - 1) }
is named(n => 5), 120, 'a named argument';
sub mixed($a, :$b = 0) { $a ?? samewith($a - 1, b => $b + $a) !! $b }
is mixed(4), 10, 'both kinds';

sub outer($x) { my $r = inner($x); $x > 0 ?? $r ~ samewith($x - 1) !! $r }
sub inner($x) { $x > 100 ?? samewith(0) !! "i$x " }
is outer(2), 'i2 i1 i0 ', 'after a callee that has one too';
sub quiet($x) { samewith(0) if $x < 0; $x }
sub around($x) { quiet($x); $x > 0 ?? samewith($x - 1) !! 'end' }
is around(3), 'end', 'and one that did not get to it';

sub dies($x) { die 'no' if $x > 5; $x > 3 ?? samewith($x + 1) !! $x }
sub guard($x) { my $c = (try dies($x)) // 'caught'; $x > 0 ?? samewith($x - 1) !! 'done' }
is guard(5), 'done', 'after an exception passed the callee';
sub returns($x) { return samewith($x - 1) if $x; 'r' }
is returns(3), 'r', 'returned';

multi m(Int $x) { $x > 3 ?? samewith("$x") !! samewith($x + 1) }
multi m(Str $x) { "s$x" }
is m(1), 's4', 'a multi goes back to the dispatch';
multi w($x where * > 5) { "big$x" }
multi w($x) { samewith($x * 2) }
is w(2), 'big8', 'also with a where';
proto p($, *%) { '<' ~ {*} ~ '>' }
multi p(Int $x) { samewith("$x") }
multi p(Str $x) { $x }
is p(1), '<<1>>', 'and through the proto';

package P { our sub f($x) { $x > 2 ?? $x !! samewith($x + 1) } }
is P::f(0), 3, 'by a qualified name';
sub scoped() { my sub f($x) { $x > 2 ?? "l$x" !! samewith($x + 1) }; f(0) }
is scoped(), 'l3', 'a lexical sub';
is scoped(), 'l3', 'again';

sub cnt($x) { state $n = 0; $n++; $x ?? samewith($x - 1) !! $n }
is cnt(2), 3, 'with a state variable';
is cnt(1), 5, 'which it shares';
sub dflt($x, $y = $x * 2) { $y > 10 ?? "$x/$y" !! samewith($x + 1) }
is dflt(1), '6/12', 'with a computed default';
sub wh($x where * < 5) { $x == 4 ?? 'ok' !! samewith($x + 1) }
is wh(0), 'ok', 'with a where';
