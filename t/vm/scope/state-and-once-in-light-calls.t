use Test;

# `state` variables and `once` blocks of routines that take arguments: every
# call sees the same variable, a clone of the routine has its own, and an
# interrupted call keeps what it stored.

plan 40;

sub counts($by) { state $n = 10; $n += $by; $n }
is (counts(1), counts(2), counts(3)).join(' '), '11 13 16', 'positional';
sub counts-n(:$by = 1) { state $n = 10; $n += $by; $n }
is (counts-n(), counts-n(:by(2)), counts-n()).join(' '), '11 13 14', 'named';
sub mixed($a, :$b = 0) { state $n; $n += $a + $b; $n }
is (mixed(1), mixed(1, b => 2), mixed(1)).join(' '), '1 4 5', 'mixed';
sub both($x where * > 0, $y = $x) { state $sum = 0; $sum += $y; $sum }
is (both(1), both(2), both(3, 10)).join(' '), '1 3 13', 'with a default and a where';
dies-ok { both(-1) }, 'a refused call';
is both(1), 14, 'leaves the state alone';

sub from-arg($x) { state $first = $x; $first }
is (from-arg(5), from-arg(6), from-arg(7)).join(' '), '5 5 5', 'initialized once, from an argument';
sub anon($x) { $x ~ ($ ~= 'a') ~ (state $)++ }
is (anon(1), anon(2)).join(' '), '1a0 2aa1', 'anonymous state';
sub listy($x) { state @l; @l.push($x); @l.join(',') }
is (listy(1), listy(2), listy(3)).join(' '), '1 1,2 1,2,3', 'an array';
sub hashy($x) { state %h; %h{$x}++; %h.sort.map({ .key ~ .value }).join }
is (hashy('a'), hashy('b'), hashy('a')).join(' '), 'a1 a1b1 a2b1', 'a hash';
sub two($x) { state ($p, $q) = (1, 2); $p += $x; $q *= 2; "$p/$q" }
is (two(1), two(1)).join(' '), '2/4 3/8', 'a list declaration';
sub typed(Int $x) { state Int $t = 0; $t += $x; $t }
is (typed(1), typed(2)).join(' '), '1 3', 'typed';
throws-like { my sub b($x) { state Int $t = 0; $t = $x }; b('a') }, X::TypeCheck::Assignment, 'and checked';

# Interrupted calls.
sub early($x) { state $n = 0; $n++; return "e$n" if $x; "l$n" }
is (early(1), early(0), early(1)).join(' '), 'e1 l2 e3', 'return';
sub dying($x) { state $n = 0; $n++; die "at $n" if $x; $n }
is (try dying(1)) // $!.message, 'at 1', 'die';
is dying(0), 2, 'and the store survives it';
sub before($x) { return 'none' if $x; state $n = 5; $n++ }
is (before(1), before(0), before(1), before(0)).join(' '), 'none 5 none 6', 'return before the declaration';
{
    my $n = 'outer';
    sub same($x) { return 'none' if $x; state $n = 5; $n++ }
    is (same(1), same(0), same(1), same(0)).join(' '), 'none 5 none 6', 'a caller variable of the name';
    is $n, 'outer', 'which stays';
}

# Recursion shares the variable.
sub rec($d) { state $n = 0; $n++; rec($d - 1) if $d; $n }
is (rec(3), rec(1)).join(' '), '4 6', 'recursion';

# Each clone has its own.
sub outer($k) { my sub inner($x) { state $n = $k; $n += $x; $n }; inner(1); inner(1) }
is (outer(10), outer(20), outer(10)).join(' '), '12 22 12', 'an inner sub starts anew';
my @c = (1, 2).map: -> $k { sub ($x) { state $n = $k * 100; $n += $x; $n } };
is (@c[0](1), @c[1](1), @c[0](1)).join(' '), '101 201 102', 'anonymous subs';
sub closes($x) { state $n = 0; $n += $x; my &c = { ++$n }; c(); $n }
is (closes(1), closes(1)).join(' '), '2 4', 'a closure writes it';
sub gives($x) { state $n = $x; -> { ++$n } }
my &g1 = gives(5); my &g2 = gives(9);
is (g1(), g2(), g1()).join(' '), '6 7 8', 'closures of two calls share it';

package P { our sub tick($x) { state $n = 0; $n += $x; $n }; our sub local() { tick(1) } }
is (P::tick(1), P::local(), P::tick(1)).join(' '), '1 2 3', 'by its qualified name';
my &ref = &counts;
is (ref(1), counts(1), &counts(1)).join(' '), '17 18 19', 'through a code variable';

multi sub fam(Int $x) { state $n = 0; "i{$n += $x}" }
multi sub fam(Str $x) { state $n = 'x'; "s{$n ~= $x}" }
is (fam(1), fam('a'), fam(1), fam('b')).join(' '), 'i1 sxa i2 sxab', 'candidates have their own';

# `once`.
sub on($x) { my $r = once { $x * 10 }; "$r/$x" }
is (on(1), on(2)).join(' '), '10/1 10/2', 'once with an argument';
sub on-n(:$x) { once { $x * 10 } }
is (on-n(x => 1), on-n(x => 2)).join(' '), '10 10', 'once with a named argument';
sub on2($x) { my @o; once @o.push('a'); once @o.push('b'); @o.push($x); @o.join }
is (on2(1), on2(2)).join(' '), 'ab1 2', 'two of them';
sub on-outer($k) { my sub i($x) { once { "$k$x" } }; i(1) ~ i(2) }
is (on-outer('a'), on-outer('b')).join(' '), 'a1a1 b1b1', 'in an inner sub';
sub on-rec($d) { my $l = once { "o$d" }; $d ?? on-rec($d - 1) !! $l // 'none' }
is on-rec(2), 'o2', 'recursion sees the first result';
sub on-die($x) { once { die 'first' if $x }; 'after' }
is (try on-die(1)) // $!.message, 'first', 'a dying once';
sub nested($x) { calls-once($x) ~ calls-once($x) }
sub calls-once($x) { once { "c$x" } }
is (nested(1), nested(2)).join(' '), 'c1c1 c1c1', 'keyed by its own routine';
is (P2::o(1), P2::o(2)).join(' '), '1 1', 'by a qualified name';
package P2 { our sub o($x) { once { $x } } }
sub s-and-o($x) { state $n = 0; $n += once { 100 }; $n += $x; $n }
is (s-and-o(1), s-and-o(1)).join(' '), '101 202', 'both in one routine';
is (^3).map({ counts-n() }).join(' '), '15 16 17', 'from a block';
sub loops($x) { my @r; for ^3 { state $k = 0; @r.push(++$k) }; @r.join }
is (loops(1), loops(1)).join(' '), '123 123', 'a state of an inner block restarts';

# From inside MAIN, whose calls resolve their routines by definition.
sub shared($x) { state $n = 0; $n += $x; $n }
my $before = shared(1);
sub MAIN() {
    my @r;
    @r.push(shared(1)) for ^3;
    is "$before @r[]", '1 2 3 4', 'one variable for the mainline and for MAIN';
    is (await (^4).map({ start { shared(0) } })).unique.join, '4', 'and for threads';
}
