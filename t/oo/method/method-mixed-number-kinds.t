# Arithmetic between a Rat and a Num, and a stored `>>.sign`, in methods
# called often enough to be compiled (ADR-22739).
use Test;

plan 47;

class M {
    has $.o;
    has @.d is rw;
    method add($a, $b) { $a + $b }
    method sub($a, $b) { $a - $b }
    method mul($a, $b) { $a * $b }
    method div($a, $b) { $a / $b }
    method eq($a, $b)  { $a == $b }
    method ne($a, $b)  { $a != $b }
    method lt($a, $b)  { $a < $b }
    method le($a, $b)  { $a <= $b }
    method gt($a, $b)  { $a > $b }
    method ge($a, $b)  { $a >= $b }
    method mapped(@p, %c) {
        my @r = @p.kv.map(-> $i, $p { %c<min>[$i] + ($p * %c<len>[$i]) });
        @r
    }
    method signs($on) {
        my $s = Whatever;
        if $on { $s = $!o.d>>.sign }
        $s
    }
}

my $m = M.new;
# Warm up with the kinds that are asked below.
for ^300 {
    $m."$_"(1.5, 2.5e0) for <add sub mul div eq ne lt le gt ge>;
}

is-deeply $m.add(1.5, 2.5e0), 4e0, 'Rat + Num';
is-deeply $m.add(2.5e0, 1.5), 4e0, 'Num + Rat';
is-deeply $m.sub(1.5, 2.5e0), -1e0, 'Rat - Num';
is-deeply $m.sub(2.5e0, 1.5), 1e0, 'Num - Rat';
is-deeply $m.mul(1.5, 2.5e0), 3.75e0, 'Rat * Num';
is-deeply $m.mul(2.5e0, 1.5), 3.75e0, 'Num * Rat';
is-deeply $m.div(1.5, 0.5e0), 3e0, 'Rat / Num';
is-deeply $m.div(1.5e0, 0.5), 3e0, 'Num / Rat';
is-deeply $m.mul(0.1, 3e0), 0.1e0 * 3e0, 'a Rat no float holds exactly';
is-deeply $m.add(1.5, 2.5), 4.0, 'Rat + Rat stays exact';
is-deeply $m.mul(1.5, 2), 3.0, 'Rat * Int stays exact';
is-deeply $m.mul(2, 1.5e0), 3e0, 'Int * Num';
is-deeply $m.add(1.5, Inf), Inf, 'Rat + Inf';
is-deeply $m.mul(0.0, -1e0), -0e0, 'a negative zero';
ok $m.add(1.5, NaN).isNaN, 'Rat + NaN';

is-deeply $m.eq(0.1, 1e-1), True, 'Rat == Num';
is-deeply $m.eq(1e-1, 0.1), True, 'Num == Rat';
is-deeply $m.eq(1/3, 0.3e0), False, 'different values';
is-deeply $m.ne(0.1, 1e-1), False, 'Rat != Num';
is-deeply $m.lt(0.1, 0.2e0), True, 'Rat < Num';
is-deeply $m.lt(0.2e0, 0.1), False, 'Num < Rat';
is-deeply $m.le(0.1, 1e-1), True, 'Rat <= Num';
is-deeply $m.gt(0.3, 0.2e0), True, 'Rat > Num';
is-deeply $m.ge(0.1, 1e-1), True, 'Rat >= Num';
is-deeply $m.eq(1.5, NaN), False, 'Rat == NaN';
is-deeply $m.ne(1.5, NaN), True, 'Rat != NaN';
is-deeply $m.lt(1.5, NaN), False, 'Rat < NaN';
is-deeply $m.ge(NaN, 1.5), False, 'NaN >= Rat';
is-deeply $m.lt(1.5, Inf), True, 'Rat < Inf';

my %c = min => (1e0, 2e0), len => (3e0, 4e0);
my @r;
@r = $m.mapped((0.5, 0.25), %c) for ^300;
is-deeply @r.List, (2.5e0, 3e0), 'a map of Rats over Nums';
@r = $m.mapped((0.5e0, 0.25e0), %c) for ^300;
is-deeply @r.List, (2.5e0, 3e0), '... and of Nums';

my $o = M.new(d => [-1.5, 0, 3e0]);
my $h = M.new(:$o);
my $s;
$s = $h.signs(True) for ^300;
is $s.join(','), '-1,0,1', 'a stored >>.sign';
is $o.d.join(','), '-1.5,0,3', '... leaves the list alone';
is $h.signs(False).raku, 'Whatever', 'the branch not taken';
$o.d[0] = 7;
is $s.join(','), '-1,0,1', 'a later store does not change the result';
is $h.signs(True).join(','), '1,0,1', '... and the next call sees it';

class Sg { has $.sign is rw }
my $x = M.new(d => [Sg.new(sign => 5), Sg.new(sign => 6)]);
my $hx = M.new(o => $x);
$s = $hx.signs(True) for ^300;
is $s.join(','), '5,6', 'objects with a method of that name';
is $hx.signs(True).elems, 2, '... all of them';
$o.d = ();
is $h.signs(True).elems, 0, 'an empty list';
$o.d = 1, 2;
is $h.signs(True).join(','), '1,1', 'a refilled list';

# Elements that sit in containers of their own.
my @n = 2e0, 4;
my @q = 0.5, 1.5;
.so for @n.kv.map(-> $i, $v is rw { $v });
my @kept = @n.sort, @q.sort;
is-deeply $m.mul(0.5, @n[0]), 1e0, 'Rat * a Num element';
is-deeply $m.add(@q[1], 1e0), 2.5e0, 'a Rat element + Num';
is-deeply $m.mul(@q[0], @q[1]), 0.75, 'two Rat elements';
is-deeply $m.lt(@q[0], @n[0]), True, 'elements compared';
class E { has %.h; method at($p, $i) { $p * %!h<n>[$i] }; method lt($p, $i) { $p < %!h<n>[$i] } }
my $e = E.new(h => { n => @n });
my $t;
$t = $e.at(0.5, 0) for ^300;
is-deeply $t, 1e0, 'an element read in the method';
$t = $e.at(0.5, 1) for ^300;
is-deeply $t, 2.0, '... an Int one';
$t = $e.lt(0.5, 0) for ^300;
is-deeply $t, True, '... and compared';
