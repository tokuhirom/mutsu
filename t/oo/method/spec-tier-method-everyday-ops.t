# Operators in a compiled method body (ADR-22989): `%`, interpolation,
# `$!n++`, `[+] @!l` and `for ... { $_ }`. Every method is called often enough
# to be compiled, then with values its compiled body leaves to the frame.
use Test;

plan 73;

class P {
    has $.n is rw = 0;
    has Int $.i is rw = 0;
    has @.l = 1, 2, 3;
    has $.name = 'p';
    method mod($x, $y) { $x % $y }
    method text($x) { "$x-$!name" }
    method lone($x) { "$x" }
    method post { $!n++ }
    method pre { ++$!n }
    method down { $!n-- }
    method pre-down { --$!n }
    method sunk { $!n++; $!n }
    method typed { $!i++ }
    method both($x) { $!n++; $x + $!n }
    method guard($x) { $!n++; $x.abs + 1 }
    method sum { [+] @!l }
    method product { [*] @!l }
    method slip-sum { [+] |@!l }
    method item-sum($x) { [+] $x }
    method topic { my $s = 0; for @!l { $s = $s + $_ }; $s }
    method modifier { my $s = 0; $s += $_ for @!l; $s }
    method range($n) { my $s = ''; for ^$n { $s ~= $_ }; $s }
    method pairs-of($n) { my $t = 0; for 1..$n { for @!l { $t += $_ }; $t += $_ }; $t }
    method skip { my $s = 0; for @!l { next if $_ == 2; $s += $_ }; $s }
    method stop { my $s = 0; for @!l { last if $_ == 3; $s += $_ }; $s }
    method outer-topic($_) { my $s = 0; for @!l { $s += $_ }; "$s $_" }
    method kinds { my @r; for @!l { @r.push($_ * 2) }; @r }
    method append($x) { my $s = 'a'; $s ~= $x; $s ~= $s; $s }
    method append-loop($x) { my $s; for ^3 { $s ~= $x }; $s }
    method append-shared($x) { my $s = $x; my $t = $s; $s ~= '!'; "$s$t" }
    method change($x) { my $k = $x; $k .= abs; $k }
    method add($x) { $!n += $x; $!n }
    method times($x) { $!n *= $x; 1 }
    method add-loop { $!n += $_ for @!l; $!n }
    method add-typed($x) { $!i += $x }
    method low($x, $y) { $x min $y }
    method high($x, $y) { $x max $y }
}
my $p = P.new;
sub often(&code) { my $r; $r = code() for ^60; $r }

is often({ $p.mod(7, 3) }), 1, 'Int % Int';
is $p.mod(-7, 3), 2, 'of the sign of the divisor';
is $p.mod(7, -3), -2, 'a negative divisor';
is $p.mod(7.5e0, 2), 1.5e0, 'Num % Int';
is-deeply $p.mod(7.5, 2), 1.5, 'Rat % Int';
is-deeply $p.mod(7, 0.4), 0.2, 'Int % Rat';
is $p.mod("9", 5), 4, 'a Str';
is $p.mod(2 ** 70, 7), (2 ** 70) % 7, 'a big Int';
fails-like { $p.mod(1, 0) }, X::Numeric::DivideByZero, 'by zero';

is often({ $p.text(3) }), '3-p', 'interpolation of an Int';
is $p.text('a'), 'a-p', 'a Str';
is $p.text(1.5e0), '1.5-p', 'a Num';
is $p.text(0.25), '0.25-p', 'a Rat';
is $p.text((1, 2)), '1 2-p', 'a List';
is $p.text("e\x[301]"), "\x[e9]-p", 'text is composed';
is $p.text(class { method Str { 'own' } }.new), 'own-p', 'an object with a Str';
is-deeply often({ $p.lone(5) }), '5', 'one piece alone is a Str';
is-deeply $p.lone('x'), 'x', 'and a Str is itself';

is often({ $p.post }), 59, '$!n++ is the value before';
is $p.n, 60, 'and steps the attribute';
is often({ $p.pre }), 120, '++$!n is the value after';
is often({ $p.down }), 61, '$!n--';
is often({ $p.pre-down }), 0, '--$!n';
is often({ $p.sunk }), 60, 'as a statement';
$p.n = 0;
is often({ $p.both(1) }), 61, 'once for each call';
is often({ $p.typed }), 59, 'a typed attribute';
$p.n = 0;
is often({ $p.guard(-2) }), 3, 'before a call';
is $p.n, 60, 'the step is made once';
$p.guard("3");
is $p.n, 61, 'also when the body stops after it';
$p.n = Any;
is $p.post, 0, 'an undefined attribute counts from 0';
is $p.n, 1, 'to 1';
$p.n = 1.5;
is $p.pre, 2.5, 'a Rat';
$p.n = 'a9';
is $p.pre, 'b0', 'a Str';
$p.n = 2 ** 63 - 1;
is $p.pre, 2 ** 63, 'past 64 bits';

is often({ $p.sum }), 6, '[+] of an attribute';
is often({ $p.product }), 6, '[*]';
is often({ $p.slip-sum }), 6, '[+] |@!l';
is often({ $p.item-sum(7) }), 7, 'one item';
is $p.item-sum($[1, 2, 3]), 3, 'an itemized Array is a number';

is often({ $p.topic }), 6, 'for with a topic';
is often({ $p.modifier }), 6, 'a statement modifier';
is often({ $p.range(4) }), '0123', 'over a range';
is often({ $p.pairs-of(2) }), 15, 'one in another';
is often({ $p.skip ~ $p.stop }), '43', 'next and last';
is often({ $p.outer-topic(9) }), '6 9', 'the topic outside is kept';
is often({ $p.kinds.join(',') }), '2,4,6', 'pushing the topic';


my $q = P.new(l => [1, '2', 2.5, 3e0]);
is ($q.sum, $q.topic, $q.modifier).join(' '), '8.5 8.5 8.5', 'elements of other types';

is often({ $p.append('b') }), 'abab', '~= on a variable';
is $p.append(5), 'a5a5', 'an Int';
is $p.append(0.5), 'a0.5a0.5', 'a Rat';
is $p.append(class { method Stringy { 'own' } }.new), 'aownaown', 'an object';
is often({ $p.append-loop('x') }), 'xxx', 'an undefined variable starts empty';
is often({ $p.append-shared('s') }), 's!s', 'a string something else holds is not changed';
is often({ $p.change(-3) }), 3, '.=';
is $p.change(-1.5), 1.5, 'of a Rat';
is $p.change("-4"), 4, 'of a Str';

$p = P.new;
is often({ $p.add(2) }), 120, '$!n += e';
is $p.add(0.5), 120.5, 'a Rat';
$p.n = Any;
is $p.add(4), 4, 'an undefined attribute';
$p.n = Any;
$p.times(5);
is $p.n, 5, 'counts as 1 for *=';
often({ $p.times(1) });
is $p.n, 5, 'compiled too';
$p.n = Any;
$p.times(3);
is $p.n, 3, 'and undefined again';
is often({ $p.add-loop }), 363, 'in a loop';
is often({ $p.add-typed(2) }), 120, 'a typed attribute';
dies-ok { $p.add-typed(0.5) }, 'which refuses another type';
is $p.i, 120, 'and keeps its value';

is often({ $p.low(3, 5) }), 3, 'min';
is often({ $p.high(3, 5) }), 5, 'max';
is-deeply ($p.low(2, 2e0), $p.high(2, 2e0)), (2e0, 2e0), 'equal numbers of two types';
is-deeply ($p.low(1.5, 1), $p.high(1.5, 1)), (1, 1.5), 'a Rat';
is ($p.low('a', 'b'), $p.high('a', 'b')).join, 'ab', 'strings';
is $p.low(NaN, 1).raku, (NaN min 1).raku, 'NaN';
is $p.high(Inf, 2 ** 70), Inf, 'infinity and a big Int';
