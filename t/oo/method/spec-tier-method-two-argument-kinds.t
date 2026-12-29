# A method, sub or closure called with a second set of argument types runs a
# body of its own (ADR-22989). Each call answers for its own arguments, however
# the types alternate, and a third set still works.
use Test;

plan 36;

class Acc {
    has $.total is rw = 0;
    has @.log;
    method twice($x) { $x + $x }
    method add($x) { $!total += $x; $!total }
    method pick($a, $b) { $a < $b ?? $a !! $b }
    method size($x) { $x.chars * 2 }
    method both(Numeric $x, $y) { my $z = $x * 2; $z + $y }
    method typed(Int $x) { $x + 1 }
    method via($x) { self.twice($x) + 1 }
    method keep($x) { @!log.push($x); $x * 2 }
}
my $o = Acc.new;

sub thrice($x) { $x + $x + $x }
sub lesser($a, $b) { $a < $b ?? $a !! $b }
my &square = -> $x { $x * $x };

my %seen;
sub note-kind($where, $v) { %seen{$where}{$v.^name ~ ':' ~ $v} = True }
sub kinds($where) { %seen{$where}.keys.sort.join(' ') }

# Settle on Int, move to Num, then alternate.
for ^60 { note-kind 'twice', $o.twice(4) }
is kinds('twice'), 'Int:8', 'a method called with Ints';
for ^60 { note-kind 'twice', $o.twice(1.5e0) }
is kinds('twice'), 'Int:8 Num:3', 'then with Nums';
for ^60 { note-kind 'twice', $o.twice($_ %% 2 ?? 4 !! 1.5e0) }
is kinds('twice'), 'Int:8 Num:3', 'then with either';
for ^60 { note-kind 'twice', $o.twice(1/4) }
is kinds('twice'), 'Int:8 Num:3 Rat:0.5', 'and with a third type';
is $o.twice("21"), 42, 'a Str';
is $o.twice(2 ** 62), 2 ** 63, 'an Int that grows past 64 bits';

for ^60 { $o.add(1) }
is $o.total, 60, 'stores with Ints';
for ^60 { $o.add(0.5e0) }
is $o.total, 90, 'stores with Nums';
isa-ok $o.total, Num, 'of the type of the sum';
$o.total = 0;
for ^60 { $o.add($_ %% 3 ?? 1 !! $_ %% 2 ?? 1/2 !! 1e0) }
is $o.total, 50, 'each argument is added once, whatever its type';

for ^60 { note-kind 'pick', $o.pick(2, 1) }
for ^60 { note-kind 'pick', $o.pick(2, 1.5e0) }
for ^60 { note-kind 'pick', $o.pick(0.5, 1) }
is kinds('pick'), 'Int:1 Num:1.5 Rat:0.5', 'two parameters, three pairs of types';

for ^60 { note-kind 'size', $o.size('abc') }
for ^60 { note-kind 'size', $o.size(1234) }
is kinds('size'), 'Int:6 Int:8', 'a Str and an Int';

for ^60 { note-kind 'both', $o.both(1, 2) }
for ^60 { note-kind 'both', $o.both(1e0, 2) }
is kinds('both'), 'Int:4 Num:4', 'a parameter with a type both have';
dies-ok { $o.both("a", 2) }, 'which still refuses a Str';

for ^60 { $o.typed(1) }
dies-ok { $o.typed(1e0) }, 'an Int parameter refuses a Num';
for ^20 { try $o.typed(1e0) }
is $o.typed(5), 6, 'and goes on taking Ints';
subset Odd of Int where * % 2;
class Strict { method m(Odd $x) { $x * 2 } }
is Strict.m(3), 6, 'a subset parameter';
for ^60 { Strict.m(3) }
dies-ok { Strict.m(4) }, 'which is checked for each value';

for ^60 { note-kind 'via', $o.via(1) }
for ^60 { note-kind 'via', $o.via(1e0) }
is kinds('via'), 'Int:3 Num:3', 'a method that calls the other';

for ^60 { $o.keep(1) }
for ^60 { $o.keep('2') }
is $o.log.elems, 120, 'an effect happens once a call';
is $o.log.map(*.^name).Bag.pairs.sort.map({ .key ~ .value }).join(' '), 'Int60 Str60', 'with its own argument';

for ^60 { note-kind 'thrice', thrice(2) }
for ^60 { note-kind 'thrice', thrice(0.5e0) }
is kinds('thrice'), 'Int:6 Num:1.5', 'a sub';
for ^60 { note-kind 'thrice', thrice($_ %% 2 ?? 2 !! 1/3) }
is kinds('thrice'), 'Int:6 Num:1.5 Rat:1', 'and a third type';
for ^60 { note-kind 'lesser', lesser('b', 'a') if False; note-kind 'lesser', lesser(3, 2) }
for ^60 { note-kind 'lesser', lesser(3, 2.5) }
is kinds('lesser'), 'Int:2 Rat:2.5', 'a sub of two parameters';

for ^60 { note-kind 'square', square(3) }
for ^60 { note-kind 'square', square(0.5e0) }
for ^60 { note-kind 'square', square($_ %% 2 ?? 3 !! 0.5e0) }
is kinds('square'), 'Int:9 Num:0.25', 'a closure';
is square("4"), 16, 'and a Str';

is (1, 2.5, 3e0, "4").map(-> $x { $x * 2 }).join(' '), '2 5 6 8', 'a block over mixed elements';
my @mixed = |(1 xx 50), |(1.5e0 xx 50), |(1/2 xx 50);
is @mixed.map(&square).sum, 50 + 112.5 + 12.5, 'a closure mapped over three types';

my $p = Acc.new;
is $p.twice(Any // 3), 6, 'a second object';
my Int $undefined;
for ^30 { $o.pick(1, 2) }
is $o.pick(1e0, 2e0), 1, 'both parameters of the second type';
class Num2 { has $.v; method Numeric { $!v } }
is $o.twice(Num2.new(v => 5)), 10, 'an object with a Numeric method';
is thrice(Num2.new(v => 5)), 15, 'in a sub';
is-deeply (^6).map({ $o.twice($_ %% 2 ?? $_ !! .Num) }).List, (0, 2e0, 4, 6e0, 8, 10e0), 'types alternate from call to call';

# A second body checks a native integer's range as the first one does.
class Narrow {
    method decl($k) { my int $x = $k; $x }
    method keep($k) { my int $x = 1; $x = $k; $x }
}
my $narrow = Narrow.new;
$narrow.decl(3), $narrow.keep(3) for ^300;
dies-ok { $narrow.decl(2 ** 70) }, 'my int $x = an Int past 64 bits';
dies-ok { $narrow.keep(2 ** 70) }, 'and a later store of one';
is $narrow.decl(4) + $narrow.keep(5), 9, 'and good values after them';
