use v6;
use Test;

# `.Str` on a plain Str or Int answers from the built-in row
# (`vm_str_coercion_lane`), at a `CallMethod` site (`.key.Str`, a literal)
# and at a `CallMethodMut` site (`.Str` on a variable or the topic). Values
# the lane leaves to the dispatch chain must still answer as before.

plan 16;

my %h = alpha => 1, beta => 2;
is %h.pairs.sort.map({ .key.Str }).join(','), 'alpha,beta', '.key.Str on hash pairs';

sub takes-raw(\x) { x }
is %h.pairs.sort.map({ takes-raw(.key.Str) }).join(','), 'alpha,beta',
    '.key.Str as an argument to a sigilless parameter';

my $s = 'abc';
is $s.Str, 'abc', '.Str on a Str variable';
my $i = 42;
is $i.Str, '42', '.Str on an Int variable';
is (-7).Str, '-7', '.Str on a negative Int';
is (2**80).Str, '1208925819614629174706176', '.Str on a big Int';
is ''.Str, '', '.Str on the empty string';

my @out;
for 1, 'two', 3 { @out.push(.Str) }
is-deeply @out, ['1', 'two', '3'], '.Str on the topic';

ok 42.Str ~~ Str, '.Str of an Int is a Str';
isa-ok 'x'.Str, Str, '.Str of a Str is a Str';

# Shapes the lane leaves to the chain.
is <42>.Str, '42', '.Str on an IntStr allomorph';
my $m = 'plain' but role { method Str { 'mixed' } };
is $m.Str, 'mixed', '.Str on a mixin uses the mixed-in method';
class MyStr { method Str { 'mine' } }
is MyStr.new.Str, 'mine', '.Str on an instance uses its class';
is 1.5.Str, '1.5', '.Str on a Rat';
my $c = Failure.new('x');
dies-ok { $c.Str }, '.Str on a Failure throws';
is "{ 7 }".Str, '7', '.Str on an interpolated string';
