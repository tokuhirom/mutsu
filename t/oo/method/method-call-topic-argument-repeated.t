use Test;

# Passing the loop topic `$_` to a method on every iteration: the call
# site's argument-source list without the readonly topic is built once
# and reused (#18267). The topic must still be refused by `is rw` and
# still be seen by `is raw` as the readonly value it is.

plan 6;

class C {
    has $.n = 0;
    method plain($x) { $!n += $x; $x }
    method rw($x is rw) { $x = 0 }
    method raw($x is raw) { $x }
    method two($a, $b) { $a + $b }
}
my $c = C.new;

my @seen;
for 1..20 { @seen.push: $c.plain($_) }
is @seen.sum, 210, 'the topic reaches the method on every iteration';
is $c.n, 210, 'and the method saw each value';

for 1..5 { $c.plain($_) }
throws-like { for 1..5 { $c.rw($_) } }, X::Parameter::RW,
    '`is rw` refuses the readonly topic after warm calls';

my @raw;
for 1..5 { @raw.push: $c.raw($_) }
is @raw.join(','), '1,2,3,4,5', '`is raw` receives the topic';

my $acc = 0;
my $other = 10;
for 1..5 { $acc += $c.two($_, $other) }
is $acc, 65, 'a topic beside an ordinary variable';

my @w = 1..3;
for @w { $c.rw($_) }
is @w.join(','), '0,0,0', '`is rw` writes through a container topic';
