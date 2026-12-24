use Test;

# A trait after `my (...)` applies to each of its variables (#23635).

plan 11;

my @applied;
multi sub trait_mod:<is>(Variable $v, :$noted!) { @applied.push: $v.name => $noted }
multi sub trait_mod:<is>(Variable $v, :$filled!) { $v.var = $filled }

my ($a, @b) is noted(3) = 1, 2;
is $a, 1, 'the scalar is assigned';
is-deeply @b, [2], 'and so is the array';

my ($c, $d) is noted<x y>;
nok $c.defined || $d.defined, 'no value is assigned';

my ($e, $f) is filled(7);
is-deeply ($e, $f), (7, 7), 'the trait can give the value';

role tagged { method hi { 'hi' } }
my ($g, $h) is tagged;
is $g.hi, 'hi', 'a role as the trait';
is $h.hi, 'hi', 'for each variable';

my Int ($i, $j) is noted;

# The traits run while the unit compiles.
is-deeply @applied.map(*.key).List, <$a @b $c $d $i $j>, 'each variable gets the trait';
is-deeply @applied[0, 1].map(*.value).List, (3, 3), 'with its argument';
is-deeply @applied[2, 3].map(*.value.List).List, (<x y>, <x y>), 'a word list argument';

throws-like 'my ($a, $b) is nosuch; 1', Exception, message => /nosuch/, 'an unknown trait is refused';
throws-like 'my ($a, $b) is rw; 1', Exception, 'and one that no variable takes';
