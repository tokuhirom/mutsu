use Test;

# `$x.VAR does R` mixes R into the variable's Scalar descriptor, and a later
# `$x.VAR` answers that mixin (#22367). Before, the cached mixin was not
# recognized as the descriptor and a fresh `Scalar` came back.

plan 6;

role R { method hi { "hi" } }

my $x = 1;
$x.VAR does R;
is $x.VAR.hi, 'hi', 'a later .VAR has the mixed-in method';
ok $x.VAR ~~ R, 'a later .VAR does the role';
is $x.VAR.^name, 'Scalar+{R}', 'a later .VAR names the mixin';
my &c = { $x.VAR ~~ R };
ok c(), 'a closure sees the mixin';

sub f { my $z = 1; $z.VAR does R; $z.VAR.^name }
is f(), 'Scalar+{R}', 'in a routine';

my $q = 1;
nok $q.VAR ~~ R, 'another variable is untouched';
