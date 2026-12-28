use Test;

# Intentional divergence: `@$x = LIST` is a list assignment
# (docs/rakudo-divergences.md B9; roast S03-operators/assign.t). rakudo parses
# an item assignment and drops everything after the first comma.

plan 5;

my $a = [1];
@$a = 7, 8;
is-deeply $a, [7, 8], '@$a = LIST';

my $h = { a => 1 };
%$h = b => 2, c => 3;
is-deeply $h, { b => 2, c => 3 }, '%$h = LIST';

my @z = (@$a = 1, 2, 3);
is-deeply $a, [1, 2, 3], 'in parentheses';

class C { has $.a = [1]; method m { @$!a = 7, 8; $!a } }
is-deeply C.new.m, [7, 8], 'an attribute';

@($a) = 4, 5;
is-deeply $a, [4, 5], '@($a) = LIST, as in rakudo';
