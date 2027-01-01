use Test;

# A slice of a bound Seq whose positions sit in variables (Iter::Able's
# `select-at`): each was read as `Nil`.
plan 9;

my @p = 3, 1;
my $i = 3;
my $j = 1;

my $s := [0, -1, -2, -3].Seq;
is-deeply $s[($i, $j)], (-3, -1), 'a list of two variables';
is-deeply $s[@p.map({ $_ })], (-3, -1), 'a .map that answers the elements of an array';
is-deeply $s[@p.map({ $_ }).grep({ $_ < 4 })], (-3, -1), '... with a .grep behind it';
is-deeply $s[@p.grep({ True })], (-3, -1), 'a .grep of an array';
is-deeply $s[3, 1], (-3, -1), 'plain positions';
is-deeply $s[1.7, 0], (-1, 0), 'a fraction';
is-deeply $s[(1, (2, 3))], (-1, (-2, -3)), 'a nested list';

sub select-at(\ist, *@positions) {
    my $length = ist.elems;
    ist.[@positions.map({ $_ < 0 ?? $_ + $length !! $_ }).grep({ $_ ~~ -$length ..^ $length })].Seq
}
my $t;
$t := [0, -1, -2, -3].Seq;
ok select-at($t, 3, 1) eqv (-3, -1).Seq, 'a Seq handed to a routine';
is-deeply select-at((1..5).map(* * 2), 0, -1).List, (2, 10), '... and the Seq of a .map';
