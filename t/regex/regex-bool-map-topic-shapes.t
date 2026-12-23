use v6.c;
use Test;

# In 6.c a regex value in boolean context matches against `$_`, and a `.map`
# block's `$_` is its element wherever the test stands in the block.
plan 7;

my $rx = rx/a/;
my $no;

is <a b>.map({ $rx ?? 'X' !! $_ }).join(','), 'X,b', 'as a condition';
is <a b>.map({ if $rx { 'X' } else { $_ } }).join(','), 'X,b', 'in an `if`';
is <a b>.map({ ($no // $rx) ?? 'X' !! $_ }).join(','), 'X,b', 'behind a `//`';
is <a b>.map({ ($_ eq 'q' || $rx) ?? 'X' !! $_ }).join(','), 'X,b', 'behind a `||`';
is <a b>.map({ (!$rx) ~ $_ }).join(','), 'Falsea,Trueb', 'negated';
is <a b>.map({ (?$rx) ~ $_ }).join(','), 'Truea,Falseb', 'as a Bool';
is <a b>.map({ (($_ eq 'a') ?? $rx !! $no) ?? 'X' !! $_ }).join(','), 'X,b', 'from a branch';
