use v6;
use Test;

# `<->` after an `if` / `elsif` / `with` condition opens a read-write pointy
# block; it is not an infix `<` followed by a `->` lambda (#20639).

plan 5;

my $x = 41;
my $seen;
if $x <-> $y { $seen = $y + 1 }
is $seen, 42, 'if COND <-> $y binds the condition';

$seen = Nil;
if 0 { } elsif $x <-> $y { $seen = $y }
is $seen, 41, 'elsif COND <-> $y binds the condition';

$seen = Nil;
with $x <-> $y { $seen = $y }
is $seen, 41, 'with COND <-> $y binds the condition';

is (1 <-1), False, 'a spaced < followed by a negative number is still a comparison';
is (1 < -1), False, 'and so is the fully spaced form';

# TODO: the rw binding writing through to the condition's container is #20643.
