use v6.e.PREVIEW;
use Test;

# `%h{**}` finds the leaves of a hash whose values were read by a `.map` before,
# which leaves them in containers.
plan 4;

my %h = A => { B => 1, D => { E => 3 } }, J => 7;
sub leaves(%n) {
    %n.map({ my $v = .value; $v ~~ Hash ?? |leaves($v) !! $v }).List
}
is-deeply leaves(%h).sort.List, (1, 3, 7), 'walk the hash first';
is-deeply (%h{**}:v).sort.List, (1, 3, 7), 'the values';
is-deeply (%h{**}:k).sort.List, <B E J>, 'the keys';
is-deeply (%h{**}:deepk).map(*.join('/')).sort.List, <A/B A/D/E J>, 'the paths';
