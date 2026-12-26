use v6;
use Test;

# `$x ~~ Inf | -Inf` in a hot method below a `use` (here `use Test`), and
# one whose `|` an imported operator replaces.

plan 8;

class M {
    has $.v is rw;
    method infinite($x)  { $!v = $x; if $!v ~~ Inf | -Inf || $!v.isNaN { 'yes' } else { 'no' } }
    method small($x)     { ($x ~~ 1 | 2 | 3) ?? 'yes' !! 'no' }
    method not-small($x) { ($x !~~ 1 | 2) ?? 'yes' !! 'no' }
}

sub hot(&code) { my $last; $last = code() for ^400; $last }

my $m = M.new;
is hot({ $m.infinite(1e0) }), 'no', 'a finite number';
is hot({ $m.infinite(-Inf) }), 'yes', '-Inf';
is $m.infinite(NaN), 'yes', 'NaN by the second test';
is $m.infinite(5/2) ~ $m.infinite(3), 'nono', 'a Rat and an Int';
is hot({ $m.small(2) ~ $m.small(4) }), 'yesno', 'three numbers';
is hot({ $m.not-small(2) ~ $m.not-small(4) }), 'noyes', 'negated';

{
    my module Ops { our sub infix:<|>($a, $b) is export { $b } }
    import Ops;
    my class N { method last($x) { ($x ~~ 1 | 2) ?? 'yes' !! 'no' } }
    is hot({ N.new.last(1) }), 'no', 'an imported `|` is called';
    is hot({ N.new.last(2) }), 'yes', 'and its answer matched';
}
