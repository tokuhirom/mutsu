use v6;
use Test;

# `Range.int-bounds` rounds a user's Real endpoint down, and has no answer when
# its `.Int` is a Failure.

plan 6;

class Whole does Real { method Int() { 7 }; method Bridge() { 2e0 } }
class Failing does Real { method Int() { fail "no Int here" }; method Bridge() { 2e0 } }

is Range.new(Whole.new, 9).int-bounds, (2, 9), 'the bounds come from the value, not from .Int';
nok Range.new(Failing.new, 5).int-bounds(my $a, my $b), 'a Failure: no bounds';
nok $a.defined, 'the first variable is untouched';
nok $b.defined, 'and the second';
nok Range.new(1, Failing.new).int-bounds(my $c, my $d), 'as the other endpoint';
my $answer = Range.new(Failing.new, 5).int-bounds;
isa-ok $answer, Failure, 'without variables it answers a Failure';
$answer.so;
