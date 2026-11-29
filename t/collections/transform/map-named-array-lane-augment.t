use Test;
use MONKEY-TYPING;

# An augmented `Array.map` wins over the `@a.map(&f)` lane
# (`t/collections/transform/map-named-array-lane.t`).

plan 2;

augment class Array { method map(&f) { 'augmented' } }
my @g = 1, 2;
is @g.map(*.self), 'augmented', 'an augmented Array.map wins at a local array';

class D { has @.r; method m { @!r.map(*.self) } }
is D.new(r => [1]).m, 'augmented', 'and at an attribute array';
